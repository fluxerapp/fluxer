// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod cli;
pub mod media_host;
pub mod quic;
pub mod reach;
pub mod signalling;

use std::sync::Arc;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use fluxer_voice_protocol::quic::endpoint::crypto_provider;
use fluxer_voice_protocol::signalling::VoiceOpcode;
use futures::{SinkExt as _, StreamExt as _};
use quinn::rustls;
use tokio::net::TcpStream;
use tokio::sync::mpsc;
use tokio::task::JoinHandle;
use tokio_tungstenite::tungstenite::protocol::CloseFrame;
use tokio_tungstenite::tungstenite::protocol::frame::coding::CloseCode;
use tokio_tungstenite::tungstenite::{self, Message};
use tokio_tungstenite::{Connector, MaybeTlsStream, WebSocketStream};
use tokio_util::sync::CancellationToken;
use url::Url;

use self::signalling::{
    Identify, IdentifyError, ProbeClose, ReadyMedia, decode_frame, heartbeat_frame,
    hello_interval_ms, parse_ready, voice_url,
};

pub const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);
pub const CLOSE_TIMEOUT: Duration = Duration::from_secs(5);
const EVENTS_MAX: usize = 2;

type Socket = WebSocketStream<MaybeTlsStream<TcpStream>>;

#[derive(Debug, thiserror::Error)]
pub enum ProbeError {
    #[error(transparent)]
    Identify(#[from] IdentifyError),
    #[error("tcp or tls connect failed: {0}")]
    Transport(std::io::Error),
    #[error("tls failed: {0}")]
    Tls(String),
    #[error("websocket upgrade refused with http {0}")]
    Upgrade(u16),
    #[error("websocket failed: {0}")]
    WebSocket(tungstenite::Error),
    #[error("timed out")]
    Timeout,
    #[error("server sent no valid hello")]
    NoHello,
    #[error("closed before identify: {0:?}")]
    Closed(ProbeClose),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ProbeEvent {
    Ready(Option<ReadyMedia>),
    Closed(ProbeClose),
}

pub struct ProbeClient {
    heartbeat_interval: Duration,
    events: mpsc::Receiver<ProbeEvent>,
    stop: CancellationToken,
    task: Option<JoinHandle<ProbeClose>>,
}

impl ProbeClient {
    pub async fn connect(endpoint: &Url, identify: &Identify) -> Result<Self, ProbeError> {
        identify.validate()?;
        let url = voice_url(endpoint)?;
        let connecting = async {
            let (socket, _) = tokio_tungstenite::connect_async_tls_with_config(
                url.as_str(),
                None,
                true,
                Some(connector()?),
            )
            .await
            .map_err(connect_error)?;
            Ok(socket)
        };
        Self::open(connecting, identify, CONNECT_TIMEOUT).await
    }

    pub async fn connect_over(
        stream: TcpStream,
        endpoint: &Url,
        identify: &Identify,
    ) -> Result<Self, ProbeError> {
        identify.validate()?;
        let url = voice_url(endpoint)?;
        stream.set_nodelay(true).map_err(ProbeError::Transport)?;
        let connecting = async {
            let (socket, _) = tokio_tungstenite::client_async_tls_with_config(
                url.as_str(),
                stream,
                None,
                Some(connector()?),
            )
            .await
            .map_err(connect_error)?;
            Ok(socket)
        };
        Self::open(connecting, identify, CONNECT_TIMEOUT).await
    }

    async fn open(
        connecting: impl Future<Output = Result<Socket, ProbeError>>,
        identify: &Identify,
        bound: Duration,
    ) -> Result<Self, ProbeError> {
        let opened = tokio::time::timeout(bound, async {
            identify_on(connecting.await?, identify).await
        })
        .await
        .map_err(|_| ProbeError::Timeout)??;
        match opened {
            Opened::Identified(socket, heartbeat_interval) => {
                Ok(Self::start(socket, heartbeat_interval))
            }
            Opened::Closed(mut socket, close) => {
                finish_close(&mut socket).await;
                Err(ProbeError::Closed(close))
            }
        }
    }

    fn start(mut socket: Socket, heartbeat_interval: Duration) -> Self {
        let (events_tx, events) = mpsc::channel(EVENTS_MAX);
        let stop = CancellationToken::new();
        let task = tokio::spawn({
            let stop = stop.clone();
            async move {
                let close = drive(&mut socket, heartbeat_interval, &events_tx, &stop).await;
                let _ = events_tx.try_send(ProbeEvent::Closed(close.clone()));
                close
            }
        });
        Self {
            heartbeat_interval,
            events,
            stop,
            task: Some(task),
        }
    }

    pub fn heartbeat_interval(&self) -> Duration {
        self.heartbeat_interval
    }

    pub async fn next_event(&mut self) -> Option<ProbeEvent> {
        self.events.recv().await
    }

    pub async fn close(mut self) -> ProbeClose {
        self.stop.cancel();
        let task = self.task.take().expect("the socket task lives until close");
        task.await.unwrap_or_else(|_| ProbeClose {
            code: None,
            reason: "probe task failed".to_owned(),
        })
    }
}

impl Drop for ProbeClient {
    fn drop(&mut self) {
        self.stop.cancel();
        if let Some(task) = self.task.take() {
            task.abort();
        }
    }
}

enum Opened {
    Identified(Socket, Duration),
    Closed(Socket, ProbeClose),
}

async fn identify_on(mut socket: Socket, identify: &Identify) -> Result<Opened, ProbeError> {
    socket
        .send(Message::Text(identify.frame().into()))
        .await
        .map_err(ProbeError::WebSocket)?;
    let heartbeat_interval = loop {
        match socket.next().await {
            Some(Ok(Message::Text(text))) => match decode_frame(&text) {
                Some((VoiceOpcode::Hello, d)) => {
                    break hello_interval_ms(&d).ok_or(ProbeError::NoHello)?;
                }
                _ => return Err(ProbeError::NoHello),
            },
            Some(Ok(Message::Ping(_) | Message::Pong(_))) => {}
            Some(Ok(Message::Close(frame))) => {
                return Ok(Opened::Closed(socket, close_of(frame)));
            }
            Some(Ok(_)) => return Err(ProbeError::NoHello),
            Some(Err(error)) => return Err(ProbeError::WebSocket(error)),
            None => return Err(ProbeError::Closed(close_of(None))),
        }
    };
    Ok(Opened::Identified(
        socket,
        Duration::from_millis(heartbeat_interval),
    ))
}

fn connector() -> Result<Connector, ProbeError> {
    use rustls_platform_verifier::BuilderVerifierExt as _;
    let config = rustls::ClientConfig::builder_with_provider(crypto_provider())
        .with_safe_default_protocol_versions()
        .map_err(|error| ProbeError::Tls(error.to_string()))?
        .with_platform_verifier()
        .map_err(|error| ProbeError::Tls(error.to_string()))?
        .with_no_client_auth();
    Ok(Connector::Rustls(Arc::new(config)))
}

fn connect_error(error: tungstenite::Error) -> ProbeError {
    match error {
        tungstenite::Error::Io(error) => ProbeError::Transport(error),
        tungstenite::Error::Tls(error) => ProbeError::Tls(error.to_string()),
        tungstenite::Error::Http(response) => ProbeError::Upgrade(response.status().as_u16()),
        error => ProbeError::WebSocket(error),
    }
}

fn close_of(frame: Option<CloseFrame>) -> ProbeClose {
    match frame {
        Some(frame) => ProbeClose {
            code: Some(u16::from(frame.code)),
            reason: frame.reason.as_str().to_owned(),
        },
        None => ProbeClose {
            code: None,
            reason: String::new(),
        },
    }
}

fn unix_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |elapsed| {
            u64::try_from(elapsed.as_millis()).unwrap_or(u64::MAX)
        })
}

async fn drive(
    socket: &mut Socket,
    heartbeat_interval: Duration,
    events: &mpsc::Sender<ProbeEvent>,
    stop: &CancellationToken,
) -> ProbeClose {
    let mut heartbeat = tokio::time::interval_at(
        tokio::time::Instant::now() + heartbeat_interval,
        heartbeat_interval,
    );
    let mut ready_seen = false;
    loop {
        tokio::select! {
            () = stop.cancelled() => return close_locally(socket).await,
            _ = heartbeat.tick() => {
                if let Err(error) = socket.send(Message::Text(heartbeat_frame(unix_ms()).into())).await {
                    return transport_ended(&error);
                }
            }
            message = socket.next() => match message {
                Some(Ok(Message::Text(text))) => {
                    if !ready_seen
                        && let Some((VoiceOpcode::Ready, d)) = decode_frame(&text)
                    {
                        ready_seen = true;
                        let _ = events.try_send(ProbeEvent::Ready(parse_ready(&d)));
                    }
                }
                Some(Ok(Message::Close(frame))) => {
                    finish_close(socket).await;
                    return close_of(frame);
                }
                Some(Ok(_)) => {}
                Some(Err(error)) => return transport_ended(&error),
                None => return close_of(None),
            },
        }
    }
}

async fn finish_close(socket: &mut Socket) {
    let drained = async { while let Some(Ok(_)) = socket.next().await {} };
    let _ = tokio::time::timeout(CLOSE_TIMEOUT, drained).await;
}

fn transport_ended(error: &tungstenite::Error) -> ProbeClose {
    ProbeClose {
        code: None,
        reason: error.to_string(),
    }
}

async fn close_locally(socket: &mut Socket) -> ProbeClose {
    let frame = CloseFrame {
        code: CloseCode::Normal,
        reason: "".into(),
    };
    if let Err(error) = socket.send(Message::Close(Some(frame))).await {
        return transport_ended(&error);
    }
    let echo = async {
        loop {
            match socket.next().await {
                Some(Ok(Message::Close(frame))) => return close_of(frame),
                Some(Ok(_)) => {}
                Some(Err(error)) => return transport_ended(&error),
                None => return close_of(None),
            }
        }
    };
    tokio::time::timeout(CLOSE_TIMEOUT, echo)
        .await
        .unwrap_or_else(|_| ProbeClose {
            code: None,
            reason: "close echo timed out".to_owned(),
        })
}
