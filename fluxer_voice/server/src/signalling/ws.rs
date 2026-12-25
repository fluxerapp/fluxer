// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::time::Duration;

use axum::Router;
use axum::extract::ws::rejection::WebSocketUpgradeRejection;
use axum::extract::ws::{CloseFrame, Message, Utf8Bytes, WebSocket, WebSocketUpgrade};
use axum::extract::{ConnectInfo, RawQuery, State};
use axum::http::{HeaderMap, HeaderValue, StatusCode, Version, header};
use axum::response::{IntoResponse, Response};
use axum::routing::get;
use bytes::BytesMut;
use futures::{Sink, SinkExt as _, Stream, StreamExt as _};
use tokio::sync::{mpsc, oneshot};
use tokio_util::sync::CancellationToken;

use fluxer_voice_protocol::signalling::{VOICE_GATEWAY_ENCODING, voice_gateway_version_supported};

use crate::signalling::admission::{PeerAddr, PendingRefusal, ip_family};
use crate::signalling::client_class::{ClientClass, voice_platform};
use crate::signalling::payload::FRAME_BYTES_MAX;
use crate::signalling::session::{
    self, Close, Connection, INBOUND_BYTES_MAX, INBOUND_FRAMES_MAX, Inbound, InboundBudget,
    OUTBOUND_FRAMES_MAX, Outbound, Transport, VoiceContext, reason,
};

pub const CLOSE_REASON_BYTES_MAX: usize = 123;
pub const IDLE_TIMEOUT: Duration = Duration::from_secs(60);
pub const SEND_TIMEOUT: Duration = Duration::from_secs(30);
pub const WRITER_SCRATCH_BYTES_MAX: usize = 64 * 1_024;
pub const UNSUPPORTED_TRANSPORT: &str = "unsupported_voice_gateway_transport";
pub const UNSUPPORTED_VERSION: &str = "unsupported_voice_gateway_version";

pub fn router(ctx: Arc<VoiceContext>) -> Router {
    Router::new().route("/voice", get(upgrade)).with_state(ctx)
}

pub fn query_supported(query: Option<&str>) -> bool {
    let mut version = None;
    for pair in query.unwrap_or_default().split('&') {
        match pair.split_once('=') {
            Some(("v", value)) => {
                if version.is_some() {
                    return false;
                }
                version = Some(value);
            }
            Some(("encoding", value)) if value != VOICE_GATEWAY_ENCODING => return false,
            _ => {}
        }
    }
    version
        .and_then(|value| value.parse::<u32>().ok())
        .is_some_and(voice_gateway_version_supported)
}

fn refusal(status: StatusCode, body: &'static str, retry: bool) -> Response {
    let mut response = (status, body).into_response();
    let headers = response.headers_mut();
    headers.insert(
        header::CONTENT_TYPE,
        HeaderValue::from_static("text/plain; charset=utf-8"),
    );
    if retry {
        headers.insert(header::RETRY_AFTER, HeaderValue::from_static("1"));
    }
    response
}

async fn upgrade(
    State(ctx): State<Arc<VoiceContext>>,
    ConnectInfo(addr): ConnectInfo<PeerAddr>,
    version: Version,
    RawQuery(query): RawQuery,
    headers: HeaderMap,
    upgrade: Result<WebSocketUpgrade, WebSocketUpgradeRejection>,
) -> Response {
    let Some(source) = ctx.resolver.resolve(addr, &headers) else {
        tracing::warn!(
            event = "voice_proxy_header_missing",
            source_ip_family = ip_family(addr.peer.ip()),
            "voice websocket refused, the trusted proxy sent no PROXY header"
        );
        return refusal(
            StatusCode::SERVICE_UNAVAILABLE,
            reason::SERVER_UNAVAILABLE,
            false,
        );
    };
    if !ctx.admission.admit_source(source) {
        tracing::warn!(
            event = "voice_websocket_upgrade_rate_limited",
            source_ip_family = ip_family(source),
            "voice websocket upgrade rate limited"
        );
        return refusal(StatusCode::TOO_MANY_REQUESTS, reason::RATE_LIMITED, true);
    }
    if version != Version::HTTP_11 {
        return refusal(StatusCode::BAD_REQUEST, UNSUPPORTED_TRANSPORT, false);
    }
    if !query_supported(query.as_deref()) {
        return refusal(StatusCode::BAD_REQUEST, UNSUPPORTED_VERSION, false);
    }
    let pending = match ctx.admission.try_pending(source) {
        Ok(pending) => pending,
        Err(PendingRefusal::Source) => {
            tracing::warn!(
                event = "voice_websocket_source_pending_cap_reached",
                source_ip_family = ip_family(source),
                "voice websocket refused, this source has too many sockets awaiting Identify"
            );
            return refusal(StatusCode::TOO_MANY_REQUESTS, reason::RATE_LIMITED, true);
        }
        Err(PendingRefusal::Node) => {
            tracing::warn!(
                event = "voice_websocket_pending_cap_reached",
                source_ip_family = ip_family(source),
                "voice websocket refused, too many sockets await Identify"
            );
            return refusal(
                StatusCode::SERVICE_UNAVAILABLE,
                reason::SERVER_UNAVAILABLE,
                true,
            );
        }
    };
    let upgrade = match upgrade {
        Ok(upgrade) => upgrade,
        Err(rejection) => return rejection.into_response(),
    };
    let user_agent = headers
        .get(header::USER_AGENT)
        .and_then(|value| value.to_str().ok());
    let client_class = ClientClass::from_user_agent(user_agent);
    let platform = voice_platform(user_agent);
    upgrade
        .max_message_size(FRAME_BYTES_MAX)
        .max_frame_size(FRAME_BYTES_MAX)
        .on_upgrade(move |socket| {
            connection(
                ctx,
                socket,
                Connection {
                    source_ip: source,
                    client_class,
                    platform,
                    pending,
                },
            )
        })
}

pub fn close_reason(reason: &str) -> &str {
    if reason.len() <= CLOSE_REASON_BYTES_MAX {
        return reason;
    }
    let mut end = CLOSE_REASON_BYTES_MAX;
    while !reason.is_char_boundary(end) {
        end -= 1;
    }
    &reason[..end]
}

async fn read_frames<S>(
    mut stream: S,
    inbound: mpsc::Sender<Inbound>,
    budget: Arc<InboundBudget>,
    overflow: CancellationToken,
) where
    S: Stream<Item = Result<Message, axum::Error>> + Unpin,
{
    loop {
        let message = match tokio::time::timeout(IDLE_TIMEOUT, stream.next()).await {
            Ok(Some(Ok(message))) => message,
            Ok(Some(Err(error))) => {
                if frame_too_large(error)
                    && let Err(mpsc::error::TrySendError::Full(_)) =
                        inbound.try_send(Inbound::Oversized)
                {
                    overflow.cancel();
                }
                return;
            }
            _ => return,
        };
        let frame = match message {
            Message::Text(text) if text.len() > FRAME_BYTES_MAX => Inbound::Oversized,
            Message::Binary(bytes) if bytes.len() > FRAME_BYTES_MAX => Inbound::Oversized,
            Message::Text(text) => Inbound::Text(text.as_str().to_owned()),
            Message::Binary(bytes) => Inbound::Binary(bytes),
            Message::Ping(_) | Message::Pong(_) => continue,
            Message::Close(frame) => {
                let _ = inbound
                    .send(Inbound::Closed(frame.map(|frame| frame.code)))
                    .await;
                return;
            }
        };
        if matches!(frame, Inbound::Oversized) {
            if let Err(mpsc::error::TrySendError::Full(_)) = inbound.try_send(frame) {
                overflow.cancel();
            }
            return;
        }
        let bytes = frame.len();
        if !budget.reserve(bytes) {
            overflow.cancel();
            return;
        }
        match inbound.try_send(frame) {
            Ok(()) => {}
            Err(mpsc::error::TrySendError::Full(_)) => {
                budget.release(bytes);
                overflow.cancel();
                return;
            }
            Err(mpsc::error::TrySendError::Closed(_)) => {
                budget.release(bytes);
                return;
            }
        }
    }
}

fn frame_too_large(error: axum::Error) -> bool {
    matches!(
        error.into_inner().downcast_ref::<axum_tungstenite::Error>(),
        Some(axum_tungstenite::Error::Capacity(_))
    )
}

fn message(frame: Outbound, scratch: &mut BytesMut) -> Message {
    match frame {
        Outbound::Text(text) => Message::Text(text),
        Outbound::Binary(bytes) => Message::Binary(bytes.into()),
        Outbound::SharedBinary { header, payload } => {
            let header = header.as_bytes();
            let len = header.len() + payload.len();
            if len > WRITER_SCRATCH_BYTES_MAX {
                let mut frame = Vec::with_capacity(len);
                frame.extend_from_slice(header);
                frame.extend_from_slice(&payload);
                return Message::Binary(frame.into());
            }
            scratch.clear();
            if !scratch.try_reclaim(len) {
                *scratch = BytesMut::with_capacity(len);
            }
            scratch.extend_from_slice(header);
            scratch.extend_from_slice(&payload);
            Message::Binary(scratch.split().freeze())
        }
    }
}

async fn send_within<S>(sink: &mut S, message: Message) -> bool
where
    S: Sink<Message> + Unpin,
{
    matches!(
        tokio::time::timeout(SEND_TIMEOUT, sink.send(message)).await,
        Ok(Ok(()))
    )
}

async fn write_frames<S>(
    mut sink: S,
    mut frames: mpsc::Receiver<Outbound>,
    close: oneshot::Receiver<Close>,
) where
    S: Sink<Message> + Unpin,
{
    let mut scratch = BytesMut::new();
    while let Some(frame) = frames.recv().await {
        if !send_within(&mut sink, message(frame, &mut scratch)).await {
            return;
        }
    }
    if let Ok(close) = close.await {
        let frame = CloseFrame {
            code: close.code,
            reason: Utf8Bytes::from(close_reason(&close.reason)),
        };
        if !send_within(&mut sink, Message::Close(Some(frame))).await {
            return;
        }
    }
    let _ = tokio::time::timeout(SEND_TIMEOUT, sink.close()).await;
}

async fn connection(ctx: Arc<VoiceContext>, socket: WebSocket, connection: Connection) {
    let (sink, stream) = socket.split();
    let (inbound_tx, inbound) = mpsc::channel(INBOUND_FRAMES_MAX);
    let (frames, frames_rx) = mpsc::channel::<Outbound>(OUTBOUND_FRAMES_MAX);
    let (close, close_rx) = oneshot::channel::<Close>();
    let budget = InboundBudget::pre_session(INBOUND_BYTES_MAX);
    let overflow = CancellationToken::new();
    let reader = tokio::spawn(read_frames(
        stream,
        inbound_tx,
        budget.clone(),
        overflow.clone(),
    ));
    let writer = tokio::spawn(write_frames(sink, frames_rx, close_rx));
    session::run(
        ctx,
        connection,
        Transport {
            inbound,
            budget,
            overflow,
            frames,
            close,
        },
    )
    .await;
    let _ = writer.await;
    reader.abort();
}
