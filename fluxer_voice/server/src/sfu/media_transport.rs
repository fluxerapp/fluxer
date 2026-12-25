// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::Bytes;
use std::sync::Arc;

use fluxer_voice_protocol::quic::endpoint::{QuicConnectionEnd, classify_quic_connection_end};
use fluxer_voice_protocol::quic::media_window::{MediaWindowLink, connection_media_window};
use fluxer_voice_protocol::quic::protocol::{
    SERVER_MAX_CONCURRENT_BIDI_STREAMS, SERVER_MAX_CONCURRENT_UNI_STREAMS,
    SERVER_RECEIVE_WINDOW_BYTES,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MediaTransportError {
    Closed,
    TimedOut,
    TransportFailure,
    ReadFailure,
    WriteFailure,
}

#[derive(Clone)]
pub enum MediaConnection {
    Native(quinn::Connection),
    WebTransport(Box<web_transport_quinn::Session>),
}

impl MediaConnection {
    fn quic(&self) -> &quinn::Connection {
        match self {
            Self::Native(connection) => connection,
            Self::WebTransport(session) => session,
        }
    }

    pub fn media_window(&self) -> Option<Arc<MediaWindowLink>> {
        connection_media_window(self.quic())
    }

    pub fn datagram_send_buffer_space(&self) -> usize {
        self.quic().datagram_send_buffer_space()
    }

    pub fn admit_established_flow_control(&self) {
        let connection = self.quic();
        connection.set_max_concurrent_bi_streams(quinn::VarInt::from_u32(
            SERVER_MAX_CONCURRENT_BIDI_STREAMS,
        ));
        connection.set_max_concurrent_uni_streams(quinn::VarInt::from_u32(
            SERVER_MAX_CONCURRENT_UNI_STREAMS,
        ));
        connection.set_receive_window(quinn::VarInt::from_u32(SERVER_RECEIVE_WINDOW_BYTES));
    }

    pub async fn accept_bi(
        &self,
    ) -> Result<(MediaSendStream, MediaRecvStream), MediaTransportError> {
        match self {
            Self::Native(connection) => {
                let (send, recv) = connection
                    .accept_bi()
                    .await
                    .map_err(media_connection_error)?;
                Ok((MediaSendStream::Native(send), MediaRecvStream::Native(recv)))
            }
            Self::WebTransport(session) => {
                let (send, recv) = session
                    .accept_bi()
                    .await
                    .map_err(webtransport_session_error)?;
                Ok((
                    MediaSendStream::WebTransport(send),
                    MediaRecvStream::WebTransport(recv),
                ))
            }
        }
    }

    pub async fn accept_uni(&self) -> Result<MediaRecvStream, MediaTransportError> {
        match self {
            Self::Native(connection) => connection
                .accept_uni()
                .await
                .map(MediaRecvStream::Native)
                .map_err(media_connection_error),
            Self::WebTransport(session) => session
                .accept_uni()
                .await
                .map(MediaRecvStream::WebTransport)
                .map_err(webtransport_session_error),
        }
    }

    pub async fn open_uni(&self) -> Result<MediaSendStream, MediaTransportError> {
        match self {
            Self::Native(connection) => connection
                .open_uni()
                .await
                .map(MediaSendStream::Native)
                .map_err(media_connection_error),
            Self::WebTransport(session) => session
                .open_uni()
                .await
                .map(MediaSendStream::WebTransport)
                .map_err(webtransport_session_error),
        }
    }

    pub async fn read_datagram(&self) -> Result<Bytes, MediaTransportError> {
        match self {
            Self::Native(connection) => connection
                .read_datagram()
                .await
                .map_err(media_connection_error),
            Self::WebTransport(session) => session
                .read_datagram()
                .await
                .map_err(webtransport_session_error),
        }
    }

    pub fn send_datagram(&self, data: Bytes) -> Result<(), MediaTransportError> {
        match self {
            Self::Native(connection) => connection
                .send_datagram(data)
                .map_err(media_datagram_write_error),
            Self::WebTransport(session) => session
                .send_datagram(data)
                .map_err(webtransport_session_error),
        }
    }

    pub fn max_datagram_size(&self) -> Option<usize> {
        match self {
            Self::Native(connection) => connection.max_datagram_size(),
            Self::WebTransport(session) => Some(session.max_datagram_size()),
        }
    }

    pub fn rtt(&self) -> std::time::Duration {
        match self {
            Self::Native(connection) => connection.rtt(),
            Self::WebTransport(session) => std::ops::Deref::deref(session.as_ref()).rtt(),
        }
    }

    pub fn stats(&self) -> quinn::ConnectionStats {
        match self {
            Self::Native(connection) => connection.stats(),
            Self::WebTransport(session) => std::ops::Deref::deref(session.as_ref()).stats(),
        }
    }

    pub async fn closed(&self) {
        match self {
            Self::Native(connection) => {
                connection.closed().await;
            }
            Self::WebTransport(session) => {
                session.closed().await;
            }
        }
    }

    pub fn close(&self, code: u32, reason: &[u8]) {
        match self {
            Self::Native(connection) => connection.close(code.into(), reason),
            Self::WebTransport(session) => {
                session.close(code, reason);
                let lingering = web_transport_quinn::Session::clone(session);
                tokio::spawn(async move {
                    lingering.closed().await;
                });
            }
        }
    }
}

pub enum MediaRecvStream {
    Native(quinn::RecvStream),
    WebTransport(web_transport_quinn::RecvStream),
}

impl MediaRecvStream {
    pub async fn read_chunk(&mut self, limit: usize) -> Result<Option<Bytes>, MediaTransportError> {
        assert!(limit > 0);
        match self {
            Self::Native(stream) => stream
                .read_chunk(limit, true)
                .await
                .map(|chunk| chunk.map(|chunk| chunk.bytes))
                .map_err(media_read_error),
            Self::WebTransport(stream) => stream
                .read_chunk(limit, true)
                .await
                .map(|chunk| chunk.map(|chunk| chunk.bytes))
                .map_err(webtransport_read_error),
        }
    }
}

pub enum MediaSendStream {
    Native(quinn::SendStream),
    WebTransport(web_transport_quinn::SendStream),
}

impl MediaSendStream {
    pub async fn write_all(&mut self, data: &[u8]) -> Result<(), MediaTransportError> {
        match self {
            Self::Native(stream) => stream.write_all(data).await.map_err(media_write_error),
            Self::WebTransport(stream) => stream
                .write_all(data)
                .await
                .map_err(webtransport_write_error),
        }
    }

    pub fn finish(&mut self) -> Result<(), MediaTransportError> {
        match self {
            Self::Native(stream) => match stream.finish() {
                Ok(()) => Ok(()),
                Err(_) => Err(MediaTransportError::WriteFailure),
            },
            Self::WebTransport(stream) => match stream.finish() {
                Ok(()) => Ok(()),
                Err(_) => Err(MediaTransportError::WriteFailure),
            },
        }
    }

    pub async fn stopped(&mut self) -> Result<(), MediaTransportError> {
        match self {
            Self::Native(stream) => match stream.stopped().await {
                Ok(None) => Ok(()),
                Ok(Some(_)) => Err(MediaTransportError::WriteFailure),
                Err(quinn::StoppedError::ConnectionLost(error)) => {
                    Err(media_connection_error(error))
                }
                Err(quinn::StoppedError::ZeroRttRejected) => Err(MediaTransportError::WriteFailure),
            },
            Self::WebTransport(stream) => std::future::poll_fn(|context| {
                web_transport_quinn::generic::poll::SendStream::poll_closed(stream, context)
            })
            .await
            .map_err(webtransport_write_error),
        }
    }

    pub fn set_priority(&self, priority: i32) -> Result<(), MediaTransportError> {
        match self {
            Self::Native(stream) => stream
                .set_priority(priority)
                .map_err(|_| MediaTransportError::WriteFailure),
            Self::WebTransport(stream) => stream
                .set_priority(priority)
                .map_err(|_| MediaTransportError::WriteFailure),
        }
    }
}

fn media_connection_error(error: quinn::ConnectionError) -> MediaTransportError {
    match classify_quic_connection_end(error) {
        QuicConnectionEnd::Closed => MediaTransportError::Closed,
        QuicConnectionEnd::TimedOut => MediaTransportError::TimedOut,
        QuicConnectionEnd::TransportFailure => MediaTransportError::TransportFailure,
    }
}

fn webtransport_session_error(error: web_transport_quinn::SessionError) -> MediaTransportError {
    match error {
        web_transport_quinn::SessionError::ConnectionError(error) => media_connection_error(error),
        web_transport_quinn::SessionError::WebTransportError(
            web_transport_quinn::WebTransportError::Closed(code, reason),
        ) => {
            drop(reason);
            if code == 0 {
                MediaTransportError::Closed
            } else {
                MediaTransportError::TransportFailure
            }
        }
        web_transport_quinn::SessionError::WebTransportError(
            web_transport_quinn::WebTransportError::ReadError(error),
        ) => media_read_exact_error(error),
        web_transport_quinn::SessionError::WebTransportError(
            web_transport_quinn::WebTransportError::WriteError(error),
        ) => media_write_error(error),
        web_transport_quinn::SessionError::WebTransportError(
            web_transport_quinn::WebTransportError::UnknownSession,
        ) => MediaTransportError::TransportFailure,
        web_transport_quinn::SessionError::SendDatagramError(error) => {
            media_datagram_write_error(error)
        }
    }
}

fn media_read_exact_error(error: quinn::ReadExactError) -> MediaTransportError {
    match error {
        quinn::ReadExactError::FinishedEarly(_) => MediaTransportError::ReadFailure,
        quinn::ReadExactError::ReadError(error) => media_read_error(error),
    }
}

fn media_datagram_write_error(error: quinn::SendDatagramError) -> MediaTransportError {
    match error {
        quinn::SendDatagramError::ConnectionLost(error) => media_connection_error(error),
        quinn::SendDatagramError::UnsupportedByPeer
        | quinn::SendDatagramError::Disabled
        | quinn::SendDatagramError::TooLarge => MediaTransportError::WriteFailure,
    }
}

fn media_read_error(error: quinn::ReadError) -> MediaTransportError {
    match error {
        quinn::ReadError::ConnectionLost(error) => media_connection_error(error),
        quinn::ReadError::Reset(_)
        | quinn::ReadError::ClosedStream
        | quinn::ReadError::IllegalOrderedRead
        | quinn::ReadError::ZeroRttRejected => MediaTransportError::ReadFailure,
    }
}

fn webtransport_read_error(error: web_transport_quinn::ReadError) -> MediaTransportError {
    match error {
        web_transport_quinn::ReadError::SessionError(error) => webtransport_session_error(error),
        web_transport_quinn::ReadError::Reset(_)
        | web_transport_quinn::ReadError::InvalidReset(_)
        | web_transport_quinn::ReadError::ClosedStream
        | web_transport_quinn::ReadError::IllegalOrderedRead => MediaTransportError::ReadFailure,
    }
}

fn media_write_error(error: quinn::WriteError) -> MediaTransportError {
    match error {
        quinn::WriteError::ConnectionLost(error) => media_connection_error(error),
        quinn::WriteError::Stopped(_)
        | quinn::WriteError::ClosedStream
        | quinn::WriteError::ZeroRttRejected => MediaTransportError::WriteFailure,
    }
}

fn webtransport_write_error(error: web_transport_quinn::WriteError) -> MediaTransportError {
    match error {
        web_transport_quinn::WriteError::SessionError(error) => webtransport_session_error(error),
        web_transport_quinn::WriteError::Stopped(_)
        | web_transport_quinn::WriteError::InvalidStopped(_)
        | web_transport_quinn::WriteError::ClosedStream => MediaTransportError::WriteFailure,
    }
}
