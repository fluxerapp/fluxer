// SPDX-License-Identifier: AGPL-3.0-or-later

use std::net::IpAddr;

use quinn::Connection;
use tokio::time::Instant;
use zeroize::Zeroizing;

use crate::early_media::{EarlyAdmission, EarlyMediaDesk};
use crate::migrate::link::{LinkDesk, negotiated_alpn};
use crate::sfu::media_transport::{MediaConnection, MediaRecvStream, MediaTransportError};
use crate::sfu::metrics::add_atomic_counter;
use crate::sfu::transport_quic::PendingIncomingSession;
use fluxer_voice_protocol::link::ALPN_LINK;
use fluxer_voice_protocol::link::stage::ALPN_STAGE_LINK;
use fluxer_voice_protocol::quic::framing::{
    ClientSetupCredential, ClientSetupFrameDecoder, DecodedClientSetup, EarlyMediaBinding,
    MEDIA_DATAGRAM_TRANSPORT_LEN_MIN, negotiate_media_capabilities,
};
use fluxer_voice_protocol::quic::protocol::{
    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE, MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE, MediaTransport,
    valid_webtransport_request as validate_webtransport_request,
};

use super::admission::QuicAdmissionMetrics;
use super::plane::{ControlPlane, IncomingRouteOutcome};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MediaAdmissionOutcome {
    Admitted,
    Rejected,
    Overloaded,
    Unavailable,
}

pub(super) async fn admit_connection(
    plane: &ControlPlane,
    connection: Connection,
) -> MediaAdmissionOutcome {
    match negotiated_alpn(&connection).as_deref() {
        Some(ALPN_LINK) => return admit_link(plane.link_desk(), connection).await,
        Some(ALPN_STAGE_LINK) => return admit_link(plane.stage_link_desk(), connection).await,
        _ => {}
    }
    let remote_ip = connection.remote_address().ip().to_canonical();
    let Some(connection) = negotiate_media_transport(connection, plane.admission_metrics()).await
    else {
        return MediaAdmissionOutcome::Rejected;
    };
    let (send, mut recv) = match connection.accept_bi().await {
        Ok(streams) => streams,
        Err(err) => {
            tracing::debug!(?err, "control stream not accepted");
            return MediaAdmissionOutcome::Rejected;
        }
    };
    let mut setup_decoder = ClientSetupFrameDecoder::new();
    let Some(setup) = read_client_setup(&connection, &mut recv, &mut setup_decoder).await else {
        return MediaAdmissionOutcome::Rejected;
    };
    let Some(media_capabilities) = negotiate_media_capabilities(setup.capabilities) else {
        connection.close(
            MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
            b"media capability mismatch",
        );
        return MediaAdmissionOutcome::Rejected;
    };
    let control_receive_buffer = setup_decoder.into_remaining();
    let connect_token = match setup.credential {
        ClientSetupCredential::ConnectToken(token) => token,
        ClientSetupCredential::VoiceToken { binding, token } => {
            let Some(desk) = plane.early_media() else {
                connection.close(
                    MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
                    b"early media not offered",
                );
                return MediaAdmissionOutcome::Rejected;
            };
            match early_connect_token(desk, &connection, &token, &binding, remote_ip).await {
                Some(connect_token) => connect_token,
                None => return MediaAdmissionOutcome::Rejected,
            }
        }
    };
    match plane
        .route_incoming(PendingIncomingSession {
            connection,
            control_send: send,
            control_recv: recv,
            control_receive_buffer,
            connect_token,
            media_capabilities,
        })
        .await
    {
        IncomingRouteOutcome::Routed => MediaAdmissionOutcome::Admitted,
        IncomingRouteOutcome::UnknownToken => MediaAdmissionOutcome::Rejected,
        IncomingRouteOutcome::Overloaded => MediaAdmissionOutcome::Overloaded,
        IncomingRouteOutcome::WorkerUnavailable => MediaAdmissionOutcome::Unavailable,
    }
}

async fn admit_link(
    desk: Option<&std::sync::Arc<LinkDesk>>,
    connection: Connection,
) -> MediaAdmissionOutcome {
    let Some(desk) = desk else {
        connection.close(
            MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(),
            b"links not offered",
        );
        return MediaAdmissionOutcome::Rejected;
    };
    if desk.accept(connection).await {
        MediaAdmissionOutcome::Admitted
    } else {
        MediaAdmissionOutcome::Rejected
    }
}

async fn early_connect_token(
    desk: &std::sync::Arc<EarlyMediaDesk>,
    connection: &MediaConnection,
    voice_token: &[u8],
    binding: &EarlyMediaBinding,
    remote_ip: IpAddr,
) -> Option<Zeroizing<Vec<u8>>> {
    let ticket = match desk.admit(voice_token, binding, remote_ip, Instant::now()) {
        Ok(EarlyAdmission::Bound(token)) => return Some(Zeroizing::new(token.to_vec())),
        Ok(EarlyAdmission::Waiting(ticket)) => ticket,
        Err(refusal) => {
            connection.close(
                MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
                refusal.close_reason(),
            );
            return None;
        }
    };
    let bound = tokio::select! {
        bound = ticket.bound() => bound,
        () = connection.closed() => None,
    };
    match bound {
        Some(token) => Some(Zeroizing::new(token.to_vec())),
        None => {
            connection.close(
                MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
                b"early media was not bound in time",
            );
            None
        }
    }
}

async fn read_client_setup(
    connection: &MediaConnection,
    recv: &mut MediaRecvStream,
    decoder: &mut ClientSetupFrameDecoder,
) -> Option<DecodedClientSetup> {
    loop {
        match decoder.try_decode() {
            Ok(Some(setup)) => return Some(setup),
            Ok(None) => {}
            Err(_) => {
                connection.close(
                    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
                    b"malformed client setup frame",
                );
                return None;
            }
        }
        let chunk = match recv.read_chunk(decoder.read_capacity()).await {
            Ok(Some(chunk)) => chunk,
            Ok(None) | Err(MediaTransportError::Closed) => {
                connection.close(
                    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
                    b"control stream closed before client setup",
                );
                return None;
            }
            Err(MediaTransportError::TimedOut) => {
                connection.close(
                    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
                    b"control stream timed out before client setup",
                );
                return None;
            }
            Err(
                MediaTransportError::TransportFailure
                | MediaTransportError::ReadFailure
                | MediaTransportError::WriteFailure,
            ) => {
                connection.close(
                    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
                    b"control transport failed before client setup",
                );
                return None;
            }
        };
        if decoder.extend_from_slice(&chunk).is_err() {
            connection.close(
                MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
                b"malformed client setup frame",
            );
            return None;
        }
    }
}

async fn negotiate_media_transport(
    connection: Connection,
    metrics: &QuicAdmissionMetrics,
) -> Option<MediaConnection> {
    match negotiated_alpn(&connection).as_deref() {
        Some(alpn) if alpn == MediaTransport::NativeQuic.alpn() => {
            if !media_datagram_transport_is_admissible(&connection) {
                add_atomic_counter(&metrics.admission_refused, 1);
                connection.close(
                    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(),
                    b"datagram transport too small",
                );
                return None;
            }
            Some(MediaConnection::Native(connection))
        }
        Some(alpn) if alpn == MediaTransport::WebTransport.alpn() => {
            accept_webtransport(connection, metrics).await
        }
        _ => {
            connection.close(
                MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(),
                b"unsupported application protocol",
            );
            None
        }
    }
}

fn media_datagram_transport_is_admissible(connection: &Connection) -> bool {
    let Some(max_datagram_size) = connection.max_datagram_size() else {
        return false;
    };
    max_datagram_size >= MEDIA_DATAGRAM_TRANSPORT_LEN_MIN
}

async fn accept_webtransport(
    connection: Connection,
    metrics: &QuicAdmissionMetrics,
) -> Option<MediaConnection> {
    let request = match web_transport_quinn::Request::accept(connection).await {
        Ok(request) => request,
        Err(err) => {
            add_atomic_counter(&metrics.webtransport_rejects, 1);
            tracing::debug!(?err, "webtransport handshake failed");
            return None;
        }
    };
    if !media_datagram_transport_is_admissible(request.conn()) {
        add_atomic_counter(&metrics.webtransport_rejects, 1);
        if let Err(err) = request
            .reject(web_transport_quinn::http::StatusCode::BAD_REQUEST)
            .await
        {
            tracing::debug!(?err, "webtransport datagram rejection failed");
        }
        return None;
    }
    if !valid_webtransport_request(&request) {
        add_atomic_counter(&metrics.webtransport_rejects, 1);
        if let Err(err) = request
            .reject(web_transport_quinn::http::StatusCode::FORBIDDEN)
            .await
        {
            tracing::debug!(?err, "invalid webtransport request rejection failed");
        }
        return None;
    }
    match request.ok().await {
        Ok(session) => {
            if session.max_datagram_size() < MEDIA_DATAGRAM_TRANSPORT_LEN_MIN {
                add_atomic_counter(&metrics.webtransport_rejects, 1);
                session.close(
                    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
                    b"datagram transport too small",
                );
                return None;
            }
            Some(MediaConnection::WebTransport(Box::new(session)))
        }
        Err(err) => {
            add_atomic_counter(&metrics.webtransport_rejects, 1);
            tracing::debug!(?err, "webtransport session acceptance failed");
            None
        }
    }
}

fn valid_webtransport_request(request: &web_transport_quinn::Request) -> bool {
    validate_webtransport_request(
        request.url.scheme(),
        request.url.path(),
        request.url.query().is_some(),
        request.url.fragment().is_some(),
    )
}

pub(super) fn media_alpn() -> Vec<Vec<u8>> {
    MediaTransport::ALL
        .iter()
        .map(|transport| transport.alpn().to_vec())
        .chain([ALPN_LINK.to_vec(), ALPN_STAGE_LINK.to_vec()])
        .collect()
}
