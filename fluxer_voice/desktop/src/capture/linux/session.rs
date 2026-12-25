// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use super::dmabuf::DmabufFeedback;
use super::events::{EventGate, LinuxCaptureEvent, LinuxCaptureEvents};
use super::formats::DmabufPolicy;
use super::geometry::{CaptureGeometry, FrameSize, clamp_screen_frame_rate};
use super::pipewire::{
    CaptureCounters, NegotiatedFormat, PipeWireCapture, PipeWireError, PipeWireRemote,
    PipeWireRequest,
};
use super::policy::{
    CursorPlan, ParentWindow, PortalFailure, RestoreToken, ShareFailureCode, SourceSelection,
};
use super::portal::{PortalRequest, PortalSession, PortalShare, SessionWatch, open_share};
use super::sink::LinuxFrameSink;
use super::start_retry::{OpenFailure, Opened, ShareOpener, open_with_dmabuf_fallback};
use super::streams::PortalSourceKind;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinuxCaptureRequest {
    pub selection: SourceSelection,
    pub frame_rate: u32,
    pub max_size: Option<FrameSize>,
    pub show_cursor: bool,
    pub parent_window: ParentWindow,
    pub restore_token: Option<RestoreToken>,
    pub persist: bool,
    pub dmabuf: DmabufPolicy,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinuxCaptureStarted {
    pub dmabuf_downgraded: bool,
    pub source: Option<PortalSourceKind>,
    pub node_id: u32,
    pub source_size: Option<FrameSize>,
    pub negotiated: NegotiatedFormat,
    pub output: FrameSize,
    pub cursor: CursorPlan,
    pub portal_version: u32,
    pub restored_from_token: bool,
    pub restore_token: Option<RestoreToken>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LinuxCaptureError {
    Portal(PortalFailure),
    PipeWire {
        error: PipeWireError,
        restore_token: Option<RestoreToken>,
    },
}

impl LinuxCaptureError {
    pub const fn code(&self) -> ShareFailureCode {
        match self {
            Self::Portal(failure) => failure.code(),
            Self::PipeWire { .. } => ShareFailureCode::Error,
        }
    }

    pub fn restore_token(&self) -> Option<&RestoreToken> {
        match self {
            Self::Portal(_) => None,
            Self::PipeWire { restore_token, .. } => restore_token.as_ref(),
        }
    }
}

impl std::fmt::Display for LinuxCaptureError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Portal(failure) => failure.fmt(formatter),
            Self::PipeWire { error, .. } => error.fmt(formatter),
        }
    }
}

impl std::error::Error for LinuxCaptureError {}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinuxCaptureDiagnostics {
    pub started: LinuxCaptureStarted,
    pub current: Option<NegotiatedFormat>,
    pub counters: CaptureCounters,
    pub running: bool,
}

struct PortalHold {
    watch: SessionWatch,
    session: PortalSession,
}

pub struct LinuxScreenCapture {
    portal: Option<PortalHold>,
    stream: PipeWireCapture,
    gate: EventGate,
    started: LinuxCaptureStarted,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GamescopeCaptureRequest {
    pub node_id: u32,
    pub frame_rate: u32,
    pub max_size: Option<FrameSize>,
    pub dmabuf: DmabufPolicy,
}

struct PortalOpener<'a> {
    request: &'a LinuxCaptureRequest,
    frame_rate: u32,
    sink: Arc<dyn LinuxFrameSink>,
    events: Arc<dyn LinuxCaptureEvents>,
    cancel: &'a AtomicBool,
}

struct OpenedShare {
    share: PortalShare,
    gate: EventGate,
}

impl ShareOpener for PortalOpener<'_> {
    type Share = OpenedShare;
    type Stream = (PipeWireCapture, NegotiatedFormat);
    type StreamError = PipeWireError;

    fn open_share(
        &mut self,
        restore_token: Option<RestoreToken>,
    ) -> Result<OpenedShare, PortalFailure> {
        let share = open_share(
            &PortalRequest {
                selection: self.request.selection,
                show_cursor: self.request.show_cursor,
                parent_window: self.request.parent_window.clone(),
                restore_token,
                persist: self.request.persist,
            },
            self.cancel,
        )?;
        Ok(OpenedShare {
            share,
            gate: EventGate::new(Arc::clone(&self.events)),
        })
    }

    fn issued_token(share: &OpenedShare) -> Option<RestoreToken> {
        share.share.restore_token.clone()
    }

    fn open_stream(
        &mut self,
        share: &mut OpenedShare,
        dmabuf: DmabufPolicy,
    ) -> Result<(PipeWireCapture, NegotiatedFormat), PipeWireError> {
        let remote = share
            .share
            .remote
            .try_clone()
            .map_err(|_| PipeWireError::DaemonUnreachable)?;
        PipeWireCapture::open(PipeWireRequest {
            remote: PipeWireRemote::Portal(remote),
            node_id: share.share.stream.node_id,
            frame_rate: self.frame_rate,
            geometry: CaptureGeometry::plan(source_size(&share.share), self.request.max_size),
            dmabuf,
            sink: Arc::clone(&self.sink),
            gate: share.gate.clone(),
        })
    }

    fn closed_during_negotiation(error: &PipeWireError) -> bool {
        *error == PipeWireError::ClosedDuringNegotiation
    }

    fn close_share(&mut self, mut share: OpenedShare) {
        share.gate.close();
        if let Err(close) = share.share.session.close() {
            eprintln!("fluxer-voice: portal session close after PipeWire failure: {close}");
        }
    }
}

fn source_size(share: &PortalShare) -> Option<FrameSize> {
    share
        .stream
        .size
        .map(|(width, height)| FrameSize::new(width, height))
}

impl LinuxScreenCapture {
    pub fn start(
        request: LinuxCaptureRequest,
        sink: Arc<dyn LinuxFrameSink>,
        events: Arc<dyn LinuxCaptureEvents>,
        cancel: &AtomicBool,
    ) -> Result<Self, LinuxCaptureError> {
        let mut opener = PortalOpener {
            request: &request,
            frame_rate: clamp_screen_frame_rate(request.frame_rate),
            sink,
            events,
            cancel,
        };
        let opened = open_with_dmabuf_fallback(
            &mut opener,
            request.restore_token.clone(),
            request.dmabuf.clone(),
        )
        .map_err(|failure| match failure {
            OpenFailure::Portal(failure) => LinuxCaptureError::Portal(failure),
            OpenFailure::Stream {
                error,
                restore_token,
            } => LinuxCaptureError::PipeWire {
                error,
                restore_token,
            },
        })?;
        let Opened {
            share: OpenedShare { share, gate },
            stream: (mut stream, negotiated),
            dmabuf_downgraded,
        } = opened;
        let source_size = source_size(&share);
        let mut session = share.session;
        let notifier = stream.source_closed_notifier();
        let watch = match session.watch_closed(move || notifier.notify()) {
            Ok(watch) => watch,
            Err(failure) => {
                gate.close();
                if let Err(error) = stream.stop() {
                    eprintln!("fluxer-voice: PipeWire stop after a portal watch failure: {error}");
                }
                if let Err(close) = session.close() {
                    eprintln!("fluxer-voice: portal session close after a watch failure: {close}");
                }
                return Err(LinuxCaptureError::Portal(failure));
            }
        };
        let started = LinuxCaptureStarted {
            dmabuf_downgraded,
            source: share.stream.kind,
            node_id: share.stream.node_id,
            source_size,
            negotiated,
            output: negotiated.delivered,
            cursor: share.cursor,
            portal_version: share.version,
            restored_from_token: share.restored_from_token,
            restore_token: share.restore_token,
        };
        if dmabuf_downgraded {
            gate.emit(
                LinuxCaptureEvent::Diagnostic,
                "the PipeWire node closed while negotiating DMA-BUF, the share reopened with shared memory buffers",
            );
        }
        gate.emit(
            LinuxCaptureEvent::Diagnostic,
            &format!(
                "portal v{} {} node {} via {} {} {}x{} at {} fps, cursor {:?}, restored {}",
                started.portal_version,
                started.source.map_or("unknown", PortalSourceKind::as_str),
                started.node_id,
                negotiated.transport.label(),
                negotiated.format.label(),
                negotiated.size.width,
                negotiated.size.height,
                negotiated.frame_rate,
                started.cursor,
                started.restored_from_token
            ),
        );
        Ok(Self {
            portal: Some(PortalHold { watch, session }),
            stream,
            gate,
            started,
        })
    }

    pub fn start_gamescope(
        request: GamescopeCaptureRequest,
        sink: Arc<dyn LinuxFrameSink>,
        events: Arc<dyn LinuxCaptureEvents>,
    ) -> Result<Self, LinuxCaptureError> {
        let gate = EventGate::new(events);
        let opened = PipeWireCapture::open(PipeWireRequest {
            remote: PipeWireRemote::Session,
            node_id: request.node_id,
            frame_rate: clamp_screen_frame_rate(request.frame_rate),
            geometry: CaptureGeometry::plan(None, request.max_size),
            dmabuf: request.dmabuf,
            sink,
            gate: gate.clone(),
        });
        let (stream, negotiated) = match opened {
            Ok(opened) => opened,
            Err(error) => {
                gate.close();
                return Err(LinuxCaptureError::PipeWire {
                    error,
                    restore_token: None,
                });
            }
        };
        let started = LinuxCaptureStarted {
            dmabuf_downgraded: false,
            source: None,
            node_id: request.node_id,
            source_size: None,
            negotiated,
            output: negotiated.delivered,
            cursor: CursorPlan::Omitted,
            portal_version: 0,
            restored_from_token: false,
            restore_token: None,
        };
        gate.emit(
            LinuxCaptureEvent::Diagnostic,
            &format!(
                "gamescope node {} via {} {} {}x{} at {} fps",
                request.node_id,
                negotiated.transport.label(),
                negotiated.format.label(),
                negotiated.size.width,
                negotiated.size.height,
                negotiated.frame_rate
            ),
        );
        Ok(Self {
            portal: None,
            stream,
            gate,
            started,
        })
    }

    pub fn started(&self) -> &LinuxCaptureStarted {
        &self.started
    }

    pub fn is_running(&self) -> bool {
        self.stream.is_running()
    }

    pub fn dmabuf_feedback(&self, feedback: DmabufFeedback) {
        self.stream.dmabuf_feedback(feedback);
    }

    pub fn diagnostics(&self) -> LinuxCaptureDiagnostics {
        LinuxCaptureDiagnostics {
            started: self.started.clone(),
            current: self.stream.negotiated(),
            counters: self.stream.counters(),
            running: self.stream.is_running(),
        }
    }

    pub fn stop(&mut self) -> Result<(), String> {
        if let Some(portal) = &mut self.portal {
            portal.watch.stop();
        }
        let stream = self.stream.stop().map_err(|error| error.to_string());
        let session = match &mut self.portal {
            Some(portal) => portal.session.close().map_err(|error| error.to_string()),
            None => Ok(()),
        };
        self.gate.close();
        stream.and(session)
    }
}

impl Drop for LinuxScreenCapture {
    fn drop(&mut self) {
        if let Err(error) = self.stop() {
            eprintln!("fluxer-voice: Linux screen capture drop: {error}");
        }
    }
}
