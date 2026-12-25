// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::{Arc, OnceLock, Weak};

use fluxer_voice_protocol::link::stage::AudienceCount;
use fluxer_voice_protocol::migrate::control::MigRefusal;
use fluxer_voice_protocol::stage::{StageAttach, StageDetach, StageStatus, StageStatusQuery};
use tokio::sync::{mpsc, oneshot};

use crate::channel::api::{ChannelCommand, RoomId};
use crate::channel::stage::{StageCommand, StageCounts, StagePresence};
use crate::control::view::ControlRooms;
use crate::migrate::link::{LinkConnection, LinkDesk};
use crate::migrate::link_media::ChannelGraphs;
use crate::sfu::forward::SharedChannelGraph;
use crate::stage::reroot::DEPOSED_CLOSE_CODE;
use crate::stage::roster::RosterEffect;
use crate::stage::{StageDesk, StageHost};

type GraphSlot = Arc<OnceLock<Weak<dyn ChannelGraphs>>>;
type SpanSlot = Arc<OnceLock<Weak<dyn SpanYields>>>;

pub trait SpanYields: Send + Sync {
    fn yield_span_ssrcs(&self, room: &str, ssrcs: &[u32]);
}

pub struct RoomsStageHost {
    rooms: Arc<dyn ControlRooms>,
    graphs: GraphSlot,
    spans: SpanSlot,
}

impl RoomsStageHost {
    fn post(&self, room: &str, command: StageCommand) {
        if let Some(handle) = self.rooms.find(&RoomId(room.to_owned())) {
            handle.post(ChannelCommand::Stage(command));
        }
    }
}

impl StageHost for RoomsStageHost {
    fn channel_graph(&self, channel_id: u64) -> Option<SharedChannelGraph> {
        self.graphs.get()?.upgrade()?.channel_graph(channel_id)
    }

    fn census(&self, room: &str) -> StageCounts {
        self.rooms
            .find(&RoomId(room.to_owned()))
            .and_then(|handle| handle.stage_counts())
            .unwrap_or_default()
    }

    fn roster(&self, room: &str, _effects: Vec<RosterEffect>) {
        self.post(room, StageCommand::Roster);
    }

    fn tree(&self, room: &str) {
        self.post(room, StageCommand::Tree);
    }

    fn installed(&self, room: &str, conns: Vec<String>) {
        self.post(room, StageCommand::Installed(conns));
    }

    fn speaking(&self, room: &str) {
        self.post(room, StageCommand::Speaking);
    }

    fn close_room(&self, room: &str, code: u16) {
        if code != DEPOSED_CLOSE_CODE {
            return;
        }
        if let Some(handle) = self.rooms.find(&RoomId(room.to_owned())) {
            let (reply, _) = oneshot::channel();
            handle.post(ChannelCommand::Shutdown { reply });
        }
    }

    fn refused(&self, room: &str, conn: &str) {
        self.post(room, StageCommand::Refused(conn.to_owned()));
    }

    fn yield_ssrcs(&self, room: &str, channel_id: u64, ssrcs: Vec<u32>) {
        let holder = self
            .rooms
            .hosted()
            .into_iter()
            .find(|handle| handle.room().channel_id() == Some(channel_id));
        let Some(handle) = holder else {
            return;
        };
        if let Some(spans) = self.spans.get().and_then(Weak::upgrade) {
            spans.yield_span_ssrcs(&handle.room().0, &ssrcs);
        }
        handle.post(ChannelCommand::Stage(StageCommand::Yield {
            room: room.to_owned(),
            ssrcs,
        }));
    }

    fn renumber(&self, room: &str, conn: &str, ssrc: u32) {
        self.post(
            room,
            StageCommand::Renumber {
                conn: conn.to_owned(),
                ssrc,
            },
        );
    }
}

impl SpanYields for crate::control::migrate::MigDesk {
    fn yield_span_ssrcs(&self, room: &str, ssrcs: &[u32]) {
        self.yield_remote_ssrcs(room, ssrcs);
    }
}

pub struct StageControl {
    desk: Arc<StageDesk>,
    graphs: GraphSlot,
    spans: SpanSlot,
    _host: Arc<dyn StageHost>,
}

impl StageControl {
    pub fn new(server_id: &str, rooms: Arc<dyn ControlRooms>) -> Self {
        let graphs = GraphSlot::default();
        let spans = SpanSlot::default();
        let host: Arc<dyn StageHost> = Arc::new(RoomsStageHost {
            rooms: Arc::clone(&rooms),
            graphs: Arc::clone(&graphs),
            spans: Arc::clone(&spans),
        });
        let control = Self::built(server_id, host, graphs, spans);
        let presence: Weak<dyn StagePresence> = Arc::downgrade(&control.desk) as _;
        rooms.bind_stage(presence);
        control
    }

    pub fn with_host(server_id: &str, host: Arc<dyn StageHost>) -> Self {
        Self::built(server_id, host, GraphSlot::default(), SpanSlot::default())
    }

    fn built(
        server_id: &str,
        host: Arc<dyn StageHost>,
        graphs: GraphSlot,
        spans: SpanSlot,
    ) -> Self {
        let weak: Weak<dyn StageHost> = Arc::downgrade(&host);
        Self {
            desk: StageDesk::new(server_id, weak),
            graphs,
            spans,
            _host: host,
        }
    }

    pub fn bind_spans(&self, spans: Weak<dyn SpanYields>) {
        assert!(
            self.spans.set(spans).is_ok(),
            "the span yields are bound once"
        );
    }

    pub fn serve(
        &self,
        endpoint: quinn::Endpoint,
        links: Arc<LinkDesk>,
        established: mpsc::Receiver<LinkConnection>,
        graphs: Weak<dyn ChannelGraphs>,
    ) {
        assert!(
            self.graphs.set(graphs).is_ok(),
            "the stage graphs are attached once"
        );
        self.desk.serve(endpoint, links, established);
    }

    pub fn stop(&self) {
        self.desk.stop();
    }

    pub fn desk(&self) -> &Arc<StageDesk> {
        &self.desk
    }

    pub fn capabilities(&self) -> Vec<String> {
        self.desk.capabilities()
    }

    pub fn total(&self, room: &str) -> Option<AudienceCount> {
        self.desk.total(room)
    }

    pub async fn attach(&self, body: StageAttach) -> Result<StageStatus, MigRefusal> {
        self.desk.attach(body).await
    }

    pub fn detach(&self, body: &StageDetach) -> Result<StageStatus, MigRefusal> {
        self.desk.detach(body)
    }

    pub fn status(&self, body: &StageStatusQuery) -> Result<StageStatus, MigRefusal> {
        self.desk.status(&body.room)
    }
}
