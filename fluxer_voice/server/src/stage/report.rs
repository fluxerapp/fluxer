// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::stage::{
    AudienceCount, STAGE_SPEAKING_EDGES_MAX, StageSpeakingEdge,
};

pub const STAGE_REPORT_INTERVAL: Duration = Duration::from_secs(1);

#[derive(Debug, Default)]
struct Edges {
    local: BTreeMap<u32, StageSpeakingEdge>,
    pending: BTreeMap<u32, StageSpeakingEdge>,
}

impl Edges {
    fn record(&mut self, edge: StageSpeakingEdge) {
        self.local.insert(edge.ssrc, edge.clone());
        self.pending.insert(edge.ssrc, edge);
    }

    fn retain(&mut self, keep: impl Fn(&StageSpeakingEdge) -> bool) {
        self.local.retain(|_, edge| keep(edge));
        self.pending.retain(|_, edge| keep(edge));
    }

    fn take(&mut self, ready: impl Fn(&StageSpeakingEdge) -> bool) -> Vec<StageSpeakingEdge> {
        let ssrcs: Vec<u32> = self
            .pending
            .values()
            .filter(|edge| ready(edge))
            .map(|edge| edge.ssrc)
            .take(STAGE_SPEAKING_EDGES_MAX)
            .collect();
        ssrcs
            .into_iter()
            .filter_map(|ssrc| self.pending.remove(&ssrc))
            .collect()
    }

    fn requeue(&mut self) {
        for (ssrc, edge) in &self.local {
            self.pending.entry(*ssrc).or_insert_with(|| edge.clone());
        }
    }
}

#[derive(Debug, Default)]
pub struct Reports {
    children: BTreeMap<Arc<str>, AudienceCount>,
    edges: Edges,
    flags: Edges,
    flags_at_ms: u64,
    reported_at: Option<Instant>,
}

impl Reports {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn child(&mut self, peer: &Arc<str>, count: AudienceCount) {
        self.children.insert(Arc::clone(peer), count);
    }

    pub fn forget(&mut self, peer: &str) {
        self.children.remove(peer);
    }

    pub fn subtree(&self, tree_epoch: u64, listeners: u64, speakers: u32) -> AudienceCount {
        let mut count = AudienceCount {
            tree_epoch,
            listeners,
            speakers,
            nodes: 1,
        };
        for child in self.children.values() {
            count.listeners = count.listeners.saturating_add(child.listeners);
            count.nodes = count.nodes.saturating_add(child.nodes);
        }
        count
    }

    pub fn local_edge(&mut self, edge: StageSpeakingEdge) {
        self.edges.record(edge);
    }

    pub fn local_flags(&mut self, mut edge: StageSpeakingEdge) {
        edge.at_ms = edge.at_ms.max(self.flags_at_ms.saturating_add(1));
        self.flags_at_ms = edge.at_ms;
        self.flags.record(edge);
    }

    pub fn forget_local(&mut self, conn: &str) {
        self.edges.retain(|edge| edge.conn != conn);
        self.flags.retain(|edge| edge.conn != conn);
    }

    pub fn local_ssrcs(&mut self, conn: &str, ssrcs: [u32; 2]) {
        let keep = |edge: &StageSpeakingEdge| edge.conn != conn || ssrcs.contains(&edge.ssrc);
        self.edges.retain(keep);
        self.flags.retain(keep);
    }

    pub fn take_pending(&mut self) -> Vec<StageSpeakingEdge> {
        self.edges.take(|_| true)
    }

    pub fn take_flags(
        &mut self,
        ready: impl Fn(&StageSpeakingEdge) -> bool,
    ) -> Vec<StageSpeakingEdge> {
        self.flags.take(ready)
    }

    pub fn due(&mut self, now: Instant) -> bool {
        if self
            .reported_at
            .is_some_and(|at| now.saturating_duration_since(at) < STAGE_REPORT_INTERVAL)
        {
            return false;
        }
        self.reported_at = Some(now);
        self.edges.requeue();
        self.flags.requeue();
        true
    }
}
