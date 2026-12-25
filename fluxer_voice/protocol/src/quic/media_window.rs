// SPDX-License-Identifier: AGPL-3.0-or-later

use std::any::Any;
use std::sync::Arc;
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};
use std::time::{Duration, Instant};

use quinn::congestion::{BbrConfig, Controller, ControllerFactory, ControllerMetrics};
use quinn_proto::RttEstimator;

use crate::quic::ack_silence::{
    ack_silence_probe_limit_bytes, ack_silence_slot_after, ack_silence_slot_open,
};
use crate::quic::protocol::SERVER_DATAGRAM_SEND_BUFFER_BYTES;

pub const MEDIA_WINDOW_HEADROOM_PERMILLE: u64 = 2_500;
pub const MEDIA_WINDOW_RTT_FLOOR: Duration = Duration::from_millis(25);
pub const MEDIA_WINDOW_KEYFRAME_ALLOWANCE: Duration = Duration::from_millis(100);
pub const MEDIA_WINDOW_MIN_DATAGRAMS: u64 = 2;
pub const MEDIA_WINDOW_REALTIME_RESERVE_BYTES: u64 = 64 * 1024;
pub const MEDIA_QUINN_LANE_DATAGRAMS: usize = 3;
pub const MEDIA_QUINN_QUEUE_TIME: Duration = Duration::from_millis(10);
pub const LINK_WINDOW_RTT_MAX: Duration = Duration::from_millis(50);

#[derive(Debug)]
pub struct MediaWindowLink {
    epoch: Instant,
    mtu: AtomicU64,
    ack_seq: AtomicU64,
    probe_slot_micros: AtomicU64,
    probe_limit: AtomicU64,
    pacing_bps: AtomicU32,
    media_window: AtomicU64,
    in_flight: AtomicU64,
    acked_packets: AtomicU64,
    ce_marks: AtomicU64,
    lost_bytes: AtomicU64,
    persistent_congestion: AtomicU64,
    smoothed_rtt_us: AtomicU64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct MediaWindowSignals {
    pub acked_packets: u64,
    pub ce_marks: u64,
    pub lost_bytes: u64,
    pub persistent_congestion: u64,
}

impl MediaWindowSignals {
    #[must_use]
    pub fn since(self, earlier: Self) -> Self {
        Self {
            acked_packets: self.acked_packets.saturating_sub(earlier.acked_packets),
            ce_marks: self.ce_marks.saturating_sub(earlier.ce_marks),
            lost_bytes: self.lost_bytes.saturating_sub(earlier.lost_bytes),
            persistent_congestion: self
                .persistent_congestion
                .saturating_sub(earlier.persistent_congestion),
        }
    }
}

impl MediaWindowLink {
    fn new(epoch: Instant, mtu: u16) -> Self {
        Self {
            epoch,
            mtu: AtomicU64::new(u64::from(mtu)),
            ack_seq: AtomicU64::new(0),
            probe_slot_micros: AtomicU64::new(ack_silence_slot_after(0)),
            probe_limit: AtomicU64::new(0),
            pacing_bps: AtomicU32::new(0),
            media_window: AtomicU64::new(0),
            in_flight: AtomicU64::new(0),
            acked_packets: AtomicU64::new(0),
            ce_marks: AtomicU64::new(0),
            lost_bytes: AtomicU64::new(0),
            persistent_congestion: AtomicU64::new(0),
            smoothed_rtt_us: AtomicU64::new(0),
        }
    }

    fn micros_since_epoch(&self, at: Instant) -> u64 {
        u64::try_from(at.saturating_duration_since(self.epoch).as_micros()).unwrap_or(u64::MAX)
    }

    fn restart_silence(&self, now: Instant) {
        self.ack_seq.fetch_add(1, Ordering::SeqCst);
        self.probe_slot_micros.store(
            ack_silence_slot_after(self.micros_since_epoch(now)),
            Ordering::SeqCst,
        );
        self.probe_limit.store(0, Ordering::SeqCst);
    }

    fn silence_probe_limit(&self, now: Instant) -> u64 {
        let seq = self.ack_seq.load(Ordering::SeqCst);
        let slot = self.probe_slot_micros.load(Ordering::SeqCst);
        let now_micros = self.micros_since_epoch(now);
        if ack_silence_slot_open(now_micros, slot) {
            self.open_probe_slot(seq, slot, now_micros);
        }
        self.probe_limit.load(Ordering::SeqCst)
    }

    fn open_probe_slot(&self, seq: u64, slot: u64, now_micros: u64) {
        if self
            .probe_slot_micros
            .compare_exchange(
                slot,
                ack_silence_slot_after(now_micros),
                Ordering::SeqCst,
                Ordering::SeqCst,
            )
            .is_err()
        {
            return;
        }
        let limit = ack_silence_probe_limit_bytes(
            self.in_flight.load(Ordering::SeqCst),
            self.mtu.load(Ordering::SeqCst),
        );
        self.probe_limit.store(limit, Ordering::SeqCst);
        if self.ack_seq.load(Ordering::SeqCst) != seq {
            self.probe_limit.store(0, Ordering::SeqCst);
        }
    }

    pub fn slave(&self, pacing_bps: u32) {
        self.pacing_bps.store(pacing_bps.max(1), Ordering::Relaxed);
    }

    #[must_use]
    pub fn pacing_bps(&self) -> Option<u32> {
        let bps = self.pacing_bps.load(Ordering::Relaxed);
        (bps > 0).then_some(bps)
    }

    #[must_use]
    pub fn media_room_bytes(&self, now: Instant) -> Option<u64> {
        self.pacing_bps()?;
        let window = self.media_window.load(Ordering::Relaxed);
        if window == 0 {
            return None;
        }
        let limit = window.max(self.silence_probe_limit(now));
        Some(limit.saturating_sub(self.in_flight.load(Ordering::Relaxed)))
    }

    #[doc = "The smoothed round-trip time of the connection at its latest acknowledgement."]
    #[must_use]
    pub fn smoothed_rtt(&self) -> Option<Duration> {
        let rtt_us = self.smoothed_rtt_us.load(Ordering::Relaxed);
        (rtt_us > 0).then(|| Duration::from_micros(rtt_us))
    }

    #[must_use]
    pub fn signals(&self) -> MediaWindowSignals {
        MediaWindowSignals {
            acked_packets: self.acked_packets.load(Ordering::Relaxed),
            ce_marks: self.ce_marks.load(Ordering::Relaxed),
            lost_bytes: self.lost_bytes.load(Ordering::Relaxed),
            persistent_congestion: self.persistent_congestion.load(Ordering::Relaxed),
        }
    }
}

#[must_use]
pub fn media_window_bytes(pacing_bps: u32, smoothed_rtt: Duration, mtu: u16) -> u64 {
    let rtt_us = u128::from(
        u64::try_from(smoothed_rtt.max(MEDIA_WINDOW_RTT_FLOOR).as_micros()).unwrap_or(u64::MAX),
    );
    let allowance_us = MEDIA_WINDOW_KEYFRAME_ALLOWANCE.as_micros();
    let bps = u128::from(pacing_bps);
    let in_flight = bps * rtt_us * u128::from(MEDIA_WINDOW_HEADROOM_PERMILLE) / 8_000_000_000;
    let allowance = bps * allowance_us / 8_000_000;
    let window = u64::try_from(in_flight + allowance).unwrap_or(u64::MAX);
    window.max(min_window_bytes(mtu))
}

fn min_window_bytes(mtu: u16) -> u64 {
    MEDIA_WINDOW_MIN_DATAGRAMS * u64::from(mtu)
}

#[must_use]
pub fn link_window_floor_bytes(pacing_bps: u64, smoothed_rtt: Duration) -> u64 {
    let rtt_us = u128::from(
        u64::try_from(smoothed_rtt.min(LINK_WINDOW_RTT_MAX).as_micros()).unwrap_or(u64::MAX),
    );
    let bytes = 2 * u128::from(pacing_bps) * rtt_us / 8_000_000;
    u64::try_from(bytes).unwrap_or(u64::MAX)
}

pub struct MediaWindow {
    link: Arc<MediaWindowLink>,
    fallback: Box<dyn Controller>,
    node_link: bool,
    mtu: u16,
    smoothed_rtt: Duration,
    collapsed_at: Option<Instant>,
    acked_media_window: u64,
}

impl MediaWindow {
    #[must_use]
    pub fn link(&self) -> Arc<MediaWindowLink> {
        Arc::clone(&self.link)
    }

    fn slaved_bps(&self) -> Option<u32> {
        self.link.pacing_bps()
    }

    fn fallback_window(&self) -> u64 {
        let window = self.fallback.window();
        if !self.node_link {
            return window;
        }
        let Some(pacing_bps) = self.fallback.metrics().pacing_rate else {
            return window;
        };
        window.max(link_window_floor_bytes(pacing_bps, self.smoothed_rtt))
    }

    fn media_window(&self) -> Option<u64> {
        let pacing_bps = self.slaved_bps()?;
        Some(media_window_bytes(pacing_bps, self.smoothed_rtt, self.mtu))
    }

    fn note_ack(&mut self, now: Instant, sent: Instant, smoothed_rtt: Duration) {
        self.link.restart_silence(now);
        self.smoothed_rtt = smoothed_rtt;
        self.link.smoothed_rtt_us.store(
            u64::try_from(smoothed_rtt.as_micros()).unwrap_or(u64::MAX),
            Ordering::Relaxed,
        );
        self.link.acked_packets.fetch_add(1, Ordering::Relaxed);
        if self.collapsed_at.is_some_and(|collapsed| sent > collapsed) {
            self.collapsed_at = None;
        }
    }
}

impl Controller for MediaWindow {
    fn on_sent(&mut self, now: Instant, bytes: u64, last_packet_number: u64) {
        if self.link.in_flight.fetch_add(bytes, Ordering::SeqCst) == 0 {
            self.link.restart_silence(now);
        }
        if self.slaved_bps().is_none() {
            self.fallback.on_sent(now, bytes, last_packet_number);
        }
    }

    fn on_ack(
        &mut self,
        now: Instant,
        sent: Instant,
        bytes: u64,
        app_limited: bool,
        rtt: &RttEstimator,
    ) {
        self.note_ack(now, sent, rtt.get());
        if self.slaved_bps().is_none() {
            self.fallback.on_ack(now, sent, bytes, app_limited, rtt);
        }
    }

    fn on_end_acks(
        &mut self,
        now: Instant,
        in_flight: u64,
        app_limited: bool,
        largest_packet_num_acked: Option<u64>,
    ) {
        self.link.in_flight.store(in_flight, Ordering::Relaxed);
        self.acked_media_window = self.media_window().unwrap_or(0);
        if self.slaved_bps().is_none() {
            self.fallback
                .on_end_acks(now, in_flight, app_limited, largest_packet_num_acked);
        }
    }

    fn on_congestion_event(
        &mut self,
        now: Instant,
        sent: Instant,
        is_persistent_congestion: bool,
        lost_bytes: u64,
    ) {
        if lost_bytes == 0 && !is_persistent_congestion {
            self.link.ce_marks.fetch_add(1, Ordering::Relaxed);
        }
        self.link
            .lost_bytes
            .fetch_add(lost_bytes, Ordering::Relaxed);
        let _ = self
            .link
            .in_flight
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |in_flight| {
                Some(in_flight.saturating_sub(lost_bytes))
            });
        if is_persistent_congestion {
            self.link
                .persistent_congestion
                .fetch_add(1, Ordering::Relaxed);
            self.collapsed_at = Some(now);
        }
        if self.slaved_bps().is_none() {
            self.fallback
                .on_congestion_event(now, sent, is_persistent_congestion, lost_bytes);
        }
    }

    fn on_mtu_update(&mut self, new_mtu: u16) {
        self.mtu = new_mtu;
        self.link.mtu.store(u64::from(new_mtu), Ordering::Relaxed);
        self.fallback.on_mtu_update(new_mtu);
    }

    fn window(&self) -> u64 {
        let Some(media) = self.media_window() else {
            return self.fallback_window();
        };
        let silence = match self.link.probe_limit.load(Ordering::SeqCst) {
            0 => 0,
            limit => limit.saturating_add(u64::from(self.mtu)),
        };
        if self.collapsed_at.is_some() {
            let collapsed = min_window_bytes(self.mtu);
            self.link.media_window.store(collapsed, Ordering::Relaxed);
            return collapsed.max(silence);
        }
        self.link.media_window.store(media, Ordering::Relaxed);
        media
            .max(self.acked_media_window)
            .saturating_add(MEDIA_WINDOW_REALTIME_RESERVE_BYTES)
            .max(silence)
    }

    fn metrics(&self) -> ControllerMetrics {
        if self.slaved_bps().is_none() {
            return self.fallback.metrics();
        }
        let mut metrics = ControllerMetrics::default();
        metrics.congestion_window = self.window();
        metrics.pacing_rate = self.slaved_bps().map(u64::from);
        metrics
    }

    fn clone_box(&self) -> Box<dyn Controller> {
        Box::new(Self {
            link: Arc::clone(&self.link),
            fallback: self.fallback.clone_box(),
            node_link: self.node_link,
            mtu: self.mtu,
            smoothed_rtt: self.smoothed_rtt,
            collapsed_at: self.collapsed_at,
            acked_media_window: self.acked_media_window,
        })
    }

    fn initial_window(&self) -> u64 {
        self.fallback.initial_window()
    }

    fn into_any(self: Box<Self>) -> Box<dyn Any> {
        self
    }
}

#[derive(Debug, Default)]
pub struct MediaWindowFactory {
    fallback: Arc<BbrConfig>,
    node_link: bool,
}

impl MediaWindowFactory {
    #[must_use]
    pub fn node_link() -> Self {
        Self {
            fallback: Arc::default(),
            node_link: true,
        }
    }
}

impl ControllerFactory for MediaWindowFactory {
    fn build(self: Arc<Self>, now: Instant, current_mtu: u16) -> Box<dyn Controller> {
        Box::new(MediaWindow {
            link: Arc::new(MediaWindowLink::new(now, current_mtu)),
            fallback: Arc::clone(&self.fallback).build(now, current_mtu),
            node_link: self.node_link,
            mtu: current_mtu,
            smoothed_rtt: crate::quic::protocol::MEDIA_INITIAL_RTT,
            collapsed_at: None,
            acked_media_window: 0,
        })
    }
}

#[must_use]
pub fn lane_queue_bytes(datagram_len_max: usize, pacing_bps: Option<u32>) -> usize {
    let lanes = MEDIA_QUINN_LANE_DATAGRAMS * datagram_len_max;
    let paced = pacing_bps.map_or(0, |bps| {
        let bytes = u128::from(bps) * MEDIA_QUINN_QUEUE_TIME.as_micros() / 8_000_000;
        usize::try_from(bytes).unwrap_or(usize::MAX)
    });
    lanes.max(paced)
}

#[must_use]
pub fn lane_datagram_room(
    buffer_space: usize,
    datagram_len_max: usize,
    pacing_bps: Option<u32>,
    media_room_bytes: Option<u64>,
) -> usize {
    if datagram_len_max == 0 {
        return 0;
    }
    let queued = SERVER_DATAGRAM_SEND_BUFFER_BYTES.saturating_sub(buffer_space);
    let queue = lane_queue_bytes(datagram_len_max, pacing_bps).saturating_sub(queued);
    let window = media_room_bytes.map_or(usize::MAX, |room| {
        usize::try_from(room).unwrap_or(usize::MAX)
    });
    queue.min(window) / datagram_len_max
}

#[must_use]
pub fn connection_lane_datagram_room(
    connection: &quinn::Connection,
    window: Option<&MediaWindowLink>,
    now: Instant,
) -> usize {
    connection.max_datagram_size().map_or(0, |max| {
        lane_datagram_room(
            connection.datagram_send_buffer_space(),
            max,
            window.and_then(MediaWindowLink::pacing_bps),
            window.and_then(|window| window.media_room_bytes(now)),
        )
    })
}

#[must_use]
pub fn connection_media_window(connection: &quinn::Connection) -> Option<Arc<MediaWindowLink>> {
    media_window_link(connection.congestion_state())
}

#[must_use]
pub fn media_window_link(controller: Box<dyn Controller>) -> Option<Arc<MediaWindowLink>> {
    controller
        .into_any()
        .downcast::<MediaWindow>()
        .ok()
        .map(|window| window.link())
}
