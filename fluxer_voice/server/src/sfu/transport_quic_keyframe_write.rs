// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::{Arc, Weak};
use std::time::Instant;

use tokio::sync::{OwnedSemaphorePermit, TryAcquireError, oneshot};

use crate::sfu::media_transport::{MediaConnection, MediaSendStream, MediaTransportError};
use crate::sfu::media_write_epoch::{PublisherSinkEpoch, SinkMediaEpoch};
use crate::sfu::metrics::{KeyframeOverloadReason, QuicMediaDropReason, QuicMetrics};
use crate::sfu::session::{SessionKey, TrackSource};

use super::transport_quic_egress::{
    EgressRing, lock_egress_pacer, lock_egress_ring, lock_keyframe_writes,
};
use super::transport_quic_egress_fencing::release_sink_generation;
use super::transport_quic_egress_generation::SinkGeneration;
use super::transport_quic_keyframe_admission::KeyframeAdmissionSettlement;
use super::transport_quic_keyframe_assembly::KeyframeAccumulator;
use super::transport_quic_keyframe_assembly::KeyframePackets;
use super::transport_quic_keyframe_capacity::KeyframeEncodedBuffer;
use super::transport_quic_keyframe_tasks::KeyframeWriteTask;
use super::transport_quic_pacing::{EgressPacer, PacingRates};
use super::transport_quic_pacing_budget::paced_chunk_len;
use super::transport_quic_session::QuicSession;
use super::{
    KEYFRAME_STREAM_PRIORITY, KEYFRAME_STREAM_WRITE_CHUNK_MAX, KEYFRAME_STREAM_WRITE_CHUNK_MIN,
    KEYFRAME_STREAM_WRITE_CHUNKS_MAX, KEYFRAME_STREAM_WRITE_TIMEOUT,
};

pub(super) struct SinkGenerationReleaseGuard {
    ring: Arc<std::sync::Mutex<EgressRing>>,
    publisher: SessionKey,
    source: TrackSource,
    sink_generation: SinkGeneration,
}

impl Drop for SinkGenerationReleaseGuard {
    fn drop(&mut self) {
        release_sink_generation(
            &self.ring,
            &self.publisher,
            self.source,
            self.sink_generation,
        );
    }
}

struct KeyframeStreamWrite<'a> {
    source: TrackSource,
    connection: &'a MediaConnection,
    data: &'a [u8],
    pacing_bps: u32,
    keyframe_bps: u32,
    pacer: &'a std::sync::Mutex<EgressPacer>,
    ring: &'a std::sync::Mutex<EgressRing>,
    sink_generation: SinkGeneration,
    publisher_epoch: &'a PublisherSinkEpoch,
    sink_media_epoch: &'a SinkMediaEpoch,
    receive_epoch: &'a SinkMediaEpoch,
    settlement: &'a KeyframeWriteSettlement,
}

struct KeyframeSettlementFence<'a> {
    ring: &'a std::sync::Mutex<EgressRing>,
    sink_generation: SinkGeneration,
    publisher_epoch: &'a PublisherSinkEpoch,
    sink_media_epoch: &'a SinkMediaEpoch,
    receive_epoch: &'a SinkMediaEpoch,
}

struct QueuedKeyframe<'a> {
    drain_floor_bps: u32,
    pacer: &'a std::sync::Mutex<EgressPacer>,
    unbooked_bytes: u64,
}

impl<'a> QueuedKeyframe<'a> {
    fn enqueue(
        pacer: &'a std::sync::Mutex<EgressPacer>,
        bytes: u64,
        rates: PacingRates,
        camera_path: Option<quinn::PathStats>,
    ) -> Self {
        assert!(bytes > 0);
        let mut queue = lock_egress_pacer(pacer);
        let now = crate::clock::now();
        let drain_floor_bps = camera_path.map_or(0, |path| {
            let clear = queue.camera_path_clear(path, now);
            queue.camera_drain_bps(bytes, rates, now, clear)
        });
        queue.enqueue_keyframe(bytes, rates, now);
        Self {
            drain_floor_bps,
            pacer,
            unbooked_bytes: bytes,
        }
    }

    fn reserve_before(
        &mut self,
        chunk: &[u8],
        rates: PacingRates,
        expires: Instant,
    ) -> Option<Instant> {
        let chunk_bytes = u64::try_from(chunk.len()).expect("keyframe chunk length fits u64");
        assert!(chunk_bytes > 0);
        assert!(chunk_bytes <= self.unbooked_bytes);
        let due = lock_egress_pacer(self.pacer).reserve_keyframe_before(
            chunk.len(),
            rates,
            crate::clock::now(),
            expires,
            self.drain_floor_bps,
        )?;
        self.unbooked_bytes -= chunk_bytes;
        Some(due)
    }
}

impl Drop for QueuedKeyframe<'_> {
    fn drop(&mut self) {
        if self.unbooked_bytes > 0 {
            lock_egress_pacer(self.pacer).dequeue_keyframe(self.unbooked_bytes);
        }
    }
}

struct KeyframeChunkWrite<'a, 'q> {
    uni: &'a mut MediaSendStream,
    chunk: &'a [u8],
    rates: PacingRates,
    write_deadline: Instant,
    queued: &'a mut QueuedKeyframe<'q>,
    ring: &'a std::sync::Mutex<EgressRing>,
    sink_generation: SinkGeneration,
    publisher_epoch: &'a PublisherSinkEpoch,
    sink_media_epoch: &'a SinkMediaEpoch,
    receive_epoch: &'a SinkMediaEpoch,
}

struct PreparedKeyframeWrite {
    session_permit: OwnedSemaphorePermit,
    process_permit: OwnedSemaphorePermit,
    data: KeyframeEncodedBuffer,
    pacing_bps: u32,
    keyframe_bps: u32,
    sink_generation: SinkGeneration,
    publisher_epoch: PublisherSinkEpoch,
    sink_media_epoch: SinkMediaEpoch,
    receive_epoch: SinkMediaEpoch,
    publisher: SessionKey,
    source: TrackSource,
    settlement: Arc<KeyframeWriteSettlement>,
}

struct KeyframeWriteExecution {
    prepared: PreparedKeyframeWrite,
    connection: MediaConnection,
    pacer: Arc<std::sync::Mutex<EgressPacer>>,
    ring: Arc<std::sync::Mutex<EgressRing>>,
    generation_release: SinkGenerationReleaseGuard,
    registered: oneshot::Receiver<()>,
}

enum KeyframeWriteStatus {
    Pending,
    Sent,
    Dropped,
}

struct KeyframeWriteState {
    status: KeyframeWriteStatus,
    keyframe_admission: Option<KeyframeAdmissionSettlement>,
}

pub(super) struct KeyframeWriteSettlement {
    state: std::sync::Mutex<KeyframeWriteState>,
    metrics: Arc<QuicMetrics>,
    packets: usize,
    bytes: usize,
}

impl KeyframeWriteSettlement {
    fn new(
        metrics: Arc<QuicMetrics>,
        packets: usize,
        bytes: usize,
        keyframe_admission: Option<KeyframeAdmissionSettlement>,
    ) -> Self {
        assert!(packets > 0);
        assert!(bytes > 0);
        Self {
            state: std::sync::Mutex::new(KeyframeWriteState {
                status: KeyframeWriteStatus::Pending,
                keyframe_admission,
            }),
            metrics,
            packets,
            bytes,
        }
    }

    fn record_sent(&self) -> Result<(), KeyframeWriteError> {
        let keyframe_admission = {
            let mut state = self
                .state
                .lock()
                .expect("keyframe write settlement lock poisoned");
            if !matches!(state.status, KeyframeWriteStatus::Pending) {
                return Err(KeyframeWriteError::Settled);
            }
            if let Some(admission) = state.keyframe_admission.as_mut() {
                admission.record_sent();
            }
            match std::mem::replace(&mut state.status, KeyframeWriteStatus::Sent) {
                KeyframeWriteStatus::Pending => {}
                KeyframeWriteStatus::Sent | KeyframeWriteStatus::Dropped => {
                    unreachable!("pending keyframe write settlement checked while locked")
                }
            }
            state.keyframe_admission.take()
        };
        drop(keyframe_admission);
        self.metrics
            .record_media_egress_batch(self.packets, self.bytes);
        Ok(())
    }

    pub(super) fn record_drop(&self, reason: QuicMediaDropReason) {
        let (dropped, keyframe_admission) = {
            let mut state = self
                .state
                .lock()
                .expect("keyframe write settlement lock poisoned");
            match std::mem::replace(&mut state.status, KeyframeWriteStatus::Dropped) {
                KeyframeWriteStatus::Pending => (true, state.keyframe_admission.take()),
                KeyframeWriteStatus::Sent => {
                    state.status = KeyframeWriteStatus::Sent;
                    assert!(state.keyframe_admission.is_none());
                    (false, None)
                }
                KeyframeWriteStatus::Dropped => {
                    assert!(state.keyframe_admission.is_none());
                    (false, None)
                }
            }
        };
        drop(keyframe_admission);
        if dropped {
            self.metrics
                .record_media_drop_batch(reason, self.packets, self.bytes);
        }
    }
}

impl Drop for KeyframeWriteSettlement {
    fn drop(&mut self) {
        let (dropped, keyframe_admission) = {
            let state = self
                .state
                .get_mut()
                .expect("keyframe write settlement lock poisoned");
            let status = std::mem::replace(&mut state.status, KeyframeWriteStatus::Dropped);
            let keyframe_admission = state.keyframe_admission.take();
            let dropped = matches!(status, KeyframeWriteStatus::Pending);
            if !dropped {
                assert!(keyframe_admission.is_none());
            }
            (dropped, keyframe_admission)
        };
        drop(keyframe_admission);
        if dropped {
            self.metrics.record_media_drop_batch(
                QuicMediaDropReason::KeyframeWriteAbandoned,
                self.packets,
                self.bytes,
            );
        }
    }
}

#[derive(Debug)]
enum KeyframeWriteError {
    SinkGenerationRetired,
    PublisherEpochRetired,
    SinkMediaEpochRetired,
    ReceiveEpochRetired,
    Settled,
    PacingDeadline,
    Open(MediaTransportError),
    Priority(MediaTransportError),
    Write(MediaTransportError),
    Finish(MediaTransportError),
    Stopped(MediaTransportError),
}

impl KeyframeWriteError {
    fn drop_reason(&self) -> QuicMediaDropReason {
        match self {
            Self::SinkGenerationRetired
            | Self::PublisherEpochRetired
            | Self::SinkMediaEpochRetired
            | Self::ReceiveEpochRetired
            | Self::Settled => QuicMediaDropReason::WriteRevoked,
            Self::PacingDeadline => QuicMediaDropReason::PacingExpired,
            Self::Open(_)
            | Self::Priority(_)
            | Self::Write(_)
            | Self::Finish(_)
            | Self::Stopped(_) => QuicMediaDropReason::KeyframeWriteFailed,
        }
    }

    fn transport_error(&self) -> Option<MediaTransportError> {
        match self {
            Self::Open(error)
            | Self::Priority(error)
            | Self::Write(error)
            | Self::Finish(error)
            | Self::Stopped(error) => Some(*error),
            Self::SinkGenerationRetired
            | Self::PublisherEpochRetired
            | Self::SinkMediaEpochRetired
            | Self::ReceiveEpochRetired
            | Self::Settled
            | Self::PacingDeadline => None,
        }
    }
}

async fn run_keyframe_write_task(execution: KeyframeWriteExecution) {
    let KeyframeWriteExecution {
        prepared,
        connection,
        pacer,
        ring,
        generation_release,
        registered,
    } = execution;
    if registered.await.is_err() {
        return;
    }
    let PreparedKeyframeWrite {
        session_permit,
        process_permit,
        data,
        pacing_bps,
        keyframe_bps,
        sink_generation,
        publisher_epoch,
        sink_media_epoch,
        receive_epoch,
        publisher: _,
        source,
        settlement,
    } = prepared;
    let write_permits = (session_permit, process_permit);
    let generation_release = generation_release;
    let write = open_and_write_uni(KeyframeStreamWrite {
        source,
        connection: &connection,
        data: data.as_slice(),
        pacing_bps,
        keyframe_bps,
        pacer: &pacer,
        ring: &ring,
        sink_generation,
        publisher_epoch: &publisher_epoch,
        sink_media_epoch: &sink_media_epoch,
        receive_epoch: &receive_epoch,
        settlement: &settlement,
    });
    let result = tokio::time::timeout(KEYFRAME_STREAM_WRITE_TIMEOUT, write).await;
    if let Ok(Ok(())) = result {
        drop(generation_release);
        drop(write_permits);
        return;
    }
    let reason = match result {
        Ok(Err(error)) => {
            tracing::trace!(
                ?error,
                transport_error = ?error.transport_error(),
                "QUIC keyframe stream write failed"
            );
            error.drop_reason()
        }
        Err(_) => {
            tracing::trace!("QUIC keyframe stream write timed out");
            QuicMediaDropReason::KeyframeWriteTimedOut
        }
        Ok(Ok(())) => unreachable!("successful keyframe write returned above"),
    };
    settlement.record_drop(reason);
}

fn validate_keyframe_write_epochs(
    publisher_epoch: &PublisherSinkEpoch,
    sink_media_epoch: &SinkMediaEpoch,
    receive_epoch: &SinkMediaEpoch,
) -> Result<(), KeyframeWriteError> {
    if !publisher_epoch.is_current() {
        return Err(KeyframeWriteError::PublisherEpochRetired);
    }
    if !sink_media_epoch.is_current() {
        return Err(KeyframeWriteError::SinkMediaEpochRetired);
    }
    if !receive_epoch.is_current() {
        return Err(KeyframeWriteError::ReceiveEpochRetired);
    }
    Ok(())
}

fn validate_sink_generation(
    ring: &std::sync::Mutex<EgressRing>,
    sink_generation: SinkGeneration,
) -> Result<(), KeyframeWriteError> {
    if !lock_egress_ring(ring)
        .sink_generations
        .is_current(sink_generation)
    {
        return Err(KeyframeWriteError::SinkGenerationRetired);
    }
    Ok(())
}

fn finish_keyframe_stream(
    uni: &mut MediaSendStream,
    fence: &KeyframeSettlementFence<'_>,
) -> Result<(), KeyframeWriteError> {
    validate_keyframe_write_epochs(
        fence.publisher_epoch,
        fence.sink_media_epoch,
        fence.receive_epoch,
    )?;
    validate_sink_generation(fence.ring, fence.sink_generation)?;
    let publisher_write = fence
        .publisher_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::PublisherEpochRetired)?;
    let sink_write = fence
        .sink_media_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::SinkMediaEpochRetired)?;
    let receive_write = fence
        .receive_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::ReceiveEpochRetired)?;
    let result = uni.finish().map_err(KeyframeWriteError::Finish);
    drop(receive_write);
    drop(sink_write);
    drop(publisher_write);
    result
}

fn settle_acknowledged_keyframe(
    fence: &KeyframeSettlementFence<'_>,
    settlement: &KeyframeWriteSettlement,
) -> Result<(), KeyframeWriteError> {
    let ring = lock_egress_ring(fence.ring);
    if !ring.sink_generations.is_current(fence.sink_generation) {
        return Err(KeyframeWriteError::SinkGenerationRetired);
    }
    let publisher_write = fence
        .publisher_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::PublisherEpochRetired)?;
    let sink_write = fence
        .sink_media_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::SinkMediaEpochRetired)?;
    let receive_write = fence
        .receive_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::ReceiveEpochRetired)?;
    let result = settlement.record_sent();
    drop(receive_write);
    drop(sink_write);
    drop(publisher_write);
    drop(ring);
    result
}

async fn open_keyframe_uni(
    connection: &MediaConnection,
    publisher_epoch: &PublisherSinkEpoch,
    sink_media_epoch: &SinkMediaEpoch,
    receive_epoch: &SinkMediaEpoch,
) -> Result<MediaSendStream, KeyframeWriteError> {
    let publisher_write = publisher_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::PublisherEpochRetired)?;
    let sink_write = sink_media_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::SinkMediaEpochRetired)?;
    let receive_write = receive_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::ReceiveEpochRetired)?;
    let result = connection
        .open_uni()
        .await
        .map_err(KeyframeWriteError::Open);
    drop(receive_write);
    drop(sink_write);
    drop(publisher_write);
    result
}

async fn write_keyframe_chunk(
    command: KeyframeChunkWrite<'_, '_>,
) -> Result<(), KeyframeWriteError> {
    let KeyframeChunkWrite {
        uni,
        chunk,
        rates,
        write_deadline,
        queued,
        ring,
        sink_generation,
        publisher_epoch,
        sink_media_epoch,
        receive_epoch,
    } = command;
    let Some(due) = queued.reserve_before(chunk, rates, write_deadline) else {
        return Err(KeyframeWriteError::PacingDeadline);
    };
    tokio::time::sleep_until(due.into()).await;
    validate_keyframe_write_epochs(publisher_epoch, sink_media_epoch, receive_epoch)?;
    validate_sink_generation(ring, sink_generation)?;
    let publisher_write = publisher_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::PublisherEpochRetired)?;
    let sink_write = sink_media_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::SinkMediaEpochRetired)?;
    let receive_write = receive_epoch
        .try_enter_write()
        .ok_or(KeyframeWriteError::ReceiveEpochRetired)?;
    let result = uni
        .write_all(chunk)
        .await
        .map_err(KeyframeWriteError::Write);
    drop(receive_write);
    drop(sink_write);
    drop(publisher_write);
    result
}

async fn open_and_write_uni(command: KeyframeStreamWrite<'_>) -> Result<(), KeyframeWriteError> {
    let KeyframeStreamWrite {
        source,
        connection,
        data,
        pacing_bps,
        keyframe_bps,
        pacer,
        ring,
        sink_generation,
        publisher_epoch,
        sink_media_epoch,
        receive_epoch,
        settlement,
    } = command;
    assert!(!data.is_empty());
    assert!(pacing_bps > 0);
    assert!(keyframe_bps > 0);
    assert!(keyframe_bps <= pacing_bps);
    let write_deadline = crate::clock::now()
        .checked_add(KEYFRAME_STREAM_WRITE_TIMEOUT)
        .expect("bounded keyframe stream write timeout fits Instant");
    let fence = KeyframeSettlementFence {
        ring,
        sink_generation,
        publisher_epoch,
        sink_media_epoch,
        receive_epoch,
    };
    validate_sink_generation(fence.ring, fence.sink_generation)?;
    let mut uni =
        open_keyframe_uni(connection, publisher_epoch, sink_media_epoch, receive_epoch).await?;
    uni.set_priority(KEYFRAME_STREAM_PRIORITY)
        .map_err(KeyframeWriteError::Priority)?;
    let chunk_len = paced_chunk_len(
        keyframe_bps,
        KEYFRAME_STREAM_WRITE_CHUNK_MIN,
        KEYFRAME_STREAM_WRITE_CHUNK_MAX,
    );
    let rates = PacingRates {
        pacing_bps,
        keyframe_bps,
    };
    let total_bytes = u64::try_from(data.len()).expect("keyframe stream length fits u64");
    let camera_path = (source == TrackSource::Camera).then(|| connection.stats().path);
    let mut queued = QueuedKeyframe::enqueue(pacer, total_bytes, rates, camera_path);
    let mut chunk_count = 0usize;
    let mut written_bytes = 0u64;
    let mut remaining = data;
    while !remaining.is_empty() {
        let take = if remaining.len() > chunk_len && remaining.len() < 2 * chunk_len {
            remaining.len().div_ceil(2)
        } else {
            chunk_len.min(remaining.len())
        };
        let chunk;
        (chunk, remaining) = remaining.split_at(take);
        chunk_count = chunk_count
            .checked_add(1)
            .expect("bounded keyframe stream chunk count fits usize");
        assert!(chunk_count <= KEYFRAME_STREAM_WRITE_CHUNKS_MAX);
        written_bytes = written_bytes
            .checked_add(u64::try_from(chunk.len()).expect("keyframe chunk length fits u64"))
            .expect("bounded keyframe stream length fits u64");
        write_keyframe_chunk(KeyframeChunkWrite {
            uni: &mut uni,
            chunk,
            rates,
            write_deadline,
            queued: &mut queued,
            ring,
            sink_generation,
            publisher_epoch,
            sink_media_epoch,
            receive_epoch,
        })
        .await?;
    }
    assert!(chunk_count > 0);
    assert_eq!(written_bytes, total_bytes);
    assert_eq!(queued.unbooked_bytes, 0);
    finish_keyframe_stream(&mut uni, &fence)?;
    uni.stopped().await.map_err(KeyframeWriteError::Stopped)?;
    settle_acknowledged_keyframe(&fence, settlement)
}

impl QuicSession {
    pub(super) fn flush_keyframe(&self, ssrc: u32, accumulator: KeyframeAccumulator) {
        let packets = accumulator.packet_range(ssrc);
        let Some(prepared) = self.prepare_keyframe_write(ssrc, accumulator) else {
            return;
        };
        if prepared.source == TrackSource::Camera && prepared.receive_epoch.is_current() {
            let (retired, bytes) = lock_egress_ring(&self.media_ring).retire_camera_deltas(
                &packets,
                &prepared.publisher,
                prepared.sink_generation,
                &prepared.publisher_epoch,
                &prepared.sink_media_epoch,
            );
            if retired > 0 {
                self.metrics.record_media_drop_batch(
                    QuicMediaDropReason::EgressEvicted,
                    retired,
                    bytes,
                );
            }
        }
        self.spawn_keyframe_write(prepared, packets);
    }

    fn prepare_keyframe_write(
        &self,
        ssrc: u32,
        accumulator: KeyframeAccumulator,
    ) -> Option<PreparedKeyframeWrite> {
        assert!(ssrc != 0);
        assert!(accumulator.packets > 0);
        let session_permit = match Arc::clone(&self.keyframe_write_permits).try_acquire_owned() {
            Ok(permit) => permit,
            Err(TryAcquireError::NoPermits) => {
                self.metrics
                    .record_keyframe_overload(KeyframeOverloadReason::WriteSessionSlots);
                self.drop_unwritten_keyframe(&accumulator);
                return None;
            }
            Err(TryAcquireError::Closed) => {
                unreachable!("session keyframe write admission is never closed")
            }
        };
        let Some(process_permit) = self.reliable_keyframe_capacity.try_acquire_write() else {
            self.metrics
                .record_keyframe_overload(KeyframeOverloadReason::WriteProcessSlots);
            self.drop_unwritten_keyframe(&accumulator);
            return None;
        };
        let KeyframeAccumulator {
            publisher,
            publisher_epoch,
            sink_media_epoch,
            receive_epoch,
            source,
            group_id: _,
            packets,
            bytes,
            pacing_bps,
            keyframe_bps,
            sink_generation,
            stream,
            keyframe_admission,
            ..
        } = accumulator;
        let data = stream.into_encoded();
        let settlement = Arc::new(KeyframeWriteSettlement::new(
            Arc::clone(&self.metrics),
            packets,
            bytes,
            keyframe_admission,
        ));
        Some(PreparedKeyframeWrite {
            session_permit,
            process_permit,
            data,
            pacing_bps,
            keyframe_bps,
            sink_generation,
            publisher_epoch,
            sink_media_epoch,
            receive_epoch,
            publisher,
            source,
            settlement,
        })
    }

    fn drop_unwritten_keyframe(&self, accumulator: &KeyframeAccumulator) {
        assert!(accumulator.packets > 0);
        assert!(accumulator.bytes > 0);
        self.metrics.record_media_drop_batch(
            QuicMediaDropReason::KeyframeOverload,
            accumulator.packets,
            accumulator.bytes,
        );
        release_sink_generation(
            &self.media_ring,
            &accumulator.publisher,
            accumulator.source,
            accumulator.sink_generation,
        );
    }

    fn spawn_keyframe_write(&self, prepared: PreparedKeyframeWrite, packets: KeyframePackets) {
        let publisher = prepared.publisher.clone();
        let source = prepared.source;
        let sink_generation = prepared.sink_generation;
        let settlement: Weak<KeyframeWriteSettlement> = Arc::downgrade(&prepared.settlement);
        let connection = self.connection.clone();
        let pacer = Arc::clone(&self.egress_pacer);
        let ring = Arc::clone(&self.media_ring);
        let generation_release = SinkGenerationReleaseGuard {
            ring: Arc::clone(&ring),
            publisher: publisher.clone(),
            source,
            sink_generation,
        };
        let (registered_tx, registered_rx) = oneshot::channel();
        let task = tokio::spawn(run_keyframe_write_task(KeyframeWriteExecution {
            prepared,
            connection,
            pacer,
            ring,
            generation_release,
            registered: registered_rx,
        }));
        lock_keyframe_writes(&self.keyframe_writes).insert(KeyframeWriteTask {
            packets,
            publisher,
            source,
            settlement,
            task,
        });
        assert!(registered_tx.send(()).is_ok());
    }
}
