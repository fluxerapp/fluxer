// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::Ordering;
use std::sync::mpsc::{Receiver, SyncSender, TrySendError, sync_channel};
use std::thread::{self, JoinHandle};

use pipewire::spa::buffer::Data;

use super::super::formats::{BufferTransport, CaptureFormat};
use super::super::frame::LinuxFrameMetadata;
use super::super::hdr::HdrToneMapper;
use super::super::pool::FramePool;
use super::super::sink::{LinuxFramePayload, LinuxFrameSink, LinuxScreenFrame};
use super::super::staging::{CopyOutcome, CpuFrameSpec, StagingCopier, StagingSlot};
use super::{Counters, Shared};
use crate::rt::{PriorityProfile, RealtimePriorityGuard};

pub(super) struct StagingProducer {
    free: Receiver<StagingSlot>,
    filled: SyncSender<StagingSlot>,
    give_back: SyncSender<StagingSlot>,
    copier: StagingCopier,
}

struct StagingConsumer {
    filled: Receiver<StagingSlot>,
    free: SyncSender<StagingSlot>,
}

fn staging_channels(capacity: usize) -> (StagingProducer, StagingConsumer) {
    let (free_tx, free_rx) = sync_channel(1);
    let (filled_tx, filled_rx) = sync_channel(1);
    let sent = free_tx.try_send(StagingSlot::new(capacity));
    assert!(sent.is_ok());
    (
        StagingProducer {
            free: free_rx,
            filled: filled_tx,
            give_back: free_tx.clone(),
            copier: StagingCopier::default(),
        },
        StagingConsumer {
            filled: filled_rx,
            free: free_tx,
        },
    )
}

pub(super) enum StageOutcome {
    Queued,
    Dropped,
    Oversized,
    Invalid,
    ConverterGone,
}

impl StagingProducer {
    pub(super) fn stage(&mut self, data: &mut Data, spec: CpuFrameSpec) -> StageOutcome {
        if data.as_raw().chunk.is_null() {
            return StageOutcome::Invalid;
        }
        let chunk = data.chunk();
        if chunk
            .flags()
            .contains(pipewire::spa::buffer::ChunkFlags::CORRUPTED)
        {
            return StageOutcome::Invalid;
        }
        let offset = chunk.offset() as usize;
        let size = chunk.size() as usize;
        let Ok(stride) = usize::try_from(chunk.stride()) else {
            return StageOutcome::Invalid;
        };
        let Some(raw) = data.data() else {
            return StageOutcome::Invalid;
        };
        let Some(raw) = offset
            .checked_add(size)
            .and_then(|end| raw.get(offset..end))
        else {
            return StageOutcome::Invalid;
        };
        let Ok(mut staging) = self.free.try_recv() else {
            return StageOutcome::Dropped;
        };
        let copied = self.copier.copy(raw, stride, spec, &mut staging);
        if copied != CopyOutcome::Copied {
            let returned = self.give_back.try_send(staging);
            assert!(returned.is_ok(), "the staging slot is conserved");
            return match copied {
                CopyOutcome::Oversized => StageOutcome::Oversized,
                CopyOutcome::Copied | CopyOutcome::Invalid => StageOutcome::Invalid,
            };
        }
        match self.filled.try_send(staging) {
            Ok(()) => StageOutcome::Queued,
            Err(TrySendError::Full(staging)) => {
                let returned = self.give_back.try_send(staging);
                assert!(returned.is_ok(), "the staging slot is conserved");
                StageOutcome::Dropped
            }
            Err(TrySendError::Disconnected(_)) => StageOutcome::ConverterGone,
        }
    }
}

struct Converter {
    pool: Arc<FramePool>,
    sink: Arc<dyn LinuxFrameSink>,
    shared: Arc<Shared>,
    mapper: Option<HdrToneMapper>,
    scratch: Vec<u8>,
}

impl Converter {
    fn convert(&mut self, staging: &mut StagingSlot) -> bool {
        let delivered = staging.size();
        let Some(output_bytes) = delivered.nv12_bytes() else {
            return false;
        };
        if output_bytes > self.pool.bytes_per_buffer() {
            Counters::bump(&self.shared.counters.dropped_oversized);
            return true;
        }
        let Some(mut pooled) = self.pool.try_acquire() else {
            Counters::bump(&self.shared.counters.dropped_pool_exhausted);
            return true;
        };
        let output = &mut pooled.buffer_mut()[..output_bytes];
        let converted = match staging.tone_map() {
            None => staging.to_nv12(output),
            Some(source) => {
                let mapper = match self.mapper.take() {
                    Some(mapper) if mapper.source() == source => mapper,
                    _ => HdrToneMapper::new(source),
                };
                let converted = staging.to_nv12_tone_mapped(&mapper, &mut self.scratch, output);
                self.mapper = Some(mapper);
                converted
            }
        };
        if !converted {
            return false;
        }
        pooled.set_len(output_bytes);
        let outcome = self.sink.offer(LinuxScreenFrame {
            metadata: LinuxFrameMetadata {
                transport: BufferTransport::MappedMemory,
                format: CaptureFormat::Nv12,
                size: delivered,
                timestamp_us: staging.timestamp_us(),
                color: staging.color(),
            },
            payload: LinuxFramePayload::Nv12(pooled),
        });
        self.shared.counters.record(outcome);
        true
    }
}

pub(super) struct ConvertWorker {
    pub(super) producer: StagingProducer,
    pub(super) thread: JoinHandle<()>,
}

pub(super) fn spawn_convert_worker(
    pool: Arc<FramePool>,
    staging_bytes: usize,
    sink: Arc<dyn LinuxFrameSink>,
    shared: Arc<Shared>,
) -> std::io::Result<ConvertWorker> {
    let (producer, consumer) = staging_channels(staging_bytes);
    let thread = thread::Builder::new()
        .name("fluxer-voice-pw-convert".to_owned())
        .spawn(move || {
            let _priority = RealtimePriorityGuard::acquire(PriorityProfile::Video);
            let mut converter = Converter {
                pool,
                sink,
                shared,
                mapper: None,
                scratch: Vec::new(),
            };
            while let Ok(mut staging) = consumer.filled.recv() {
                if !converter.shared.running.load(Ordering::Acquire) {
                    break;
                }
                if !converter.convert(&mut staging) {
                    Counters::bump(&converter.shared.counters.rejected_invalid);
                }
                if consumer.free.try_send(staging).is_err() {
                    break;
                }
            }
        })?;
    Ok(ConvertWorker { producer, thread })
}
