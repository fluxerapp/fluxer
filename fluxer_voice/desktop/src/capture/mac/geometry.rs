// SPDX-License-Identifier: AGPL-3.0-or-later

use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU64, Ordering};

use block2::RcBlock;
use dispatch2::{DispatchQoS, DispatchQueue, DispatchQueueAttr, DispatchRetained};
use objc2::Message;
use objc2::rc::{Retained, autoreleasepool};
use objc2_foundation::NSError;
use objc2_screen_capture_kit::{SCStream, SCStreamConfiguration};

use super::completion::ns_error_message;
use super::config::FPS_MAX;
use super::frame::{nv12_pixel_format, valid_frame_dimensions};
use super::termination::{
    CaptureTerminationEvent, CaptureTerminationRequest, CaptureTerminationSignal,
    bounded_lifecycle_message,
};

const SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX: u8 = 3;
const SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX: u32 = FPS_MAX * 2;
const SCK_GEOMETRY_UPDATE_OBSERVATION_BITS: u32 = 8;
const SCK_GEOMETRY_UPDATE_OBSERVATION_MASK: u64 =
    (1_u64 << SCK_GEOMETRY_UPDATE_OBSERVATION_BITS) - 1;
const SCK_GEOMETRY_UPDATE_TOKEN_MAX: u64 = u64::MAX >> SCK_GEOMETRY_UPDATE_OBSERVATION_BITS;
const SCK_GEOMETRY_PUBLICATION_ACTIVE: u8 = 0;
const SCK_GEOMETRY_PUBLICATION_REQUESTED: u8 = 1;
const SCK_GEOMETRY_PUBLICATION_SHUTDOWN: u8 = 2;
const _: () = assert!(SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX > 0);
const _: () = assert!(SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX > 0);
const _: () = assert!(
    SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX as u64 <= SCK_GEOMETRY_UPDATE_OBSERVATION_MASK
);
const _: () = assert!(SCK_GEOMETRY_UPDATE_TOKEN_MAX > 0);

pub(super) struct SckExpectedFrameDescriptor {
    pub configuration: SckFrozenGeometryConfiguration,
    pub width: u32,
    pub height: u32,
    pub pixel_format: u32,
}

#[derive(Clone)]
pub(super) struct SckFrozenGeometryConfiguration(Retained<SCStreamConfiguration>);

unsafe impl Send for SckFrozenGeometryConfiguration {}
unsafe impl Sync for SckFrozenGeometryConfiguration {}

impl SckFrozenGeometryConfiguration {
    pub(super) fn new(
        configuration: Retained<SCStreamConfiguration>,
        width: u32,
        height: u32,
    ) -> Self {
        assert_eq!(unsafe { configuration.width() }, width as usize);
        assert_eq!(unsafe { configuration.height() }, height as usize);
        Self(configuration)
    }

    pub(super) fn stream_configuration(&self) -> &SCStreamConfiguration {
        &self.0
    }
}

#[derive(Clone, Copy)]
pub(super) struct SckFrameDescriptorObservation {
    pub width: usize,
    pub height: usize,
    pub pixel_format: u32,
    pub plane_layout_valid: bool,
    pub color_attachments_valid: bool,
}

struct SckGeometryRecoveryState {
    update_token: u64,
    update_in_flight: Option<u64>,
    update_attempts: u8,
    mismatch_observations: u32,
    last_observation: SckFrameDescriptorObservation,
}

struct SckGeometryControlTask {
    recovery: Arc<SckGeometryRecovery>,
    stream: SckGeometryControlStream,
}

struct SckGeometryControlStream(Retained<SCStream>);

unsafe impl Send for SckGeometryControlStream {}

enum SckGeometryRecoveryAction {
    None,
    StalePublication,
    Update(u64),
    AttemptsExhausted,
    CompletionStalled,
}

pub(super) struct SckGeometryRecovery {
    expected: SckExpectedFrameDescriptor,
    invalidated: AtomicBool,
    publication: AtomicU8,
    episode_active: AtomicBool,
    control_scheduled: AtomicBool,
    expected_observation_pending: AtomicBool,
    mismatch_trigger_pending: AtomicBool,
    published_update: AtomicU64,
    pending_observation: parking_lot::Mutex<SckFrameDescriptorObservation>,
    update_gate: parking_lot::Mutex<()>,
    update_queue: dispatch2::DispatchRetained<dispatch2::DispatchQueue>,
    state: parking_lot::Mutex<SckGeometryRecoveryState>,
    callback_failed: Arc<AtomicBool>,
    termination_request: Arc<CaptureTerminationRequest>,
    termination_signal: Arc<CaptureTerminationSignal>,
}

impl SckGeometryControlTask {
    fn run(self) {
        autoreleasepool(|_| {
            self.recovery.run_control(self.stream.0);
        });
    }
}

fn encode_sck_geometry_update(update_token: u64, mismatch_observations: u32) -> u64 {
    assert!(update_token > 0);
    assert!(update_token <= SCK_GEOMETRY_UPDATE_TOKEN_MAX);
    assert!(mismatch_observations <= SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
    let encoded_token = update_token << SCK_GEOMETRY_UPDATE_OBSERVATION_BITS;
    assert_eq!(encoded_token & SCK_GEOMETRY_UPDATE_OBSERVATION_MASK, 0);
    encoded_token | u64::from(mismatch_observations)
}

fn decode_sck_geometry_update_token(published_update: u64) -> u64 {
    published_update >> SCK_GEOMETRY_UPDATE_OBSERVATION_BITS
}

fn decode_sck_geometry_mismatch_observations(published_update: u64) -> u32 {
    let mismatch_observations = published_update & SCK_GEOMETRY_UPDATE_OBSERVATION_MASK;
    let mismatch_observations = u32::try_from(mismatch_observations)
        .expect("SCK geometry mismatch observation field fits u32");
    assert!(mismatch_observations <= SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
    mismatch_observations
}

impl SckGeometryRecovery {
    pub(super) fn new(
        expected: SckExpectedFrameDescriptor,
        callback_failed: Arc<AtomicBool>,
        termination_request: Arc<CaptureTerminationRequest>,
        termination_signal: Arc<CaptureTerminationSignal>,
    ) -> Arc<Self> {
        assert!(valid_frame_dimensions(expected.width, expected.height));
        assert!(nv12_pixel_format(expected.pixel_format));
        Arc::new(Self {
            expected,
            invalidated: AtomicBool::new(false),
            publication: AtomicU8::new(SCK_GEOMETRY_PUBLICATION_ACTIVE),
            episode_active: AtomicBool::new(false),
            control_scheduled: AtomicBool::new(false),
            expected_observation_pending: AtomicBool::new(false),
            mismatch_trigger_pending: AtomicBool::new(false),
            published_update: AtomicU64::new(0),
            pending_observation: parking_lot::Mutex::new(SckFrameDescriptorObservation {
                width: 0,
                height: 0,
                pixel_format: 0,
                plane_layout_valid: false,
                color_attachments_valid: false,
            }),
            update_gate: parking_lot::Mutex::new(()),
            update_queue: build_sck_geometry_update_queue(),
            state: parking_lot::Mutex::new(SckGeometryRecoveryState {
                update_token: 0,
                update_in_flight: None,
                update_attempts: 0,
                mismatch_observations: 0,
                last_observation: SckFrameDescriptorObservation {
                    width: 0,
                    height: 0,
                    pixel_format: 0,
                    plane_layout_valid: false,
                    color_attachments_valid: false,
                },
            }),
            callback_failed,
            termination_request,
            termination_signal,
        })
    }

    pub(super) fn accepts_frame(
        self: &Arc<Self>,
        stream: &SCStream,
        observation: SckFrameDescriptorObservation,
    ) -> bool {
        assert!(valid_frame_dimensions(
            self.expected.width,
            self.expected.height
        ));
        if self.invalidated.load(Ordering::Acquire) {
            return false;
        }
        if !self.publication_is_active() {
            return false;
        }
        if self.frame_descriptor_is_expected(observation) {
            self.record_expected_frame(stream);
            return true;
        }
        self.record_mismatched_frame(stream, observation);
        false
    }

    fn frame_descriptor_is_expected(&self, observation: SckFrameDescriptorObservation) -> bool {
        observation.width == self.expected.width as usize
            && observation.height == self.expected.height as usize
            && observation.pixel_format == self.expected.pixel_format
            && observation.plane_layout_valid
            && observation.color_attachments_valid
    }

    fn observe_expected_frame(&self) {
        if !self.episode_active.load(Ordering::Acquire) {
            return;
        }
        let mut state = self.state.lock();
        if self.invalidated.load(Ordering::Acquire) {
            return;
        }
        assert!(state.update_attempts <= SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX);
        assert!(state.mismatch_observations < SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
        state.update_attempts = 0;
        if state.update_in_flight.is_none() {
            state.mismatch_observations = 0;
        }
        self.episode_active.store(false, Ordering::Release);
    }

    fn record_expected_frame(self: &Arc<Self>, stream: &SCStream) {
        let published_update = self.published_update.load(Ordering::Acquire);
        let recovery_pending = self.episode_active.load(Ordering::Acquire)
            || self.control_scheduled.load(Ordering::Acquire)
            || self.mismatch_trigger_pending.load(Ordering::Acquire)
            || decode_sck_geometry_mismatch_observations(published_update) > 0;
        if !recovery_pending {
            return;
        }
        self.mismatch_trigger_pending
            .store(false, Ordering::Release);
        self.discard_mismatch_observations(published_update);
        self.expected_observation_pending
            .store(true, Ordering::Release);
        self.schedule_control(stream);
    }

    fn record_mismatched_frame(
        self: &Arc<Self>,
        stream: &SCStream,
        observation: SckFrameDescriptorObservation,
    ) {
        assert!(!self.frame_descriptor_is_expected(observation));
        if let Some(mut pending) = self.pending_observation.try_lock() {
            *pending = observation;
        }
        let published_update = self.published_update.load(Ordering::Acquire);
        let update_token = decode_sck_geometry_update_token(published_update);
        if update_token == 0 {
            assert_eq!(published_update, 0);
            self.mismatch_trigger_pending.store(true, Ordering::Release);
        } else {
            let result =
                self.published_update
                    .try_update(Ordering::AcqRel, Ordering::Acquire, |current| {
                        if decode_sck_geometry_update_token(current) != update_token {
                            return None;
                        }
                        let pending = decode_sck_geometry_mismatch_observations(current);
                        if pending == SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX {
                            return None;
                        }
                        let pending = pending
                            .checked_add(1)
                            .expect("bounded SCK geometry mismatch count remains representable");
                        Some(encode_sck_geometry_update(update_token, pending))
                    });
            if let Err(current) = result
                && decode_sck_geometry_update_token(current) == update_token
            {
                assert_eq!(
                    decode_sck_geometry_mismatch_observations(current),
                    SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX
                );
            }
        }
        self.schedule_control(stream);
    }

    fn discard_mismatch_observations(&self, published_update: u64) {
        let update_token = decode_sck_geometry_update_token(published_update);
        if update_token == 0 {
            assert_eq!(published_update, 0);
            return;
        }
        let result =
            self.published_update
                .try_update(Ordering::AcqRel, Ordering::Acquire, |current| {
                    if decode_sck_geometry_update_token(current) != update_token {
                        return None;
                    }
                    if decode_sck_geometry_mismatch_observations(current) == 0 {
                        return None;
                    }
                    Some(encode_sck_geometry_update(update_token, 0))
                });
        if let Err(current) = result
            && decode_sck_geometry_update_token(current) == update_token
        {
            assert_eq!(decode_sck_geometry_mismatch_observations(current), 0);
        }
    }

    fn take_mismatch_observations(&self, update_token: u64) -> u32 {
        assert!(update_token > 0);
        assert!(update_token <= SCK_GEOMETRY_UPDATE_TOKEN_MAX);
        let result =
            self.published_update
                .try_update(Ordering::AcqRel, Ordering::Acquire, |current| {
                    if decode_sck_geometry_update_token(current) != update_token {
                        return None;
                    }
                    if decode_sck_geometry_mismatch_observations(current) == 0 {
                        return None;
                    }
                    Some(encode_sck_geometry_update(update_token, 0))
                });
        let published_update = match result {
            Ok(published_update) => published_update,
            Err(current) => {
                if decode_sck_geometry_update_token(current) == update_token {
                    assert_eq!(decode_sck_geometry_mismatch_observations(current), 0);
                }
                return 0;
            }
        };
        assert_eq!(
            decode_sck_geometry_update_token(published_update),
            update_token
        );
        decode_sck_geometry_mismatch_observations(published_update)
    }

    fn clear_update_publication(&self, update_token: u64) -> std::result::Result<u32, u64> {
        assert!(update_token > 0);
        assert!(update_token <= SCK_GEOMETRY_UPDATE_TOKEN_MAX);
        let result =
            self.published_update
                .try_update(Ordering::AcqRel, Ordering::Acquire, |current| {
                    if decode_sck_geometry_update_token(current) != update_token {
                        return None;
                    }
                    Some(0)
                });
        let published_update = match result {
            Ok(published_update) => published_update,
            Err(current) => return Err(decode_sck_geometry_update_token(current)),
        };
        assert_eq!(
            decode_sck_geometry_update_token(published_update),
            update_token
        );
        Ok(decode_sck_geometry_mismatch_observations(published_update))
    }

    fn schedule_control(self: &Arc<Self>, stream: &SCStream) {
        if self.control_scheduled.swap(true, Ordering::AcqRel) {
            return;
        }
        let task = SckGeometryControlTask {
            recovery: Arc::clone(self),
            stream: SckGeometryControlStream(stream.retain()),
        };
        self.update_queue.exec_async(move || task.run());
    }

    fn run_control(self: &Arc<Self>, stream: Retained<SCStream>) {
        loop {
            if self.invalidated.load(Ordering::Acquire) || !self.publication_is_active() {
                self.expected_observation_pending
                    .store(false, Ordering::Release);
                self.mismatch_trigger_pending
                    .store(false, Ordering::Release);
                let published_update = self.published_update.load(Ordering::Acquire);
                self.discard_mismatch_observations(published_update);
            } else {
                self.process_pending_observations(&stream);
            }
            self.control_scheduled.store(false, Ordering::Release);
            if !self.control_work_is_pending() {
                return;
            }
            if self
                .control_scheduled
                .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
                .is_err()
            {
                return;
            }
        }
    }

    fn control_work_is_pending(&self) -> bool {
        let published_update = self.published_update.load(Ordering::Acquire);
        self.expected_observation_pending.load(Ordering::Acquire)
            || self.mismatch_trigger_pending.load(Ordering::Acquire)
            || decode_sck_geometry_mismatch_observations(published_update) > 0
    }

    fn process_pending_observations(self: &Arc<Self>, stream: &SCStream) {
        if self
            .expected_observation_pending
            .swap(false, Ordering::AcqRel)
        {
            self.observe_expected_frame();
        }
        let published_update = self.published_update.load(Ordering::Acquire);
        let update_token = decode_sck_geometry_update_token(published_update);
        if update_token == 0 {
            assert_eq!(published_update, 0);
            if !self.mismatch_trigger_pending.swap(false, Ordering::AcqRel) {
                return;
            }
            let observation = *self.pending_observation.lock();
            assert!(!self.frame_descriptor_is_expected(observation));
            self.process_mismatched_frame(stream, observation, update_token);
            return;
        }
        self.mismatch_trigger_pending
            .store(false, Ordering::Release);
        let pending = self.take_mismatch_observations(update_token);
        if pending == 0 {
            return;
        }
        assert!(pending <= SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
        let observation = *self.pending_observation.lock();
        assert!(!self.frame_descriptor_is_expected(observation));
        for _ in 0..pending {
            if !self.process_mismatched_frame(stream, observation, update_token) {
                return;
            }
        }
    }

    fn process_mismatched_frame(
        self: &Arc<Self>,
        stream: &SCStream,
        observation: SckFrameDescriptorObservation,
        update_token: u64,
    ) -> bool {
        let action = self.plan_mismatched_frame(observation, update_token);
        match action {
            SckGeometryRecoveryAction::None => {
                if self.invalidated.load(Ordering::Acquire) {
                    return false;
                }
                self.publication_is_active()
            }
            SckGeometryRecoveryAction::StalePublication => false,
            SckGeometryRecoveryAction::Update(update_token) => {
                self.issue_update(stream, update_token);
                false
            }
            SckGeometryRecoveryAction::AttemptsExhausted => {
                self.request_geometry_failure("configuration attempts exhausted", observation);
                false
            }
            SckGeometryRecoveryAction::CompletionStalled => {
                self.request_geometry_failure("configuration completion stalled", observation);
                false
            }
        }
    }

    fn plan_mismatched_frame(
        &self,
        observation: SckFrameDescriptorObservation,
        update_token: u64,
    ) -> SckGeometryRecoveryAction {
        assert!(!self.frame_descriptor_is_expected(observation));
        if self.invalidated.load(Ordering::Acquire) {
            return SckGeometryRecoveryAction::None;
        }
        let mut state = self.state.lock();
        if self.invalidated.load(Ordering::Acquire) {
            return SckGeometryRecoveryAction::None;
        }
        let published_update = self.published_update.load(Ordering::Acquire);
        if decode_sck_geometry_update_token(published_update) != update_token {
            return SckGeometryRecoveryAction::StalePublication;
        }
        self.episode_active.store(true, Ordering::Release);
        state.last_observation = observation;
        if update_token != 0 {
            assert_eq!(state.update_in_flight, Some(update_token));
            return self.observe_update_wait(&mut state);
        }
        assert!(state.update_in_flight.is_none());
        if state.update_attempts == SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX {
            self.invalidate_state(&mut state);
            return SckGeometryRecoveryAction::AttemptsExhausted;
        }
        self.begin_update(&mut state)
    }

    fn observe_update_wait(
        &self,
        state: &mut SckGeometryRecoveryState,
    ) -> SckGeometryRecoveryAction {
        assert!(state.update_in_flight.is_some());
        assert!(state.mismatch_observations < SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
        state.mismatch_observations += 1;
        assert!(state.mismatch_observations <= SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
        if state.mismatch_observations < SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX {
            return SckGeometryRecoveryAction::None;
        }
        self.invalidate_state(state);
        SckGeometryRecoveryAction::CompletionStalled
    }

    fn begin_update(&self, state: &mut SckGeometryRecoveryState) -> SckGeometryRecoveryAction {
        assert!(state.update_in_flight.is_none());
        assert_eq!(self.published_update.load(Ordering::Acquire), 0);
        assert!(state.update_attempts < SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX);
        assert!(state.update_token < SCK_GEOMETRY_UPDATE_TOKEN_MAX);
        state.update_token = state
            .update_token
            .checked_add(1)
            .expect("bounded SCK geometry update token remains representable");
        state.update_attempts += 1;
        state.mismatch_observations = 0;
        state.update_in_flight = Some(state.update_token);
        assert!(state.update_attempts > 0);
        assert_eq!(state.update_in_flight, Some(state.update_token));
        SckGeometryRecoveryAction::Update(state.update_token)
    }

    fn issue_update(self: &Arc<Self>, stream: &SCStream, update_token: u64) {
        assert!(update_token > 0);
        assert!(update_token <= SCK_GEOMETRY_UPDATE_TOKEN_MAX);
        assert!(valid_frame_dimensions(
            self.expected.width,
            self.expected.height
        ));
        let _gate = self.update_gate.lock();
        if !self.publication_is_active() {
            return;
        }
        if self.invalidated.load(Ordering::Acquire) {
            return;
        }
        let published_update = encode_sck_geometry_update(update_token, 0);
        let result = self.published_update.compare_exchange(
            0,
            published_update,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        assert_eq!(result, Ok(0));
        if !self.publication_is_active() {
            self.withdraw_update_publication(update_token);
            return;
        }
        if self.invalidated.load(Ordering::Acquire) {
            self.withdraw_update_publication(update_token);
            return;
        }
        let recovery = Arc::clone(self);
        let completion = RcBlock::new(move |error: *mut NSError| {
            recovery.run_update_completion(update_token, error);
        });
        unsafe {
            stream.updateConfiguration_completionHandler(
                self.expected.configuration.stream_configuration(),
                Some(&completion),
            );
        }
    }

    fn withdraw_update_publication(&self, update_token: u64) {
        assert!(update_token > 0);
        let result = self.clear_update_publication(update_token);
        if let Err(published_update_token) = result {
            assert_eq!(published_update_token, 0);
        }
    }

    fn run_update_completion(&self, update_token: u64, error: *mut NSError) {
        assert!(update_token > 0);
        let result = catch_unwind(AssertUnwindSafe(|| {
            self.complete_update(update_token, error);
        }));
        if result.is_ok() {
            return;
        }
        self.request_callback_failure();
    }

    fn complete_update(&self, update_token: u64, error: *mut NSError) {
        assert!(update_token > 0);
        let error_message = if error.is_null() {
            None
        } else {
            Some(bounded_lifecycle_message(ns_error_message(unsafe {
                &*error
            })))
        };
        let exhausted = self.settle_update(update_token, error_message.is_some());
        if !exhausted {
            return;
        }
        let Some(error_message) = error_message else {
            panic!("failed SCK geometry update owns an error message");
        };
        self.request_last_geometry_failure(format!(
            "configuration failed after {} attempts: {error_message}",
            SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX
        ));
    }

    fn settle_update(&self, update_token: u64, failed: bool) -> bool {
        assert!(update_token > 0);
        let mut state = self.state.lock();
        assert!(state.update_attempts <= SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX);
        if self.invalidated.load(Ordering::Acquire) {
            return false;
        }
        if state.update_in_flight != Some(update_token) {
            return false;
        }
        let cleared = self.clear_update_publication(update_token);
        assert!(cleared.is_ok());
        state.update_in_flight = None;
        state.mismatch_observations = 0;
        if !failed {
            return false;
        }
        if !self.episode_active.load(Ordering::Acquire) {
            return false;
        }
        if state.update_attempts < SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX {
            return false;
        }
        self.invalidate_state(&mut state);
        true
    }

    fn invalidate_state(&self, state: &mut SckGeometryRecoveryState) {
        assert!(state.update_attempts <= SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX);
        assert!(state.mismatch_observations <= SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
        match state.update_in_flight {
            Some(update_token) => {
                let cleared = self.clear_update_publication(update_token);
                assert!(cleared.is_ok());
            }
            None => assert_eq!(self.published_update.load(Ordering::Acquire), 0),
        }
        self.invalidated.store(true, Ordering::Release);
        self.episode_active.store(false, Ordering::Release);
        state.update_in_flight = None;
        state.mismatch_observations = 0;
        assert!(state.update_in_flight.is_none());
    }

    pub(super) fn invalidate(&self) {
        self.begin_shutdown();
        self.invalidated.store(true, Ordering::Release);
        let _gate = self.update_gate.lock();
        self.episode_active.store(false, Ordering::Release);
        let mut state = self.state.lock();
        assert!(state.update_attempts <= SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX);
        assert!(state.mismatch_observations <= SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
        if let Some(update_token) = state.update_in_flight {
            let result = self.clear_update_publication(update_token);
            if let Err(published_update_token) = result {
                assert_eq!(published_update_token, 0);
            }
        } else {
            assert_eq!(self.published_update.load(Ordering::Acquire), 0);
        }
        state.update_in_flight = None;
        state.mismatch_observations = 0;
    }

    pub(super) fn request_callback_failure(&self) {
        if !self.claim_termination_publication() {
            return;
        }
        self.callback_failed.store(true, Ordering::Release);
        self.invalidated.store(true, Ordering::Release);
        self.episode_active.store(false, Ordering::Release);
        let mut state = self.state.lock();
        assert!(state.update_attempts <= SCK_GEOMETRY_UPDATE_ATTEMPTS_MAX);
        assert!(state.mismatch_observations <= SCK_GEOMETRY_UPDATE_MISMATCH_OBSERVATIONS_MAX);
        if let Some(update_token) = state.update_in_flight {
            let result = self.clear_update_publication(update_token);
            if let Err(published_update_token) = result {
                assert_eq!(published_update_token, 0);
            }
        } else {
            assert_eq!(self.published_update.load(Ordering::Acquire), 0);
        }
        state.update_in_flight = None;
        state.mismatch_observations = 0;
        drop(state);
        self.publish_termination(CaptureTerminationEvent::CallbackPanicked);
    }

    fn request_geometry_failure(&self, reason: &str, observation: SckFrameDescriptorObservation) {
        assert!(valid_frame_dimensions(
            self.expected.width,
            self.expected.height
        ));
        assert!(!self.frame_descriptor_is_expected(observation));
        let event = CaptureTerminationEvent::StreamError(bounded_lifecycle_message(format!(
            "SCStream frame descriptor recovery {reason}; expected {}x{} format {:#010x} with valid planes and color attachments, received {}x{} format {:#010x} with planes_valid={} color_valid={}",
            self.expected.width,
            self.expected.height,
            self.expected.pixel_format,
            observation.width,
            observation.height,
            observation.pixel_format,
            observation.plane_layout_valid,
            observation.color_attachments_valid
        )));
        if !self.claim_termination_publication() {
            return;
        }
        self.publish_termination(event);
    }

    fn request_last_geometry_failure(&self, reason: String) {
        let state = self.state.lock();
        let observation = state.last_observation;
        assert!(state.update_attempts > 0);
        drop(state);
        self.request_geometry_failure(&reason, observation);
    }

    fn publication_is_active(&self) -> bool {
        self.publication.load(Ordering::Acquire) == SCK_GEOMETRY_PUBLICATION_ACTIVE
    }

    fn claim_termination_publication(&self) -> bool {
        self.publication
            .compare_exchange(
                SCK_GEOMETRY_PUBLICATION_ACTIVE,
                SCK_GEOMETRY_PUBLICATION_REQUESTED,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
    }

    fn begin_shutdown(&self) {
        let result = self.publication.compare_exchange(
            SCK_GEOMETRY_PUBLICATION_ACTIVE,
            SCK_GEOMETRY_PUBLICATION_SHUTDOWN,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        if let Err(state) = result {
            assert!(matches!(
                state,
                SCK_GEOMETRY_PUBLICATION_REQUESTED | SCK_GEOMETRY_PUBLICATION_SHUTDOWN
            ));
        }
    }

    fn publish_termination(&self, event: CaptureTerminationEvent) {
        assert_eq!(
            self.publication.load(Ordering::Acquire),
            SCK_GEOMETRY_PUBLICATION_REQUESTED
        );
        if !self.termination_request.request(event) {
            return;
        }
        assert!(self.termination_request.is_requested());
        self.termination_signal.request();
    }
}

fn build_sck_geometry_update_queue() -> DispatchRetained<DispatchQueue> {
    let queue_attr =
        DispatchQueueAttr::with_qos_class(DispatchQueueAttr::SERIAL, DispatchQoS::Utility, 0);
    DispatchQueue::new("com.fluxer.voice.scstream.geometry", Some(&queue_attr))
}
