// SPDX-License-Identifier: AGPL-3.0-or-later

import initLibfluxvoice, {
	CaptureChain,
	DeepFilterModel,
	early_client_setup,
	MicrophoneEncoder,
	Session,
	SessionConfig,
	set_panic_reporter,
	take_failed_allocation_bytes,
	wasm_memory_bytes,
} from '../../../generated/libfluxvoice/libfluxvoice';
import {DAVEIdentityPersistence} from '../../e2ee/DAVEIdentityStore';
import {type DAVEModule, DAVEModuleLoader} from '../../e2ee/DAVEWASM';
import {JsDaveCipher} from '../../e2ee/JsDaveBackend';
import {decodeVoiceMediaSinkState, type VoiceMediaSinkState} from '../../protocol/VoiceQos';
import type {DaveWorkerClient} from '../dave/DaveWorkerClient';
import {startDaveWorker} from '../dave/DaveWorkerFactory';
import {
	type ApmConfig,
	AudioSource,
	type CaptureConfig,
	type CaptureFrame,
	type CaptureStats,
	type ClientCoreAssets,
	type ClientCoreCaptureChain,
	type ClientCoreDeepFilterModel,
	type ClientCoreIdentity,
	type ClientCoreIdentityRequest,
	type ClientCoreLoader,
	type ClientCoreMicrophoneEncoder,
	type ClientCoreModule,
	type ClientCoreSession,
	type ClientSessionConfig,
	type CoreInputError,
	type CoreMoveTrackSwitch,
	type CoreReadyMove,
	type CpuPressure,
	type DaveInbound,
	type DecodeTiming,
	Degradation,
	decodedFrameCode,
	type EncodeLimits,
	type EncoderSettings,
	GroupFailure,
	type LayerGrant,
	type LayerLimit,
	type LimitsAckLayer,
	type MediaError,
	MediaError as MediaErrorCode,
	type MediaLimits,
	MediaProtection,
	type MicrophoneEncoderConfig,
	type Micros,
	NsMode,
	type OpusSettings,
	type PathInfo,
	type PathSlot,
	type PeerConnection,
	type PlayoutStream,
	ReferenceSource,
	type RemoteVideoGrant,
	SendError,
	type SessionDescription,
	type SessionEvent,
	type SinkWant,
	type SourceLimit,
	type SsrcAssignment,
	type SsrcKind,
	type TransmitBatch,
	TransmitKind,
	TransportEnd,
	TransportKind,
	type VadThresholds,
	type VideoFrameInput,
	VideoTrack,
	VoiceGate,
} from './ClientCoreBinding';

const LAYER_MASK = 0x0f;
const SCREEN_BIT = 0x10;
const CLASS_VIDEO = 0x20;
const CLASS_RTX = 0x40;
const TEMPORAL_ID_MASK = 0x0f;
const TEMPORAL_COUNT_MASK = 0x07;
const TEMPORAL_COUNT_SHIFT = 4;
const KEYFRAME_BIT = 0x80;
const RECORD_HEADER_BYTES = 20;
const RECORD_FLAG_FIN = 1;
const RECORD_FLAG_REALTIME = 2;
const TRANSMIT_PAYLOAD_BYTES_MIN = 64 * 1024;
const NO_PIXEL_COUNT = -1;
const AUDIO_LEVEL_CODE_MAX = 0xff;

const MEDIA_PROTECTION_CODES: Readonly<Record<MediaProtection, number>> = Object.freeze({
	[MediaProtection.DAVE]: 0,
	[MediaProtection.TRANSPORT]: 1,
});

const TRANSPORT_KIND_CODES: Readonly<Record<TransportKind, number>> = Object.freeze({
	[TransportKind.NATIVE_QUIC]: 0,
	[TransportKind.WEB_TRANSPORT]: 1,
});

const TRANSPORT_END_CODES: Readonly<Record<TransportEnd, number>> = Object.freeze({
	[TransportEnd.CLOSED]: 0,
	[TransportEnd.TIMED_OUT]: 1,
	[TransportEnd.TRANSPORT_FAILURE]: 2,
	[TransportEnd.MEDIA_UNREACHABLE]: 3,
	[TransportEnd.PROTOCOL_VIOLATION]: 4,
});

const SEND_ERROR_CODES: Readonly<Record<SendError, number>> = Object.freeze({
	[SendError.FULL]: 0,
	[SendError.CLOSED]: 1,
});

const VOICE_GATE_CODES: Readonly<Record<VoiceGate, number>> = Object.freeze({
	[VoiceGate.CLOSED]: 0,
	[VoiceGate.ONSET]: 1,
	[VoiceGate.OPEN]: 2,
});

const VOICE_GATES: ReadonlyArray<VoiceGate> = Object.freeze([VoiceGate.CLOSED, VoiceGate.ONSET, VoiceGate.OPEN]);

const AUDIO_SOURCE_CODES: Readonly<Record<AudioSource, number>> = Object.freeze({
	[AudioSource.MICROPHONE]: 0,
	[AudioSource.SCREEN_AUDIO]: 1,
});

const REFERENCE_SOURCE_CODES: Readonly<Record<ReferenceSource, number>> = Object.freeze({
	[ReferenceSource.LOOPBACK]: 0,
	[ReferenceSource.PLAYOUT]: 1,
	[ReferenceSource.MISSING]: 2,
});

const NS_MODE_CODES: Readonly<Record<NsMode, number>> = Object.freeze({
	[NsMode.OFF]: 0,
	[NsMode.RNNOISE]: 1,
	[NsMode.DEEP_FILTER]: 2,
});

function trackBit(track: VideoTrack): number {
	return track === VideoTrack.SCREEN ? SCREEN_BIT : 0;
}

function videoLayerCode(track: VideoTrack, layer: number): number {
	return CLASS_VIDEO | trackBit(track) | (layer & LAYER_MASK);
}

function videoFrameKindCode(frame: VideoFrameInput): number {
	return (
		(frame.keyframe ? KEYFRAME_BIT : 0) |
		((frame.temporalLayers & TEMPORAL_COUNT_MASK) << TEMPORAL_COUNT_SHIFT) |
		(frame.temporalId & TEMPORAL_ID_MASK)
	);
}

function ssrcKindCode(kind: SsrcKind): number {
	switch (kind.kind) {
		case 'audio':
			return kind.source === AudioSource.SCREEN_AUDIO ? SCREEN_BIT : 0;
		case 'video':
			return videoLayerCode(kind.track, kind.layer);
		case 'rtx':
			return CLASS_RTX | trackBit(kind.track) | (kind.layer & LAYER_MASK);
	}
}

function ssrcPairs(assignments: ReadonlyArray<SsrcAssignment>): Uint32Array {
	const flat = new Uint32Array(assignments.length * 2);
	assignments.forEach((assignment, index) => {
		flat[index * 2] = assignment.ssrc;
		flat[index * 2 + 1] = ssrcKindCode(assignment.kind);
	});
	return flat;
}

function grantTriples(grants: ReadonlyArray<LayerGrant>): Uint32Array {
	const flat = new Uint32Array(grants.length * 3);
	grants.forEach((grant, index) => {
		flat[index * 3] = videoLayerCode(grant.track, grant.layer);
		flat[index * 3 + 1] = grant.maxBitrateBps;
		flat[index * 3 + 2] = grant.maxFramerate;
	});
	return flat;
}

interface WasmDaveJob {
	readonly kind: 'daveJob';
	readonly bytes: Uint8Array;
}

interface WasmGroupFailed {
	readonly kind: 'groupFailed';
	readonly reason: GroupFailure;
}

interface WasmLimitsAck {
	readonly kind: 'limitsAck';
	readonly revision: number;
	readonly applied: boolean;
	readonly layers: ReadonlyArray<Omit<LimitsAckLayer, 'bitrateBps'> & {readonly bitrate: number}>;
}

const DEGRADATION_CODES: Readonly<Record<Degradation, number>> = Object.freeze({
	[Degradation.MAINTAIN_RESOLUTION]: 0,
	[Degradation.MAINTAIN_FRAMERATE]: 1,
	[Degradation.BALANCED]: 2,
});

function layerLimitSixes(limits: ReadonlyArray<LayerLimit>): Uint32Array {
	const flat = new Uint32Array(limits.length * 6);
	limits.forEach((limit, index) => {
		flat[index * 6] = videoLayerCode(limit.track, limit.layer);
		flat[index * 6 + 1] = limit.maxBitrateBps;
		flat[index * 6 + 2] = limit.maxFramerate;
		flat[index * 6 + 3] = limit.maxPixels ?? 0;
		flat[index * 6 + 4] = limit.maxLongEdge ?? 0;
		flat[index * 6 + 5] = limit.active ? 1 : 0;
	});
	return flat;
}

function sourceLimitTriples(limits: ReadonlyArray<SourceLimit>): Uint8Array {
	const flat = new Uint8Array(limits.length * 3);
	limits.forEach((limit, index) => {
		flat[index * 3] = limit.source === VideoTrack.SCREEN ? 1 : 0;
		flat[index * 3 + 1] = DEGRADATION_CODES[limit.degradation];
		flat[index * 3 + 2] = limit.active ? 1 : 0;
	});
	return flat;
}

function inputResult(error: string | undefined): CoreInputError | null {
	return error ?? null;
}

function isTransmitKind(kind: number): kind is TransmitKind {
	return kind >= TransmitKind.DATAGRAM && kind <= TransmitKind.CLOSE;
}

function readTransmits(batch: TransmitBatch, poll: (maxBytes: number, maxRecords: number) => Uint8Array): number {
	const recordsLeft = batch.records.length - batch.count;
	if (recordsLeft === 0 || batch.remainingBytes < TRANSMIT_PAYLOAD_BYTES_MIN) {
		return batch.count;
	}
	const bytes = poll(batch.remainingBytes, recordsLeft);
	const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
	let offset = 0;
	while (offset < bytes.byteLength) {
		const kind = view.getUint8(offset);
		const flags = view.getUint8(offset + 1);
		const id = view.getUint32(offset + 4, true);
		const aux = Number(view.getBigInt64(offset + 8, true));
		const length = view.getUint32(offset + 16, true);
		const start = offset + RECORD_HEADER_BYTES;
		if (!isTransmitKind(kind) || start + length > bytes.byteLength) {
			throw new Error('libfluxvoice wrote a malformed transmit record');
		}
		const fields = {
			id,
			sendOrder: aux,
			fin: (flags & RECORD_FLAG_FIN) !== 0,
			realtime: (flags & RECORD_FLAG_REALTIME) !== 0,
			code: aux,
		};
		if (!batch.push(kind, bytes.subarray(start, start + length), fields)) {
			throw new Error('libfluxvoice wrote more transmits than the batch has room for');
		}
		offset = start + length;
	}
	return batch.count;
}

interface SessionDaveGroup {
	readonly worker: DaveWorkerClient;
	readonly group: number;
}

type DaveEffectsScheduler = (apply: (now: Micros) => void) => void;

function errorMessage(error: unknown): string {
	return error instanceof Error ? error.message : String(error);
}

class LibfluxvoiceSession implements ClientCoreSession {
	private released = false;
	private daveGroup: SessionDaveGroup | null = null;
	private daveLoss: string | null = null;

	constructor(
		private readonly session: Session,
		private readonly identity: ClientCoreIdentity | null,
		private readonly scheduleDave: DaveEffectsScheduler,
	) {}

	attachDaveGroup(daveGroup: SessionDaveGroup): void {
		if (this.daveGroup != null) {
			throw new Error('The session already has its DAVE group');
		}
		this.daveGroup = daveGroup;
	}

	daveEffects(effects: Uint8Array): void {
		this.scheduleDave((now) => {
			if (this.released) {
				return;
			}
			try {
				this.session.dave_effects(effects, now);
			} catch (error) {
				this.loseDaveGroup(now, `libfluxvoice refused the DAVE effects: ${errorMessage(error)}`);
			}
		});
	}

	daveGroupLost(reason: string): void {
		this.scheduleDave((now) => {
			if (!this.released) {
				this.loseDaveGroup(now, reason);
			}
		});
	}

	private loseDaveGroup(now: Micros, reason: string): void {
		const daveGroup = this.daveGroup;
		this.daveGroup = null;
		daveGroup?.worker.closeGroup(daveGroup.group);
		this.daveLoss = reason;
		this.session.dave_host_lost(now);
	}

	setReceiveOnly(receiveOnly: boolean, generation: number): CoreInputError | null {
		return inputResult(this.session.set_receive_only(receiveOnly, generation));
	}

	onConnected(path: PathInfo, now: Micros): void {
		this.session.on_connected(path.maxDatagramSize ?? undefined, TRANSPORT_KIND_CODES[path.kind], now);
	}

	onEarlyConnected(path: PathInfo, now: Micros): void {
		this.session.on_early_connected(path.maxDatagramSize ?? undefined, TRANSPORT_KIND_CODES[path.kind], now);
	}

	onEarlyTransportLost(now: Micros): boolean {
		return this.session.on_early_transport_lost(now);
	}

	onDatagram(bytes: Uint8Array, now: Micros): void {
		this.session.on_datagram(bytes, now);
	}

	onControlBytes(chunk: Uint8Array, now: Micros): void {
		this.session.on_control_bytes(chunk, now);
	}

	onKeyframeStream(id: number, chunk: Uint8Array, fin: boolean, now: Micros): void {
		this.session.on_keyframe_stream(id, chunk, fin, now);
	}

	onTransportClosed(end: TransportEnd, now: Micros): void {
		this.session.on_transport_closed(TRANSPORT_END_CODES[end], now);
	}

	pollTransmits(batch: TransmitBatch): number {
		return readTransmits(batch, (maxBytes, maxRecords) => this.session.poll_transmits(maxBytes, maxRecords));
	}

	pollPathTransmits(slot: PathSlot, batch: TransmitBatch): number {
		return readTransmits(batch, (maxBytes, maxRecords) => this.session.poll_path_transmits(slot, maxBytes, maxRecords));
	}

	primarySlot(): PathSlot {
		return this.session.primary_slot();
	}

	beginMove(moveId: string, deadlineMs: number, now: Micros): PathSlot {
		return this.session.begin_move(moveId, deadlineMs, now);
	}

	bindMove(moveId: string, ready: CoreReadyMove, now: Micros): CoreInputError | null {
		return inputResult(
			this.session.bind_move(moveId, ready.bound, ready.leafIndex, ready.epoch, ready.transitionId, now),
		);
	}

	switchMoveSignalling(moveId: string, lastSeq: number, now: Micros): CoreInputError | null {
		return inputResult(this.session.switch_move_signalling(moveId, lastSeq, now));
	}

	switchMoveTracks(moveId: string, tracks: ReadonlyArray<CoreMoveTrackSwitch>, now: Micros): CoreInputError | null {
		const flat = new Uint32Array(tracks.length * 3);
		tracks.forEach((track, index) => {
			flat[index * 3] = track.ssrc;
			flat[index * 3 + 1] = track.firstSeq;
			flat[index * 3 + 2] = track.keyframe ? 1 : 0;
		});
		return inputResult(this.session.switch_move_tracks(moveId, flat, now));
	}

	cancelMove(moveId: string, now: Micros): CoreInputError | null {
		return inputResult(this.session.cancel_move(moveId, now));
	}

	setStandby(held: boolean): void {
		this.session.set_standby(held);
	}

	setVideoPaused(ssrc: number, paused: boolean): void {
		this.session.set_video_paused(ssrc, paused);
	}

	onPathConnected(slot: PathSlot, path: PathInfo, now: Micros): void {
		this.session.on_path_connected(slot, path.maxDatagramSize ?? undefined, TRANSPORT_KIND_CODES[path.kind], now);
	}

	onPathDatagram(slot: PathSlot, bytes: Uint8Array, now: Micros): void {
		this.session.on_path_datagram(slot, bytes, now);
	}

	onPathControlBytes(slot: PathSlot, chunk: Uint8Array, now: Micros): void {
		this.session.on_path_control_bytes(slot, chunk, now);
	}

	onPathKeyframeStream(slot: PathSlot, id: number, chunk: Uint8Array, fin: boolean, now: Micros): void {
		this.session.on_path_keyframe_stream(slot, id, chunk, fin, now);
	}

	onPathClosed(slot: PathSlot, end: TransportEnd, now: Micros): void {
		this.session.on_path_closed(slot, TRANSPORT_END_CODES[end], now);
	}

	reportPathSendFailure(slot: PathSlot, error: SendError): void {
		this.session.report_path_send_failure(slot, SEND_ERROR_CODES[error]);
	}

	setPathDatagramRoom(slot: PathSlot, room: number): void {
		this.session.set_path_datagram_room(slot, room);
	}

	setPathWriteBacklog(slot: PathSlot, oldestUs: Micros): void {
		this.session.set_path_write_backlog(slot, oldestUs);
	}

	setPathRtt(slot: PathSlot, rttUs: Micros): void {
		this.session.set_path_rtt(slot, rttUs);
	}

	reportSendFailure(error: SendError): void {
		this.session.report_send_failure(SEND_ERROR_CODES[error]);
	}

	setDatagramRoom(room: number): void {
		this.session.set_datagram_room(room);
	}

	pollTimeout(): Micros | null {
		const deadline = this.session.poll_timeout();
		return deadline < 0 ? null : deadline;
	}

	onTimeout(now: Micros): void {
		this.session.on_timeout(now);
	}

	pollEvent(): SessionEvent | null {
		let event:
			| Exclude<SessionEvent, {readonly kind: 'limitsAck' | 'groupFailed'}>
			| WasmLimitsAck
			| WasmGroupFailed
			| WasmDaveJob
			| null = this.session.poll_event();
		while (event?.kind === 'daveJob') {
			if (this.daveGroup != null) {
				this.daveGroup.worker.job(this.daveGroup.group, event.bytes);
			}
			event = this.session.poll_event();
		}
		if (event?.kind === 'groupFailed') {
			return {kind: 'groupFailed', reason: event.reason, detail: this.groupFailureDetail(event.reason)};
		}
		if (event?.kind !== 'limitsAck') {
			return event;
		}
		return {
			kind: 'limitsAck',
			revision: event.revision,
			applied: event.applied,
			layers: event.layers.map(({bitrate, ...layer}) => ({...layer, bitrateBps: bitrate})),
		};
	}

	private groupFailureDetail(reason: GroupFailure): string | null {
		if (reason !== GroupFailure.BACKEND_UNAVAILABLE) {
			return null;
		}
		const detail = this.daveLoss;
		this.daveLoss = null;
		return detail;
	}

	close(now: Micros): void {
		this.session.close(now);
	}

	setAudioLevel(source: AudioSource, levelDbov: number): MediaError | null {
		if (!Number.isInteger(levelDbov) || levelDbov < 0 || levelDbov > AUDIO_LEVEL_CODE_MAX) {
			return MediaErrorCode.INVALID_AUDIO_LEVEL;
		}
		const error = this.session.set_audio_level(AUDIO_SOURCE_CODES[source], levelDbov) as MediaError | undefined;
		return error ?? null;
	}

	setCameraBackup(rung: number | null): MediaError | null {
		const error = this.session.set_camera_backup(rung) as MediaError | undefined;
		return error ?? null;
	}

	setVideoPublished(track: VideoTrack, published: boolean): MediaError | null {
		const error = this.session.set_video_published(track === VideoTrack.SCREEN, published) as MediaError | undefined;
		return error ?? null;
	}

	pushAudioFrame(source: AudioSource, opus: Uint8Array, now: Micros): MediaError | null {
		const error = this.session.push_audio_frame(AUDIO_SOURCE_CODES[source], opus, now) as MediaError | undefined;
		return error ?? null;
	}

	pushVoiceFrame(opus: Uint8Array, levelDbov: number, gate: VoiceGate, now: Micros): MediaError | null {
		if (!Number.isInteger(levelDbov) || levelDbov < 0 || levelDbov > AUDIO_LEVEL_CODE_MAX) {
			return MediaErrorCode.INVALID_AUDIO_LEVEL;
		}
		const error = this.session.push_voice_frame(opus, levelDbov, VOICE_GATE_CODES[gate], now) as MediaError | undefined;
		return error ?? null;
	}

	skipAudio(source: AudioSource, now: Micros): MediaError | null {
		const error = this.session.skip_audio(AUDIO_SOURCE_CODES[source], now) as MediaError | undefined;
		return error ?? null;
	}

	resumeAudio(source: AudioSource, now: Micros): MediaError | null {
		const error = this.session.resume_audio(AUDIO_SOURCE_CODES[source], now) as MediaError | undefined;
		return error ?? null;
	}

	setAudioDtx(enabled: boolean, now: Micros): void {
		this.session.set_audio_dtx(enabled, now);
	}

	pushVideoFrame(frame: VideoFrameInput, now: Micros): MediaError | null {
		const error = this.session.push_video_frame(
			videoLayerCode(frame.track, frame.layer),
			frame.codec,
			videoFrameKindCode(frame),
			frame.rtpTimestamp,
			frame.accessUnit,
			now,
		) as MediaError | undefined;
		return error ?? null;
	}

	onDave(input: DaveInbound, now: Micros): void {
		switch (input.kind) {
			case 'executeTransition':
				this.session.dave_execute_transition(input.transitionId, now);
				return;
			case 'prepareEpoch':
				this.session.dave_prepare_epoch(input.transitionId, input.epochId, input.protocolVersion, now);
				return;
			case 'externalSenderPackage':
				this.session.dave_external_sender_package(input.bytes, now);
				return;
			case 'proposals':
				this.session.dave_proposals(input.bytes, now);
				return;
			case 'announceCommit':
				this.session.dave_announce_commit(input.transitionId, input.commit, now);
				return;
			case 'welcome':
				this.session.dave_welcome(input.transitionId, input.welcome, now);
				return;
		}
	}

	onSessionDescription(description: SessionDescription): CoreInputError | null {
		if (description.earlyKeyPackage === true) {
			return inputResult(
				this.session.on_early_session_description(description.mediaSessionId, description.daveProtocolVersion),
			);
		}
		return inputResult(
			this.session.on_session_description(description.mediaSessionId, description.daveProtocolVersion),
		);
	}

	sinkWants(wants: ReadonlyArray<SinkWant>): CoreInputError | null {
		return inputResult(
			this.session.sink_wants(
				Uint32Array.from(wants, (want) => want.ssrc),
				Uint8Array.from(wants, (want) => want.quality),
				Float64Array.from(wants, (want) => want.pixelCount ?? NO_PIXEL_COUNT),
			),
		);
	}

	membersJoined(members: ReadonlyArray<PeerConnection>): CoreInputError | null {
		return inputResult(
			this.session.members_joined(
				BigUint64Array.from(members, (member) => member.userId),
				members.map((member) => member.connectionId),
			),
		);
	}

	memberLeft(member: PeerConnection): CoreInputError | null {
		return inputResult(this.session.member_left(member.userId, member.connectionId));
	}

	peerSsrcs(member: PeerConnection, ssrcs: ReadonlyArray<SsrcAssignment>): CoreInputError | null {
		return inputResult(this.session.peer_ssrcs(member.userId, member.connectionId, ssrcPairs(ssrcs)));
	}

	decoderNeedsKeyframe(peer: PeerConnection, track: VideoTrack, now: Micros): CoreInputError | null {
		return inputResult(
			this.session.decoder_needs_keyframe(peer.userId, peer.connectionId, track === VideoTrack.SCREEN, now),
		);
	}

	reportPlayoutDelay(peer: PeerConnection, stream: PlayoutStream, delay: Micros): CoreInputError | null {
		const screen =
			stream.kind === 'video' ? stream.track === VideoTrack.SCREEN : stream.source === AudioSource.SCREEN_AUDIO;
		return inputResult(
			this.session.report_playout_delay(peer.userId, peer.connectionId, screen, stream.kind === 'video', delay),
		);
	}

	reportAudioPlayoutTarget(
		peer: PeerConnection,
		source: AudioSource,
		target: Micros,
		now: Micros,
	): CoreInputError | null {
		return inputResult(
			this.session.report_audio_playout_target(
				peer.userId,
				peer.connectionId,
				source === AudioSource.SCREEN_AUDIO,
				target,
				now,
			),
		);
	}

	replaceGrants(limits: MediaLimits): CoreInputError | null {
		return inputResult(
			this.session.replace_grants(
				BigInt(limits.revision),
				layerLimitSixes(limits.layers),
				sourceLimitTriples(limits.sources),
				limits.microphoneMaxBps ?? undefined,
				limits.screenAudioMaxBps ?? undefined,
			),
		);
	}

	setAudioCeiling(source: AudioSource, bps: number): CoreInputError | null {
		return inputResult(this.session.set_audio_ceiling(AUDIO_SOURCE_CODES[source], bps));
	}

	encodeLimits(track: VideoTrack): EncodeLimits {
		const limits: EncodeLimits = this.session.encode_limits(track === VideoTrack.SCREEN);
		return limits;
	}

	encoderConfigured(track: VideoTrack, layer: number, settings: EncoderSettings | null): CoreInputError | null {
		const code = videoLayerCode(track, layer);
		return inputResult(
			settings == null
				? this.session.encoder_stopped(code)
				: this.session.encoder_configured(
						code,
						settings.width,
						settings.height,
						settings.framerate,
						settings.bitrateBps,
					),
		);
	}

	setRemoteVideoGrant(peer: PeerConnection, track: VideoTrack, grant: RemoteVideoGrant | null): CoreInputError | null {
		return inputResult(
			this.session.set_remote_video_grant(
				peer.userId,
				peer.connectionId,
				track === VideoTrack.SCREEN,
				grant?.maxWidth,
				grant?.maxHeight,
				grant?.maxFramerate ?? undefined,
			),
		);
	}

	videoDecoded(
		peer: PeerConnection,
		track: VideoTrack,
		width: number,
		height: number,
		timing: DecodeTiming,
		now: Micros,
	): boolean {
		return this.session.video_decoded(
			peer.userId,
			peer.connectionId,
			width,
			height,
			decodedFrameCode(track, timing),
			now,
		);
	}

	videoFramesDropped(peer: PeerConnection, track: VideoTrack, frames: number): CoreInputError | null {
		return inputResult(
			this.session.video_frames_dropped(peer.userId, peer.connectionId, track === VideoTrack.SCREEN, frames),
		);
	}

	requestReceiveReports(ssrcs: ReadonlyArray<number>, intervalMs: number): CoreInputError | null {
		return inputResult(this.session.request_receive_reports(Uint32Array.from(ssrcs), intervalMs));
	}

	setQosVersion(version: number, now: Micros): void {
		this.session.set_qos_version(version, now);
	}

	setCpuPressure(pressure: CpuPressure, now: Micros): CoreInputError | null {
		return inputResult(this.session.set_cpu_pressure(pressure, now));
	}

	setDownlinkEstimate(bps: number | null, now: Micros): void {
		this.session.set_downlink_estimate(bps ?? undefined, now);
	}

	applyMediaSinkState(payload: string): CoreInputError | null {
		let state: VoiceMediaSinkState;
		try {
			state = decodeVoiceMediaSinkState(JSON.parse(payload));
		} catch {
			return 'malformedSinkState';
		}
		return inputResult(
			this.session.on_media_sink_state(
				state.revision,
				Uint32Array.from(state.sinks, (sink) => sink.ssrc),
				Uint8Array.from(state.sinks, (sink) => (sink.paused ? 1 : 0)),
				state.sinks.map((sink) => sink.rid ?? ''),
			),
		);
	}

	free(): void {
		if (this.released) {
			return;
		}
		this.released = true;
		const daveGroup = this.daveGroup;
		this.daveGroup = null;
		try {
			daveGroup?.worker.closeGroup(daveGroup.group);
			this.session.free();
		} finally {
			this.identity?.free();
		}
	}
}

class LibfluxvoiceDeepFilterModel implements ClientCoreDeepFilterModel {
	constructor(readonly model: DeepFilterModel) {}

	free(): void {
		this.model.free();
	}
}

class LibfluxvoiceCaptureChain implements ClientCoreCaptureChain {
	constructor(private readonly chain: CaptureChain) {}

	process(pcm: Float32Array, rate: number, channels: number, stamp: number): CaptureFrame | null {
		const frame: CaptureFrame | null = this.chain.process(pcm, rate, channels, stamp);
		return frame;
	}

	nextFrame(): CaptureFrame | null {
		const frame: CaptureFrame | null = this.chain.next_frame();
		return frame;
	}

	prepareReference(source: ReferenceSource, rate: number, channels: number): void {
		this.chain.prepare_reference(REFERENCE_SOURCE_CODES[source], rate, channels);
	}

	pushReference(source: ReferenceSource, pcm: Float32Array, rate: number, channels: number, stamp: number): void {
		this.chain.push_reference(REFERENCE_SOURCE_CODES[source], pcm, rate, channels, stamp);
	}

	setApmConfig(config: ApmConfig): void {
		this.chain.set_apm_config(config.aecEnabled, config.highPassEnabled, config.agcEnabled);
	}

	setVadThresholds(vad: VadThresholds): void {
		this.chain.set_vad_thresholds(vad.on, vad.off);
	}

	setNoiseMode(mode: NsMode): void {
		this.chain.set_noise_mode(NS_MODE_CODES[mode]);
	}

	installDeepFilter(model: ClientCoreDeepFilterModel): void {
		if (!(model instanceof LibfluxvoiceDeepFilterModel)) {
			throw new TypeError('not a libfluxvoice DeepFilterNet model');
		}
		this.chain.install_deep_filter(model.model);
	}

	reportDeepFilterCost(frames: number, elapsedUs: number): void {
		this.chain.report_deep_filter_cost(frames, elapsedUs);
	}

	suspendDeepFilter(): void {
		this.chain.suspend_deep_filter();
	}

	stats(): CaptureStats {
		const stats: CaptureStats = this.chain.stats();
		return stats;
	}

	free(): void {
		this.chain.free();
	}
}

class LibfluxvoiceMicrophoneEncoder implements ClientCoreMicrophoneEncoder {
	constructor(private readonly encoder: MicrophoneEncoder) {}

	setPushToTalk(pushToTalk: boolean): void {
		this.encoder.set_push_to_talk(pushToTalk);
	}

	setDtx(dtx: boolean): void {
		this.encoder.set_dtx(dtx);
	}

	setBitrate(bps: number): void {
		this.encoder.set_bitrate(bps);
	}

	apply(settings: OpusSettings): void {
		this.encoder.apply(settings.complexity, settings.packetLossPerc, settings.dtx);
	}

	reset(): void {
		this.encoder.reset();
	}

	encode(pcm: Float32Array, speaking: boolean): Uint8Array | null {
		return this.encoder.encode(pcm, speaking) ?? null;
	}

	gate(): VoiceGate | null {
		const code = this.encoder.gate();
		return code == null ? null : (VOICE_GATES[code] ?? null);
	}

	levelDbov(): number {
		return this.encoder.level_dbov();
	}

	free(): void {
		this.encoder.free();
	}
}

interface WorkerIdentity {
	readonly worker: DaveWorkerClient;
	readonly identity: number;
}

export type DaveWorkerStarter = () => Promise<DaveWorkerClient>;

export class LibfluxvoiceCore implements ClientCoreModule {
	private readonly identities = new WeakMap<ClientCoreIdentity, WorkerIdentity>();
	private panicListener: ((report: string) => void) | null = null;
	private daveWorker: Promise<DaveWorkerClient> | null = null;

	constructor(
		private readonly dave: DAVEModule,
		private readonly startDaveWorker: DaveWorkerStarter,
	) {
		set_panic_reporter((report: string) => this.panicListener?.(report));
	}

	onPanic(listener: (report: string) => void): void {
		this.panicListener = listener;
	}

	wasmMemoryBytes(): number {
		return wasm_memory_bytes();
	}

	takeFailedAllocationBytes(): number {
		return take_failed_allocation_bytes();
	}

	async prepareIdentity(request: ClientCoreIdentityRequest): Promise<ClientCoreIdentity> {
		if (request.persistence === DAVEIdentityPersistence.DEVICE && request.staticClientSessionId == null) {
			throw new Error('A device DAVE identity needs the static client session id');
		}
		const worker = await this.runningDaveWorker();
		const prepared = await worker.prepareIdentity(request);
		let freed = false;
		const identity: ClientCoreIdentity = {
			publicKey: prepared.publicKey,
			persistentPublicKey: prepared.persistentPublicKey,
			free: () => {
				if (!freed) {
					freed = true;
					worker.freeIdentity(prepared.identity);
				}
			},
		};
		this.identities.set(identity, {worker, identity: prepared.identity});
		return identity;
	}

	prewarmDave(): void {
		this.runningDaveWorker().catch(() => {});
	}

	private async runningDaveWorker(): Promise<DaveWorkerClient> {
		const current = this.daveWorker;
		if (current != null) {
			const worker = await current.catch(() => null);
			if (worker != null && !worker.lost) {
				return worker;
			}
			if (this.daveWorker !== current) {
				return this.runningDaveWorker();
			}
		}
		const starting = this.startDaveWorker();
		this.daveWorker = starting;
		return starting;
	}

	createSession(config: ClientSessionConfig, now: Micros): ClientCoreSession {
		const {identity} = config;
		if (config.mediaProtection === MediaProtection.TRANSPORT) {
			if (identity != null) {
				identity.free();
				throw new Error('A transport protected session takes no DAVE identity');
			}
			const sessionConfig = this.sessionConfig(config);
			return new LibfluxvoiceSession(
				new Session(sessionConfig, undefined, config.receiveOnly, config.publishGeneration, now),
				null,
				config.onDaveEffects,
			);
		}
		if (identity == null) {
			throw new Error('A DAVE protected session needs a DAVE identity');
		}
		const workerIdentity = this.identities.get(identity);
		if (workerIdentity == null) {
			identity.free();
			throw new Error('The DAVE identity was not prepared by libfluxvoice');
		}
		let sessionConfig: SessionConfig;
		try {
			sessionConfig = this.sessionConfig(config);
		} catch (error) {
			identity.free();
			throw error;
		}
		const identityHandle = sessionConfig.identity;
		let cipher: JsDaveCipher;
		try {
			cipher = new JsDaveCipher(this.dave, null);
		} catch (error) {
			sessionConfig.free();
			identity.free();
			throw error;
		}
		let session: Session;
		try {
			session = new Session(sessionConfig, cipher, config.receiveOnly, config.publishGeneration, now);
		} catch (error) {
			cipher.free();
			identity.free();
			throw error;
		}
		const wrapped = new LibfluxvoiceSession(session, identity, config.onDaveEffects);
		const {worker} = workerIdentity;
		let group: number;
		try {
			group = worker.openGroup({
				identity: workerIdentity.identity,
				identityHandle,
				selfDaveUserId: session.local_dave_user_id(),
				userId: config.localUserId.toString(),
				connectionId: config.connectionId,
				onEffects: (effects) => wrapped.daveEffects(effects),
				onLost: (reason) => wrapped.daveGroupLost(reason),
			});
		} catch (error) {
			wrapped.free();
			throw error;
		}
		wrapped.attachDaveGroup({worker, group});
		return wrapped;
	}

	private sessionConfig(config: ClientSessionConfig): SessionConfig {
		return new SessionConfig(
			config.connectToken,
			BigInt(config.advertisedCapabilities),
			config.localUserId,
			config.connectionId,
			ssrcPairs(config.localSsrcs),
			grantTriples(config.localGrants),
			MEDIA_PROTECTION_CODES[config.mediaProtection],
		);
	}

	createMicrophoneEncoder(config: MicrophoneEncoderConfig): ClientCoreMicrophoneEncoder {
		return new LibfluxvoiceMicrophoneEncoder(new MicrophoneEncoder(config.channels, config.bitrateBps, config.music));
	}

	earlyClientSetup(binding: Uint8Array, voiceToken: Uint8Array): Uint8Array {
		return early_client_setup(binding, voiceToken);
	}

	createCaptureChain(config: CaptureConfig): ClientCoreCaptureChain {
		return new LibfluxvoiceCaptureChain(
			new CaptureChain(
				config.channels,
				config.apm.aecEnabled,
				config.apm.highPassEnabled,
				config.apm.agcEnabled,
				config.vad.on,
				config.vad.off,
			),
		);
	}

	loadDeepFilterModel(archive: Uint8Array): ClientCoreDeepFilterModel {
		return new LibfluxvoiceDeepFilterModel(new DeepFilterModel(archive));
	}
}

interface LibfluxvoiceCoreParts {
	readonly loadDave: (assets: ClientCoreAssets) => Promise<DAVEModule>;
	readonly startDaveWorker: (assets: ClientCoreAssets) => Promise<DaveWorkerClient>;
}

export function libfluxvoiceCoreLoader(parts: LibfluxvoiceCoreParts): ClientCoreLoader {
	return async (assets) => {
		const [, dave] = await Promise.all([
			initLibfluxvoice({module_or_path: assets.libfluxvoiceUrl}),
			parts.loadDave(assets),
		]);
		return new LibfluxvoiceCore(dave, () => parts.startDaveWorker(assets));
	};
}

export const loadLibfluxvoiceCore: ClientCoreLoader = libfluxvoiceCoreLoader({
	loadDave: (assets) => new DAVEModuleLoader({assets: {libdaveWasmUrl: assets.libdaveUrl}, logger: null}).load(),
	startDaveWorker,
});
