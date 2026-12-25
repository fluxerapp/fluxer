// SPDX-License-Identifier: AGPL-3.0-or-later

import {installDesktopVoiceLease} from '@app/features/desktop_tabs/state/VoiceLeaseClient';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import type {GatewayErrorData} from '@app/features/gateway/transport/GatewaySocket';
import type {GuildReadyData} from '@app/features/gateway/types/GatewayGuildTypes';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import Guilds from '@app/features/guild/state/Guilds';
import Keybind from '@app/features/input/state/InputKeybind';
import {SoundType, setSoundOutputDeviceIdResolver} from '@app/features/notification/utils/SoundUtils';
import MediaPermission from '@app/features/permissions/system/state/MediaPermission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {loadLazyModule} from '@app/features/platform/utils/LazyModuleLoader';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import Sound from '@app/features/ui/state/Sound';
import Users from '@app/features/user/state/Users';
import {
	CALL_RING_RETRIES,
	requestCallRing,
	requestCallStopRinging,
} from '@app/features/voice/commands/CallRingRequests';
import {
	CallRingback,
	type CallRingbackInput,
	type CallRingEngine,
	type CallRingFailure,
	type CallRingOutcome,
	type CallRingRequest,
} from '@app/features/voice/engine/CallRingback';
import {
	fluxerVoicePrivacy,
	isFluxerVoiceRoom,
	isFluxerVoiceRoomMediaConnecting,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import OwnCameraHandoff from '@app/features/voice/engine/OwnCameraHandoff';
import {type PendingSelfVoiceState, SELF_VOICE_MEMBER_KEY} from '@app/features/voice/engine/PendingSelfVoiceState';
import {Store, useStoreVersion} from '@app/features/voice/engine/Store';
import {
	connectingAudibleInput,
	NOT_AUDIBLE_INPUT,
	type VoiceAudibleInput,
	VoiceAudibleLatch,
	type VoiceMicrophoneReadiness,
	type VoiceReceiveReadiness,
} from '@app/features/voice/engine/VoiceAudible';
import {getVoiceAudioControlsFromAppState} from '@app/features/voice/engine/VoiceAudioControls';
import {
	IDLE_VOICE_CALL_SLOT,
	isSameVoiceCallTarget,
	selectVoiceCallSlot,
	type VoiceCallSlot,
	type VoiceCallTarget,
} from '@app/features/voice/engine/VoiceCallSlot';
import {VoiceCallSounds, voiceCallSoundsHost} from '@app/features/voice/engine/VoiceCallSounds';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';
import {
	isRepeatedJoinActivation,
	type StaleVoiceConnectionOutcome,
	type VoiceJoinActivation,
	waitForStaleVoiceConnection,
} from '@app/features/voice/engine/VoiceJoinGuards';
import {runVoiceJoinPreflight, type VoiceJoinPreflightStep} from '@app/features/voice/engine/VoiceJoinPreflight';
import type {VoiceRemoteMicrophoneState} from '@app/features/voice/engine/VoiceMediaLiveness';
import {VoiceMediaWatch} from '@app/features/voice/engine/VoiceMediaWatch';
import {watchVoiceOutputSink} from '@app/features/voice/engine/VoiceOutputSinkEvents';
import type {LivekitParticipantSnapshot} from '@app/features/voice/engine/VoiceParticipantStateMachine';
import {showVoicePlayoutStalled} from '@app/features/voice/engine/VoicePlayoutNotice';
import {VoicePrewarm, type VoicePrewarmTrigger} from '@app/features/voice/engine/VoicePrewarm';
import type * as VoiceRuntimeModule from '@app/features/voice/engine/VoiceRuntimeModule';
import {currentSoundOutputDeviceId} from '@app/features/voice/engine/VoiceStreamsOutput';
import {
	selectVoiceEngineV2AppMuteReason,
	type VoiceEngineV2AppVoiceMuteReason,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppSelectors';
import voiceStates from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import {VoiceJoinNavigation} from '@app/features/voice/presentation/VoiceJoinNavigation';
import type {VoicePresentation} from '@app/features/voice/presentation/VoicePresentation';
import {
	browserVoicePresentationClockHost,
	type VoiceChannelRowStatus,
	VoicePresentationClock,
	type VoicePresentationClockHost,
} from '@app/features/voice/presentation/VoicePresentationClock';
import {
	markVoiceUiTimelineAfterPaint,
	VoiceUiTimelineMark,
} from '@app/features/voice/presentation/VoiceUiTimelineMarks';
import CallInitiator from '@app/features/voice/state/CallInitiator';
import {computeChannelE2EEStatus} from '@app/features/voice/state/ChannelE2EEStatus';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import VoiceCallLayout from '@app/features/voice/state/VoiceCallLayout';
import {resolveOwnStaleConnectionId} from '@app/features/voice/state/VoiceConnectionLock';
import VoiceSessionRestore, {type VoiceSessionRestoreSnapshot} from '@app/features/voice/state/VoiceSessionRestore';
import {routeVoiceGatewayReady} from '@app/features/voice/utils/VoiceGatewayRebind';
import {
	isVoiceActivityPermissionDenied,
	isVoicePermissionMuteActive,
} from '@app/features/voice/utils/VoicePermissionUtils';
import {ME} from '@fluxer/constants/src/AppConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {
	fluxerVoiceJoinGate,
	fluxerVoiceNativeDesktopAvailable,
	fluxerVoicePrewarmPolicy,
	VoiceConnectStep,
	type VoicePlayoutStallCause,
	voiceConnectTimeline,
} from '@fluxer/voice_client/support';
import type {VoiceEngineV2Model} from '@fluxer/voice_engine_v2/src/protocol/types';
import type {Room, RoomEvent, Track} from 'livekit-client';
import {compareStructural, makeObservable, observableRef, runInAction} from 'mobx';

const logger = new Logger('VoiceRuntime');

const IDLE_LOAD_TIMEOUT_MS = 10_000;
const CHANNEL_RENDER_WAIT_MS = 15_000;

const MEDIA_LIVENESS_POLL_MS = 250;
const MICROPHONE_SOURCE = 'microphone' as Track.Source.Microphone;
const ROOM_TRUTH_EVENTS = [
	'localTrackPublished',
	'localTrackUnpublished',
	'participantConnected',
	'participantDisconnected',
	'connected',
] as const;

interface PendingJoin {
	readonly target: VoiceCallTarget;
	readonly startedAt: number;
}

export interface VoiceJoinOptions {
	readonly inputTimeStamp?: number;
	readonly navigate?: boolean;
	readonly initialViewerStreamKeys?: Array<string>;
	readonly skipConfirm?: boolean;
	readonly skipChannelGate?: boolean;
}

export interface VoiceSessionRestoreOptions {
	readonly restoreVideo?: boolean;
	readonly restoreStream?: boolean;
}

interface PendingRestore {
	readonly target: VoiceCallTarget;
	staleConnectionId: string | null;
	readonly abort: AbortController;
}

interface CallSlotMarks {
	attemptStartedAt: number;
	connectingShown: boolean;
	audible: boolean;
	revealed: boolean;
}

const mediaSessionIds = new WeakMap<Room, string>();
let nextMediaSessionId = 0;

function mediaSessionIdFor(room: Room): string {
	let id = mediaSessionIds.get(room);
	if (id === undefined) {
		nextMediaSessionId += 1;
		id = `media-session-${nextMediaSessionId}`;
		mediaSessionIds.set(room, id);
	}
	return id;
}

type LoadedVoiceRuntime = typeof VoiceRuntimeModule;
type MediaEngine = LoadedVoiceRuntime['MediaEngine'];

export interface CallRingSources {
	readonly serverRinging: (channelId: string) => ReadonlyArray<string> | null;
	readonly classifyFailure: (error: unknown) => CallRingFailure;
	readonly onRefused: (error: unknown) => void;
	readonly leave: (channelId: string) => void;
}

type VoiceRuntimeLoadReason =
	| 'current-user-voice-state'
	| 'call-ring'
	| 'join'
	| 'session-restore'
	| 'action'
	| 'idle'
	| 'prewarm'
	| 'engine-created';

interface VoiceRuntimeConnection {
	readonly guildId: string | null;
	readonly channelId: string | null;
	readonly connectionId: string | null;
	readonly connected: boolean;
	readonly connecting: boolean;
	readonly reconnecting: boolean;
}

const NO_VOICE_CONNECTION: VoiceRuntimeConnection = Object.freeze({
	guildId: null,
	channelId: null,
	connectionId: null,
	connected: false,
	connecting: false,
	reconnecting: false,
});

const NO_PARTICIPANTS: Readonly<Record<string, LivekitParticipantSnapshot>> = Object.freeze({});

type IdleLoadState =
	| {readonly kind: 'waiting-for-ready'; readonly channelRendered: boolean}
	| {readonly kind: 'waiting-for-channel'; readonly timer: number}
	| {readonly kind: 'waiting-for-idle'; readonly cancel: () => void}
	| {readonly kind: 'done'};

function isWindowAttended(): boolean {
	return typeof document !== 'undefined' && document.visibilityState === 'visible' && document.hasFocus();
}

function runWhenIdle(callback: () => void): () => void {
	if (typeof window.requestIdleCallback === 'function') {
		const handle = window.requestIdleCallback(callback, {timeout: IDLE_LOAD_TIMEOUT_MS});
		return () => window.cancelIdleCallback(handle);
	}
	const handle = window.setTimeout(callback, 1000);
	return () => window.clearTimeout(handle);
}

class VoiceRuntime extends Store {
	private loaded: LoadedVoiceRuntime | null = null;
	private registeredEngine: MediaEngine | null = null;
	private loading: Promise<LoadedVoiceRuntime> | null = null;
	private idleLoad: IdleLoadState = {kind: 'waiting-for-ready', channelRendered: false};
	private prewarmed = false;
	private panelTargetState: VoiceCallTarget | null = null;
	private joinInFlight: number | null = null;
	private joinGeneration = 0;
	private pendingJoin: PendingJoin | null = null;
	private pendingSelfState: PendingSelfVoiceState | null = null;
	private pendingSelfSupersedes: string | null = null;
	private slotState: VoiceCallSlot = IDLE_VOICE_CALL_SLOT;
	private audibleInputState: VoiceAudibleInput = NOT_AUDIBLE_INPUT;
	private readonly audibleLatch = new VoiceAudibleLatch();
	private readonly presentationClock: VoicePresentationClock;
	private readonly mediaWatch = new VoiceMediaWatch();
	private livenessTimer: ReturnType<typeof setInterval> | null = null;
	private truthRoom: Room | null = null;
	private truthRoomDisposers: Array<() => void> = [];
	private marks: CallSlotMarks = {attemptStartedAt: 0, connectingShown: false, audible: false, revealed: false};
	private readonly callSounds: VoiceCallSounds;
	readonly callRingback: CallRingback;
	private callRingSources: CallRingSources | null = null;
	private readonly disposers: Array<() => void> = [];
	private readonly joinNavigation: VoiceJoinNavigation;
	private readonly voicePrewarm: VoicePrewarm;
	private lastActivation: VoiceJoinActivation | null = null;
	private pendingRestore: PendingRestore | null = null;

	constructor(
		clockHost: VoicePresentationClockHost = browserVoicePresentationClockHost,
		joinNavigation: VoiceJoinNavigation = new VoiceJoinNavigation(),
		voicePrewarm: VoicePrewarm = new VoicePrewarm(),
	) {
		super();
		this.presentationClock = new VoicePresentationClock(clockHost);
		this.joinNavigation = joinNavigation;
		this.voicePrewarm = voicePrewarm;
		this.callSounds = new VoiceCallSounds(
			voiceCallSoundsHost({
				userId: () => Users.currentUserId,
				connectionId: () => this.connectionId,
				requestEntranceSound: () => this.engine?.requestEntranceSound(),
				withholdJoinSound: (target) => target.guildId === null && this.callRingback.withholdJoinSound(target.channelId),
			}),
		);
		this.callRingback = new CallRingback({
			ring: (channelId, recipients, signal, retry) =>
				requestCallRing(channelId, recipients, {signal, retries: retry ? CALL_RING_RETRIES : 0}),
			ringOutsideCall: (channelId, recipients) => requestCallRing(channelId, recipients),
			stopRinging: (channelId, recipients) => {
				requestCallStopRinging(channelId, recipients).catch((error: unknown) => {
					logger.warn('Failed to stop ringing call recipients', {channelId, error});
				});
			},
			classifyFailure: (error) => this.callRingSources?.classifyFailure(error) ?? 'other',
			refused: (channelId, attemptStartedAt, error) => {
				void this.failCallAttemptInPlace(channelId, attemptStartedAt);
				this.callRingSources?.onRefused(error);
			},
			refusedOutsideFluxerVoice: (channelId, error) => {
				this.callRingSources?.onRefused(error);
				this.callRingSources?.leave(channelId);
			},
			startSound: () => Sound.startOutgoingRing(),
			stopSound: () => Sound.stopOutgoingRing(),
			releaseJoinSound: (channelId) => this.callSounds.releaseWithheldJoin({guildId: null, channelId}),
			markRingSent: () => markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.RING_SENT),
			markRingbackStarted: () => markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.RINGBACK_STARTED),
			now: () => performance.now(),
			schedule: (delayMs, callback) => {
				const timer = setTimeout(callback, delayMs);
				return () => clearTimeout(timer);
			},
		});
		makeObservable<
			this,
			'loaded' | 'registeredEngine' | 'panelTargetState' | 'slotState' | 'audibleInputState' | 'pendingSelfState'
		>(this, {
			loaded: observableRef,
			registeredEngine: observableRef,
			panelTargetState: observableRef,
			slotState: observableRef,
			audibleInputState: observableRef,
			pendingSelfState: observableRef,
		});
		Sound.setSelfDeafenedResolver(() => getEffectiveAudioState().effectiveDeaf);
		setSoundOutputDeviceIdResolver(currentSoundOutputDeviceId);
		Keybind.setVoiceActivityDeniedResolver(() => isVoiceActivityPermissionDenied(this.guildId, this.channelId));
		this.disposers.push(
			safeReaction(
				() => this.presentationClock.presentation,
				(presentation) => this.recordTimelineMarks(presentation),
			),
			safeReaction(
				() => this.pendingSelfConfirmationStates(),
				() => runInAction(() => this.reconcilePendingSelf(this.slotState)),
			),
			safeReaction(
				() => this.readCallRingbackInput(),
				(input) => this.callRingback.sync(input),
			),
			safeReaction(
				() => this.directCallChannelId,
				(_next, previous) => {
					if (previous !== null) CallInitiator.releaseLeftCall(previous);
				},
			),
			watchVoiceOutputSink({
				rejected: (deviceId) => this.recoverPlayout(this.mediaWatch.noteSinkRejected(deviceId)),
				applied: (deviceId) => this.mediaWatch.noteSinkApplied(deviceId),
			}),
		);
	}

	attachCallRingSources(sources: CallRingSources): void {
		this.callRingSources = sources;
		this.callRingback.sync(this.readCallRingbackInput());
	}

	requestCallRing(request: CallRingRequest): void {
		this.callRingback.request(request);
		this.callRingback.sync(this.readCallRingbackInput());
	}

	ringCallRecipients(request: CallRingRequest): Promise<CallRingOutcome> {
		this.callRingback.sync(this.readCallRingbackInput());
		return this.callRingback.ringLater(request);
	}

	cancelCallRing(channelId: string): void {
		this.callRingback.cancel(channelId);
	}

	private readCallRingbackInput(): CallRingbackInput {
		const record = this.callRingback.current;
		if (record === null) {
			return {
				slot: this.slotState,
				engine: this.callRingEngine(),
				calleeJoined: false,
				serverRinging: null,
				deafened: false,
				soundEnabled: false,
			};
		}
		const userId = Users.currentUserId;
		return {
			slot: this.slotState,
			engine: this.callRingEngine(),
			calleeJoined: Object.values(voiceStates.getAllVoiceStatesInChannel(ME, record.channelId)).some(
				(state) => state.user_id !== userId,
			),
			serverRinging: this.callRingSources?.serverRinging(record.channelId) ?? null,
			deafened: getEffectiveAudioState().effectiveDeaf,
			soundEnabled: Sound.isSoundTypeEnabled(SoundType.OutgoingRing),
		};
	}

	private callRingEngine(): CallRingEngine {
		const engine = this.engine;
		const room = engine === null ? null : (engine.room ?? engine.connectingRoom);
		if (room === null) return 'unknown';
		return isFluxerVoiceRoom(room) ? 'fluxer_voice' : 'other';
	}

	private failCallAttemptInPlace(channelId: string, attemptStartedAt: number): Promise<void> {
		return this.withEngine('action', (engine) =>
			engine.failAttemptInPlace({guildId: null, channelId}, attemptStartedAt, 'refused'),
		);
	}

	get module(): LoadedVoiceRuntime | null {
		return this.loaded;
	}

	get engine(): MediaEngine | null {
		return this.registeredEngine;
	}

	get connection(): VoiceRuntimeConnection {
		const engine = this.engine;
		if (engine === null) return NO_VOICE_CONNECTION;
		return engine.connectionContext;
	}

	get voiceEngineV2Model(): VoiceEngineV2Model | null {
		const engine = this.engine;
		return engine === null ? null : engine.voiceEngineV2Model;
	}

	get room(): Room | null {
		const engine = this.engine;
		return engine === null ? null : engine.room;
	}

	get guildId(): string | null {
		return this.connection.guildId;
	}

	get channelId(): string | null {
		return this.connection.channelId;
	}

	get connectionId(): string | null {
		return this.connection.connectionId;
	}

	get connected(): boolean {
		return this.connection.connected;
	}

	get connecting(): boolean {
		return this.connection.connecting;
	}

	get reconnecting(): boolean {
		return this.connection.reconnecting;
	}

	get inCall(): boolean {
		return this.connection.connected || this.connection.connecting || this.connection.reconnecting;
	}

	getMuteReason(voiceState: VoiceState | null): VoiceEngineV2AppVoiceMuteReason {
		return selectVoiceEngineV2AppMuteReason({
			voiceState,
			permissionMuted: isVoicePermissionMuteActive(voiceState, this.guildId, this.channelId),
			audio: getVoiceAudioControlsFromAppState(),
		});
	}

	get connectFailed(): boolean {
		return this.engine?.connectFailed === true;
	}

	get callSlot(): VoiceCallSlot {
		return this.slotState;
	}

	get directCallChannelId(): string | null {
		const slot = this.slotState;
		if (slot.phase === 'idle' || slot.phase === 'failed') return null;
		const target = slot.target ?? this.panelTargetState;
		return target !== null && target.guildId === null ? target.channelId : null;
	}

	isInDirectCall(channelId: string): boolean {
		return this.directCallChannelId === channelId;
	}

	get presentation(): VoicePresentation {
		return this.presentationClock.presentation;
	}

	get audibleInput(): VoiceAudibleInput {
		return this.audibleInputState;
	}

	isPresentedTarget(channelId: string): boolean {
		return this.presentationClock.isPresentedTarget(channelId);
	}

	rowStatus(channelId: string): VoiceChannelRowStatus {
		return this.presentationClock.rowStatus(channelId);
	}

	get panelTarget(): VoiceCallTarget | null {
		return this.panelTargetState;
	}

	get pendingSelfVoiceState(): PendingSelfVoiceState | null {
		return this.pendingSelfState;
	}

	get pendingSelfSupersededConnectionId(): string | null {
		return this.pendingSelfState === null ? null : this.pendingSelfSupersedes;
	}

	listPendingSelfVoiceState(attemptId: number, target: VoiceCallTarget): boolean {
		if (attemptId !== this.joinGeneration) return false;
		const supersedes = this.connectionId;
		runInAction(() => {
			this.pendingSelfSupersedes = supersedes;
			this.pendingSelfState = {
				channelId: target.channelId,
				guildId: target.guildId,
				attemptId,
				placeholderKey: SELF_VOICE_MEMBER_KEY,
			};
			this.reconcilePendingSelf(this.slotState);
		});
		if (this.pendingSelfState?.attemptId === attemptId) markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.SELF_LISTED);
		return true;
	}

	clearPendingSelfVoiceState(attemptId: number): boolean {
		if (this.pendingSelfState?.attemptId !== attemptId) return false;
		runInAction(() => this.dropPendingSelf());
		return true;
	}

	handleMainGatewayDisconnect(): void {
		if (this.pendingSelfState === null) return;
		runInAction(() => this.dropPendingSelf());
	}

	joinVoiceChannel(guildId: string | null, channelId: string, options: VoiceJoinOptions = {}): Promise<void> {
		if (!isFluxerVoiceSwitchOn()) VoiceCallLayout.reset();
		const at = options.inputTimeStamp ?? performance.now();
		const target = {guildId, channelId};
		if (isRepeatedJoinActivation(this.lastActivation, target, at)) return Promise.resolve();
		this.lastActivation = {target, at};
		return this.beginJoin(guildId, channelId, options, new Set());
	}

	releaseJoinNavigation(target: VoiceCallTarget): void {
		this.joinNavigation.releaseNow(target);
	}

	followServerMove(from: {guildId: string | null; channelId: string | null}, to: VoiceCallTarget): void {
		if (from.channelId === null || !isFluxerVoiceSwitchOn()) return;
		this.joinNavigation.replaceIfShowing({guildId: from.guildId, channelId: from.channelId}, to);
	}

	prewarmVoiceTarget(trigger: VoicePrewarmTrigger, guildId: string | null, channelId: string): void {
		if (!isFluxerVoiceSwitchOn()) return;
		const target = {guildId, channelId};
		const states = Object.values(this.getAllVoiceStatesInChannel(guildId ?? ME, channelId));
		this.voicePrewarm.warmTarget(target, states, Users.currentUserId);
		const guildFeatures = guildId === null ? null : (Guilds.getGuild(guildId)?.features ?? null);
		if (trigger === 'incomingRing' && !isWindowAttended()) {
			if (this.loaded === null) void this.load('prewarm');
			return;
		}
		this.prewarmVoiceChannel(guildId, channelId, guildFeatures);
		if (this.loaded === null) void this.load('prewarm');
	}

	warmJoinActivation(): void {
		if (!isFluxerVoiceSwitchOn()) return;
		this.voicePrewarm.warmOutputForActivation();
	}

	noteVoiceViewInSight(): void {
		if (!isFluxerVoiceSwitchOn()) return;
		const gate = {
			signedIn: Users.currentUserId !== null,
			voiceViewInSight: true,
			nativeEngine: fluxerVoiceNativeDesktopAvailable(window.electron ?? null),
		};
		if (!fluxerVoicePrewarmPolicy.shouldWarmAudioDevices(gate)) return;
		this.voicePrewarm.warmAudioDevices();
	}

	restoreVoiceSession(snapshot: VoiceSessionRestoreSnapshot, options: VoiceSessionRestoreOptions): Promise<void> {
		if (!isFluxerVoiceSwitchOn()) {
			return this.withEngine('session-restore', (engine) => engine.restoreVoiceSession(snapshot, options));
		}
		this.cancelPendingRestore();
		const restore: PendingRestore = {
			target: {guildId: snapshot.guildId, channelId: snapshot.channelId},
			staleConnectionId: null,
			abort: new AbortController(),
		};
		this.pendingRestore = restore;
		return resolveOwnStaleConnectionId(snapshot.connectionId)
			.then((staleConnectionId) => {
				restore.staleConnectionId = staleConnectionId;
				return this.waitForStaleConnection(restore);
			})
			.then((outcome) => {
				if (outcome === 'cancelled' || this.pendingRestore !== restore) return;
				return this.withEngine('session-restore', (engine) => {
					if (this.pendingRestore !== restore) return;
					this.pendingRestore = null;
					return engine.restoreVoiceSession(snapshot, {
						...options,
						ownStaleConnectionId: restore.staleConnectionId,
					});
				});
			})
			.finally(() => {
				if (this.pendingRestore === restore) this.pendingRestore = null;
			});
	}

	cancelPendingRestore(): void {
		const restore = this.pendingRestore;
		if (restore === null) return;
		this.pendingRestore = null;
		restore.abort.abort();
	}

	private waitForStaleConnection(restore: PendingRestore): Promise<StaleVoiceConnectionOutcome> {
		const {target, staleConnectionId: connectionId} = restore;
		if (connectionId === null) return Promise.resolve('absent');
		const holds = () =>
			this.getAllVoiceStatesInChannel(target.guildId ?? ME, target.channelId)[connectionId] !== undefined;
		return waitForStaleVoiceConnection({
			holds,
			release: () =>
				GatewaySessions.foregroundConnection.socket?.updateVoiceStateExplicit({
					guild_id: target.guildId,
					channel_id: null,
					self_mute: true,
					self_deaf: true,
					self_video: false,
					self_stream: false,
					viewer_stream_keys: [],
					connection_id: connectionId,
				}),
			observe: (onChange) => safeReaction(holds, onChange),
			setTimeout: (callback, delayMs) => setTimeout(callback, delayMs),
			clearTimeout: (handle) => clearTimeout(handle as ReturnType<typeof setTimeout>),
			signal: restore.abort.signal,
		});
	}

	private ownStaleConnectionIdsFor(target: VoiceCallTarget): Array<string> {
		if (!isFluxerVoiceSwitchOn()) return [];
		const restore = this.pendingRestore;
		const restored =
			restore !== null && isSameVoiceCallTarget(restore.target, target) ? restore.staleConnectionId : null;
		const engine = this.engine;
		if (engine !== null) return engine.ownStaleConnectionIds(target.guildId, target.channelId, restored);
		return restored === null ? [] : [restored];
	}

	private isRunningTarget(target: VoiceCallTarget): boolean {
		const slot = this.slotState;
		if (slot.phase === 'idle' || slot.phase === 'failed') return false;
		return isSameVoiceCallTarget(slot.target, target) || isSameVoiceCallTarget(this.panelTargetState, target);
	}

	private beginJoin(
		guildId: string | null,
		channelId: string,
		options: VoiceJoinOptions,
		answered: ReadonlySet<VoiceJoinPreflightStep>,
	): Promise<void> {
		if (this.isRunningTarget({guildId, channelId})) return Promise.resolve();
		const decision = runVoiceJoinPreflight({
			guildId,
			channelId,
			skipChannelGate: options.skipChannelGate === true,
			confirm: options.skipConfirm !== true && isFluxerVoiceSwitchOn(),
			confirmStageLeave: true,
			answered,
			ownStaleConnectionIds: this.ownStaleConnectionIdsFor({guildId, channelId}),
			voiceStates: {
				inChannel: (stateGuildId, stateChannelId) => this.getAllVoiceStatesInChannel(stateGuildId, stateChannelId),
				connectionId: this.connectionId,
			},
			onAnswered: (next, acceptedAt) =>
				void this.beginJoin(guildId, channelId, {...options, inputTimeStamp: acceptedAt}, next),
			onCancelled: () => {
				if (guildId === null) this.callRingback.dropPending(channelId);
			},
		});
		if (decision.type === 'refused') {
			if (guildId === null) this.callRingback.dropPending(channelId);
			if (decision.unavailableChannelId !== null) this.clearUnavailableTarget(decision.unavailableChannelId);
			return Promise.resolve();
		}
		if (decision.type === 'prompted') return Promise.resolve();
		const target = {guildId: decision.guildId, channelId};
		if (this.isRunningTarget(target)) return Promise.resolve();
		const attemptStartedAt = options.inputTimeStamp ?? performance.now();
		const slot = this.slotState;
		if (slot.phase !== 'idle' && slot.phase !== 'failed' && !isSameVoiceCallTarget(slot.target, target)) {
			this.engine?.replaceRunningAttempt();
		}
		this.cancelPendingRestore();
		if (isFluxerVoiceSwitchOn()) this.voicePrewarm.preloadViews();
		const join = this.holdPanelTarget(target, attemptStartedAt, () =>
			this.withEngine('join', (engine) =>
				engine.connectToVoiceChannel(decision.guildId, channelId, {
					preflighted: true,
					skipChannelGate: options.skipChannelGate,
					initialViewerStreamKeys: options.initialViewerStreamKeys,
					attemptStartedAt,
				}),
			),
		);
		if (this.voicePrewarm.wasWarmed(target)) voiceConnectTimeline.mark(VoiceUiTimelineMark.PREWARM);
		if (options.navigate === true && isFluxerVoiceSwitchOn()) {
			this.joinNavigation.hold(target, attemptStartedAt);
		} else {
			this.joinNavigation.cancel();
		}
		return join;
	}

	private clearUnavailableTarget(channelId: string): void {
		const engine = this.engine;
		if (engine !== null) {
			engine.clearUnavailableVoiceTarget(channelId, 'preflight');
			return;
		}
		VoiceSessionRestore.clearSnapshotForChannel(channelId);
	}

	leaveVoiceChannel(): Promise<void> {
		const engine = this.engine;
		if (engine !== null) return engine.disconnectFromVoiceChannel('user');
		return this.withEngine('action', (loaded) => loaded.disconnectFromVoiceChannel('user'));
	}

	noteSelfLeave(): void {
		if (isFluxerVoiceSwitchOn()) this.callSounds.leave(this.slotState.attemptId);
	}

	retryFailedVoiceConnection(): Promise<void> {
		const slot = this.callSlot;
		const engine = this.engine;
		if (slot.phase !== 'failed' || slot.target === null || engine === null) return Promise.resolve();
		const attemptStartedAt = performance.now();
		return this.holdPanelTarget(slot.target, attemptStartedAt, () =>
			engine.retryFailedVoiceConnection(attemptStartedAt),
		);
	}

	get participants(): Readonly<Record<string, LivekitParticipantSnapshot>> {
		const engine = this.engine;
		return engine === null ? NO_PARTICIPANTS : engine.participants;
	}

	getParticipantByUserIdAndConnectionId(
		userId: string,
		connectionId: string | null,
	): LivekitParticipantSnapshot | undefined {
		const engine = this.engine;
		if (engine === null) return undefined;
		return engine.getParticipantByUserIdAndConnectionId(userId, connectionId);
	}

	get connectionVoiceStates(): Readonly<Record<string, NormalizedVoiceState>> {
		return voiceStates.getConnectionVoiceStates();
	}

	getCurrentUserVoiceState(guildId?: string | null): NormalizedVoiceState | null {
		return voiceStates.getCurrentUserVoiceState(guildId, Users.getCurrentUser()?.id, this.connectionId);
	}

	getVoiceState(guildId: string | null, userId?: string): NormalizedVoiceState | null {
		const currentUserId = Users.getCurrentUser()?.id;
		const connectionId = !userId || userId === currentUserId ? this.connectionId : null;
		return voiceStates.getVoiceState(guildId, userId, currentUserId, connectionId);
	}

	getVoiceStateByConnectionId(connectionId: string): NormalizedVoiceState | null {
		return voiceStates.getVoiceStateByConnectionId(connectionId);
	}

	isVoiceConnectionIgnored(connectionId: string | null | undefined): boolean {
		return voiceStates.isConnectionIgnored(connectionId);
	}

	getAllVoiceStatesInChannel(guildId: string, channelId: string): Readonly<Record<string, NormalizedVoiceState>> {
		return voiceStates.getAllVoiceStatesInChannel(guildId, channelId);
	}

	getAllVoiceStatesInGuild(
		guildId: string,
	): Readonly<Record<string, Readonly<Record<string, NormalizedVoiceState>>>> | undefined {
		return voiceStates.getAllVoiceStatesInGuild(guildId);
	}

	getAllVoiceStates(): Readonly<
		Record<string, Readonly<Record<string, Readonly<Record<string, NormalizedVoiceState>>>>>
	> {
		return voiceStates.getAllVoiceStates();
	}

	load(reason: VoiceRuntimeLoadReason): Promise<LoadedVoiceRuntime> {
		if (this.loaded !== null) return Promise.resolve(this.loaded);
		if (this.loading !== null) return this.loading;
		logger.debug('Loading the voice runtime', {reason});
		this.cancelIdleLoad();
		const loading = loadLazyModule(
			() => import(/* webpackChunkName: "voice-runtime" */ '@app/features/voice/engine/VoiceRuntimeModule'),
		).then(
			(loaded) => {
				if (this.loading !== loading) return loaded;
				this.loading = null;
				runInAction(() => {
					this.loaded = loaded;
				});
				installDesktopVoiceLease(() => loaded.MediaEngine.disconnectFromVoiceChannel('user'));
				this.emitChange();
				return loaded;
			},
			(error: unknown) => {
				if (this.loading === loading) this.loading = null;
				logger.error('Failed to load the voice runtime', {reason, error});
				throw error;
			},
		);
		this.loading = loading;
		return loading;
	}

	registerEngine(engine: MediaEngine): void {
		if (this.registeredEngine === engine) return;
		if (this.registeredEngine !== null)
			throw new Error('A second media engine tried to register with the voice runtime');
		runInAction(() => {
			this.registeredEngine = engine;
		});
		this.disposers.push(
			engine.subscribe(() => {
				this.refreshCallSlot();
				this.syncPanelTarget();
				this.emitChange();
			}),
			safeReaction(
				() => [
					LocalVoiceState.getSelfMute(),
					LocalVoiceState.getSelfDeaf(),
					MediaPermission.isMicrophoneExplicitlyDenied(),
					computeChannelE2EEStatus(this.guildId, this.channelId),
				],
				() => this.refreshCallSlot(),
				{equals: compareStructural},
			),
		);
		this.refreshCallSlot();
		this.syncPanelTarget();
		this.emitChange();
		this.prewarmWhenReady();
		if (this.loaded === null) void this.load('engine-created');
	}

	async withEngine<T>(reason: VoiceRuntimeLoadReason, run: (engine: MediaEngine) => T | Promise<T>): Promise<T> {
		if (reason === 'join') voiceConnectTimeline.begin();
		const loaded = await this.load(reason);
		if (reason === 'join') voiceConnectTimeline.mark(VoiceConnectStep.RUNTIME_READY);
		return run(loaded.MediaEngine);
	}

	prewarmVoiceChannel(guildId: string | null, channelId: string, guildFeatures: ReadonlySet<string> | null): void {
		const states = Object.values(this.getAllVoiceStatesInChannel(guildId ?? ME, channelId));
		const guildEnrolled = guildFeatures?.has(GuildFeatures.FLUXER_VOICE) === true;
		if (!fluxerVoicePrewarmPolicy.shouldPrewarm({guildEnrolled, voiceStates: states})) return;
		this.load('prewarm').then(
			(loaded) => loaded.prewarmFluxerVoiceClient(),
			(error: unknown) => logger.debug('Voice runtime prewarm load failed', {error}),
		);
	}

	noteFluxerVoiceGrant(nativeDesktop: boolean): void {
		this.loaded?.noteFluxerVoiceClientGrant(nativeDesktop);
	}

	noteChannelContentRendered(): void {
		const state = this.idleLoad;
		if (state.kind === 'waiting-for-ready') {
			this.idleLoad = {kind: 'waiting-for-ready', channelRendered: true};
			return;
		}
		if (state.kind !== 'waiting-for-channel') return;
		window.clearTimeout(state.timer);
		this.scheduleIdleLoad();
	}

	handleGatewayReady(guilds: Array<GuildReadyData>): void {
		routeVoiceGatewayReady(this.engine, voiceStates, guilds);
		CallInitiator.retainOnly(this.directCallChannelId);
		this.prewarmWhenReady();
		if (this.loaded !== null) return;
		if (this.hasCurrentUserVoiceState()) {
			void this.load('current-user-voice-state');
			return;
		}
		const restore = VoiceSessionRestore.getSnapshotForUser(Users.currentUserId);
		if (restore !== null) {
			void this.load('session-restore');
			runWhenIdle(() => this.prewarmVoiceTarget('sessionRestore', restore.guildId, restore.channelId));
			return;
		}
		if (this.idleLoad.kind !== 'waiting-for-ready') return;
		if (this.idleLoad.channelRendered) {
			this.scheduleIdleLoad();
			return;
		}
		this.idleLoad = {
			kind: 'waiting-for-channel',
			timer: window.setTimeout(() => this.scheduleIdleLoad(), CHANNEL_RENDER_WAIT_MS),
		};
	}

	handleGuildCreate(guild: GuildReadyData): void {
		const engine = this.engine;
		if (engine !== null) {
			engine.handleGuildCreate(guild);
			return;
		}
		voiceStates.handleGuildCreate(guild);
		this.loadForCurrentUserVoiceStates(guild.voice_states);
	}

	handleGuildDelete(guildId: string, unavailable: boolean): void {
		const engine = this.engine;
		if (engine !== null) {
			engine.handleGuildDelete(guildId, unavailable);
			return;
		}
		voiceStates.handleGuildDelete(guildId);
	}

	handleChannelDelete(channelId: string): void {
		const engine = this.engine;
		if (engine !== null) {
			engine.handleChannelDelete(channelId);
			return;
		}
		VoiceSessionRestore.clearSnapshotForChannel(channelId);
		voiceStates.handleChannelDelete(channelId);
	}

	handlePassiveVoiceStates(guildId: string, passiveVoiceStates: Array<VoiceState>): void {
		const engine = this.engine;
		if (engine !== null) {
			engine.handlePassiveVoiceStates(guildId, passiveVoiceStates);
			return;
		}
		for (const voiceState of passiveVoiceStates) {
			voiceStates.handleGatewayVoiceStateUpdate(guildId, {...voiceState, guild_id: voiceState.guild_id ?? guildId});
		}
		this.loadForCurrentUserVoiceStates(passiveVoiceStates);
	}

	handleGatewayVoiceStateUpdate(guildId: string | null, voiceState: VoiceState): void {
		const engine = this.engine;
		if (engine !== null) {
			engine.handleGatewayVoiceStateUpdate(guildId, voiceState);
			return;
		}
		voiceStates.handleGatewayVoiceStateUpdate(guildId, voiceState);
		this.loadForCurrentUserVoiceStates([voiceState]);
	}

	handleCallVoiceStates(channelId: string, callVoiceStates: ReadonlyArray<VoiceState>): void {
		const localConnectionId = this.connectionId;
		const known = voiceStates.getAllVoiceStatesInChannel(ME, channelId);
		const listed = new Set(callVoiceStates.map((voiceState) => voiceState.connection_id));
		for (const [connectionId, voiceState] of Object.entries(known)) {
			if (connectionId === localConnectionId || listed.has(connectionId)) continue;
			this.handleGatewayVoiceStateUpdate(null, {...voiceState, channel_id: null});
		}
		for (const voiceState of callVoiceStates) {
			if (!voiceState.connection_id || voiceState.connection_id === localConnectionId) continue;
			if (voiceState.channel_id !== channelId) continue;
			const current = known[voiceState.connection_id];
			if (current && (voiceState.version ?? 0) <= (current.version ?? 0)) continue;
			this.handleGatewayVoiceStateUpdate(null, voiceState);
		}
	}

	handleStageVoiceStatesSync(guildId: string, channelId: string, syncedStates: ReadonlyArray<VoiceState>): void {
		const currentUserId = Users.getCurrentUser()?.id;
		const known = voiceStates.getAllVoiceStatesInChannel(guildId, channelId);
		const listed = new Set(syncedStates.map((voiceState) => voiceState.connection_id));
		for (const [connectionId, voiceState] of Object.entries(known)) {
			if (voiceState.user_id === currentUserId || listed.has(connectionId)) continue;
			this.handleGatewayVoiceStateUpdate(guildId, {...voiceState, channel_id: null});
		}
		for (const voiceState of syncedStates) {
			if (!voiceState.connection_id || voiceState.user_id === currentUserId) continue;
			if (voiceState.channel_id !== channelId) continue;
			const current = known[voiceState.connection_id];
			if (current && (voiceState.version ?? 0) < (current.version ?? 0)) continue;
			this.handleGatewayVoiceStateUpdate(guildId, {...voiceState, guild_id: voiceState.guild_id ?? guildId});
		}
	}

	handleGatewayError(error: GatewayErrorData): void {
		const engine = this.engine;
		if (engine === null) {
			logger.debug('Ignoring a gateway error while the voice runtime is not loaded', {code: error.code});
			return;
		}
		engine.handleGatewayError(error);
	}

	handleCallRing(channelId: string): void {
		this.prewarmVoiceTarget('incomingRing', null, channelId);
		if (this.loaded !== null) return;
		void this.load('call-ring');
	}

	cleanup(): void {
		this.handleMainGatewayDisconnect();
		const engine = this.engine;
		if (engine !== null) {
			engine.cleanup();
			return;
		}
		voiceStates.clearAllVoiceStates();
	}

	private hasCurrentUserVoiceState(): boolean {
		const userId = Users.currentUserId;
		if (userId === null) return false;
		return voiceStates.getCurrentUserVoiceState(undefined, userId, null) !== null;
	}

	private loadForCurrentUserVoiceStates(candidates: ReadonlyArray<VoiceState> | undefined): void {
		if (this.loaded !== null || candidates === undefined) return;
		const userId = Users.currentUserId;
		if (userId === null) return;
		if (candidates.some((voiceState) => voiceState.user_id === userId && voiceState.channel_id != null)) {
			void this.load('current-user-voice-state');
		}
	}

	dispose(): void {
		for (const dispose of this.disposers.splice(0)) dispose();
		this.cancelPendingRestore();
		this.joinNavigation.cancel();
		this.detachTruthRoom();
		this.stopMediaLiveness();
		this.mediaWatch.dispose();
		this.presentationClock.dispose();
		this.callSounds.dispose();
		this.callRingback.dispose();
		this.audibleLatch.reset();
		this.pendingJoin = null;
		OwnCameraHandoff.release('leave');
		runInAction(() => this.dropPendingSelf());
	}

	private refreshCallSlot(): void {
		const engine = this.engine;
		const now = performance.now();
		const room = this.room;
		const connectingRoom = room === null && engine !== null ? engine.connectingRoom : null;
		this.attachTruthRoom(room ?? connectingRoom);
		const audio = getEffectiveAudioState();
		this.mediaWatch.setDeafened(audio.effectiveDeaf);
		const input = this.resolveAudibleInput(room, connectingRoom, audio.effectiveMute);
		const audible = this.audibleLatch.observe(input);
		const engineSlot =
			engine === null
				? IDLE_VOICE_CALL_SLOT
				: selectVoiceCallSlot(
						{
							...engine.voiceCallSignals,
							audible,
							mediaSessionId: input.mediaSessionId,
							mediaStalledSince: this.mediaWatch.stalledSince,
						},
						this.slotState,
						now,
					);
		const slot = this.overlayPendingJoin(engineSlot, now);
		const latchedInput = {...input, latched: this.audibleLatch.isLatched(input.mediaSessionId)};
		runInAction(() => {
			this.audibleInputState = latchedInput;
			this.slotState = slot;
			this.reconcilePendingSelf(slot);
		});
		if (engine !== null) {
			engine.observeAudibleDeadline(
				engineSlot.attemptId,
				room,
				latchedInput,
				room !== null && fluxerVoicePrivacy(room) !== null,
			);
		}
		this.presentationClock.update(slot);
		if (isFluxerVoiceSwitchOn()) this.callSounds.observe(slot);
		this.syncMediaLiveness(slot);
		this.syncJoinNavigation(slot);
		OwnCameraHandoff.observeCall({phase: slot.phase, target: slot.target});
	}

	private syncJoinNavigation(slot: VoiceCallSlot): void {
		this.joinNavigation.cancelUnless(slot.phase === 'idle' ? null : slot.target);
		if (slot.phase === 'audible') this.joinNavigation.noteAudible(slot.attemptStartedAt);
	}

	private pendingSelfConfirmationStates(): Readonly<Record<string, NormalizedVoiceState>> | null {
		const pending = this.pendingSelfState;
		if (pending === null) return null;
		return voiceStates.getAllVoiceStatesInChannel(pending.guildId ?? ME, pending.channelId);
	}

	private reconcilePendingSelf(slot: VoiceCallSlot): void {
		const pending = this.pendingSelfState;
		if (pending === null) return;
		if (slot.phase === 'idle' || slot.phase === 'failed') {
			this.dropPendingSelf();
			return;
		}
		if (slot.target !== null && slot.target.channelId !== pending.channelId) {
			this.dropPendingSelf();
			return;
		}
		const connectionId = this.connectionId;
		if (connectionId === null) return;
		const confirmed = this.pendingSelfConfirmationStates()?.[connectionId];
		if (confirmed === undefined || confirmed.user_id !== Users.currentUserId) return;
		this.dropPendingSelf();
		markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.SELF_CONFIRMED);
	}

	private dropPendingSelf(): void {
		this.pendingSelfState = null;
		this.pendingSelfSupersedes = null;
	}

	private overlayPendingJoin(slot: VoiceCallSlot, now: number): VoiceCallSlot {
		const pending = this.pendingJoin;
		if (pending === null) return slot;
		if (slot.phase !== 'idle' && slot.attemptStartedAt === pending.startedAt) return slot;
		if (slot.phase !== 'idle' && slot.phase !== 'failed' && isSameVoiceCallTarget(slot.target, pending.target))
			return slot;
		const leavingCall = slot.phase !== 'idle' && slot.phase !== 'failed' && slot.phase !== 'connecting';
		const phase = leavingCall ? 'moving' : 'connecting';
		const previous = this.slotState;
		const samePending =
			previous.phase === phase &&
			previous.attemptStartedAt === pending.startedAt &&
			isSameVoiceCallTarget(previous.target, pending.target);
		return {
			...IDLE_VOICE_CALL_SLOT,
			phase,
			target: pending.target,
			attemptId: slot.attemptId,
			attemptStartedAt: pending.startedAt,
			phaseSince: samePending ? previous.phaseSince : now,
		};
	}

	private resolveAudibleInput(
		room: Room | null,
		connectingRoom: Room | null,
		effectiveMute: boolean,
	): VoiceAudibleInput {
		const engine = this.engine;
		if (engine === null) return NOT_AUDIBLE_INPUT;
		if (room === null) return connectingAudibleInput(isFluxerVoiceRoomMediaConnecting(connectingRoom));
		const mediaSessionId = mediaSessionIdFor(room);
		return {
			mediaSessionId,
			latched: this.audibleLatch.isLatched(mediaSessionId),
			transportUp: engine.connected,
			mediaConnecting: isFluxerVoiceRoomMediaConnecting(room),
			receive: this.resolveReceiveReadiness(room),
			rosterOnlySelf: room.remoteParticipants.size === 0,
			sending: !effectiveMute,
			microphone: this.resolveMicrophoneReadiness(room),
		};
	}

	private resolveReceiveReadiness(room: Room): VoiceReceiveReadiness {
		const privacy = fluxerVoicePrivacy(room);
		if (privacy !== null) return privacy.snapshot.keyed ? 'keyed' : 'pending';
		const guildId = this.guildId;
		const channelId = this.channelId;
		if (channelId === null) return 'pending';
		const status = computeChannelE2EEStatus(guildId, channelId);
		if (status === 'broken') return 'unavailable';
		if (status === 'encrypted' && room.isE2EEEnabled) return 'keyed';
		return 'off';
	}

	private resolveMicrophoneReadiness(room: Room): VoiceMicrophoneReadiness {
		if (room.localParticipant?.getTrackPublication(MICROPHONE_SOURCE)?.track !== undefined) return 'published';
		const latched = this.engine?.isMicrophoneFailureLatched() === true;
		if (latched || MediaPermission.isMicrophoneExplicitlyDenied()) return 'denied';
		return 'pending';
	}

	private attachTruthRoom(room: Room | null): void {
		if (this.truthRoom === room) return;
		this.detachTruthRoom();
		this.truthRoom = room;
		if (room === null) return;
		const refresh = () => this.refreshCallSlot();
		for (const event of ROOM_TRUTH_EVENTS) {
			room.on(event as RoomEvent.Connected, refresh);
			this.truthRoomDisposers.push(() => room.off(event as RoomEvent.Connected, refresh));
		}
		const privacy = fluxerVoicePrivacy(room);
		if (privacy !== null) this.truthRoomDisposers.push(privacy.subscribe(refresh));
		this.truthRoomDisposers.push(safeReaction(() => isFluxerVoiceRoomMediaConnecting(room), refresh));
	}

	private detachTruthRoom(): void {
		for (const dispose of this.truthRoomDisposers.splice(0)) dispose();
		this.truthRoom = null;
	}

	private syncMediaLiveness(slot: VoiceCallSlot): void {
		if (isFluxerVoiceSwitchOn() && this.engine !== null && this.mediaWatch.isWatched(slot)) {
			if (this.livenessTimer === null) {
				this.livenessTimer = setInterval(() => this.sampleMediaLiveness(), MEDIA_LIVENESS_POLL_MS);
			}
			return;
		}
		this.stopMediaLiveness();
	}

	private stopMediaLiveness(): void {
		if (this.livenessTimer !== null) clearInterval(this.livenessTimer);
		this.livenessTimer = null;
		this.mediaWatch.stop();
	}

	private *remoteMicrophones(room: Room): Iterable<VoiceRemoteMicrophoneState> {
		for (const participant of Object.values(this.participants)) {
			if (participant.isLocal) continue;
			const publication = room.remoteParticipants.get(participant.identity)?.getTrackPublication(MICROPHONE_SOURCE);
			if (publication === undefined) continue;
			yield {
				speaking: participant.isSpeaking,
				subscribed: publication.isSubscribed,
				enabled: publication.isEnabled,
				muted: publication.isMuted,
			};
		}
	}

	private sampleMediaLiveness(): void {
		if (this.mediaWatch.setDeafened(getEffectiveAudioState().effectiveDeaf)) {
			this.refreshCallSlot();
			return;
		}
		const room = this.room;
		const engine = this.engine;
		const outcome = this.mediaWatch.tick({
			at: performance.now(),
			slot: this.slotState,
			transportReconnecting: engine?.voiceCallSignals.reconnecting === true,
			sample: room === null ? null : (engine?.mediaLivenessSample() ?? null),
			remoteMicrophones: room === null ? [] : this.remoteMicrophones(room),
		});
		if (outcome.rejoin && engine !== null && room !== null) {
			logger.warn('Voice media stalled, rejoining', {silentSpeakers: this.silentSpeakers(room)});
			engine.rejoinStalledMedia();
		}
		this.recoverPlayout(outcome.playout);
		if (outcome.stalledChanged) this.refreshCallSlot();
	}

	private silentSpeakers(room: Room): number {
		let count = 0;
		for (const microphone of this.remoteMicrophones(room)) {
			if (microphone.speaking && microphone.subscribed && microphone.enabled && !microphone.muted) count += 1;
		}
		return count;
	}

	private recoverPlayout(cause: VoicePlayoutStallCause | null): void {
		const engine = this.engine;
		if (cause === null || engine === null || engine.room === null || !isFluxerVoiceSwitchOn()) return;
		logger.warn('Voice playout stalled, reopening the output device', {cause});
		showVoicePlayoutStalled();
		engine.reopenOutputDevice();
	}

	private recordTimelineMarks(presentation: VoicePresentation): void {
		if (presentation.phase === 'idle') return;
		if (this.marks.attemptStartedAt !== presentation.attemptStartedAt) {
			this.marks = {
				attemptStartedAt: presentation.attemptStartedAt,
				connectingShown: false,
				audible: false,
				revealed: false,
			};
		}
		if (!this.marks.connectingShown && presentation.showConnecting) {
			this.marks.connectingShown = true;
			markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.CONNECTING_SHOWN);
		}
		if (!this.marks.audible && presentation.phase === 'audible') {
			this.marks.audible = true;
			markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.AUDIBLE);
		}
		if (!this.marks.revealed && presentation.revealed) {
			this.marks.revealed = true;
			markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.REVEALED);
		}
	}

	private holdPanelTarget(target: VoiceCallTarget, startedAt: number, run: () => Promise<void>): Promise<void> {
		const generation = ++this.joinGeneration;
		this.joinInFlight = generation;
		this.pendingJoin = {target, startedAt};
		const targetChanged = this.setPanelTarget(target);
		this.refreshCallSlot();
		if (!isFluxerVoiceSwitchOn() || this.joinExpectsFluxerVoiceRoom(target)) runInAction(() => this.dropPendingSelf());
		else this.listPendingSelfVoiceState(generation, target);
		if (targetChanged) this.emitChange();
		return run().finally(() => {
			if (this.joinInFlight !== generation) return;
			this.joinInFlight = null;
			this.pendingJoin = null;
			this.refreshCallSlot();
			if (this.syncPanelTarget()) this.emitChange();
		});
	}

	private joinExpectsFluxerVoiceRoom(target: VoiceCallTarget): boolean {
		if (!fluxerVoiceJoinGate().ok) return false;
		const states = Object.values(voiceStates.getAllVoiceStatesInChannel(target.guildId ?? ME, target.channelId));
		return states.every((state) => state.fluxer_voice === true);
	}

	private syncPanelTarget(): boolean {
		if (this.joinInFlight !== null) return false;
		const slot = this.callSlot;
		if (slot.target !== null) return this.setPanelTarget(slot.target);
		if (slot.phase === 'moving') return false;
		return this.setPanelTarget(null);
	}

	private setPanelTarget(target: VoiceCallTarget | null): boolean {
		if (isSameVoiceCallTarget(this.panelTargetState, target)) return false;
		runInAction(() => {
			this.panelTargetState = target;
		});
		return true;
	}

	private scheduleIdleLoad(): void {
		if (this.loaded !== null || this.loading !== null) return;
		if (this.idleLoad.kind === 'waiting-for-idle' || this.idleLoad.kind === 'done') return;
		this.idleLoad = {
			kind: 'waiting-for-idle',
			cancel: runWhenIdle(() => {
				this.idleLoad = {kind: 'done'};
				void this.load('idle');
				if (isFluxerVoiceSwitchOn()) this.voicePrewarm.preloadViews();
			}),
		};
	}

	private cancelIdleLoad(): void {
		const state = this.idleLoad;
		if (state.kind === 'waiting-for-channel') window.clearTimeout(state.timer);
		if (state.kind === 'waiting-for-idle') state.cancel();
		this.idleLoad = {kind: 'done'};
	}

	private prewarmWhenReady(): void {
		const engine = this.engine;
		if (engine === null || this.prewarmed || Users.currentUserId === null) return;
		this.prewarmed = true;
		runWhenIdle(() => engine.prewarmInBackground('startup'));
	}
}

const instance = new VoiceRuntime();

export function useVoiceRuntimeVersion(): number {
	return useStoreVersion(instance);
}

export default instance;
