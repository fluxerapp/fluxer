// SPDX-License-Identifier: AGPL-3.0-or-later

import assert from 'node:assert/strict';
import Accounts from '@app/features/auth/state/Accounts';
import Authentication from '@app/features/auth/state/Authentication';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {
	noteConnectedCallCaptureEngine,
	setConfirmedCallRoomEngine,
	setFluxerVoiceCaptureActive,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {
	createFluxerVoiceRoom,
	type FluxerVoiceRoomStage,
	type FluxerVoiceRoomTarget,
	fluxerVoiceCaptureTargetOptions,
	voiceRoomEngine,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
import {
	claimFluxerVoiceRoomNoiseState,
	FluxerVoiceAppFailure,
	fluxerVoiceRoomEndNotice,
	fluxerVoiceRoomStageRole,
	holdFluxerVoiceRoomPlayout,
	releaseFluxerVoiceRoomEngine,
	selectFluxerVoiceEngineRefusal,
	VoiceRoomEngine,
	voiceServerUpdateEngine,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {checkFluxerVoiceServer} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceServerCheck';
import {
	createVoiceMeshRoom,
	holdVoiceMeshConversion,
	isVoiceMeshRoom,
} from '@app/features/voice/engine/mesh/VoiceMeshRoom';
import {Store} from '@app/features/voice/engine/Store';
import type {VoiceAudibleInput} from '@app/features/voice/engine/VoiceAudible';
import {VoiceAudibleDeadline} from '@app/features/voice/engine/VoiceAudibleDeadline';
import {VoiceCallPriorityHold} from '@app/features/voice/engine/VoiceCallPower';
import {sendVoiceStateDisconnect} from '@app/features/voice/engine/VoiceChannelConnector';
import {
	createVoiceConnectionSnapshot,
	getVoiceConnectionFailedTarget,
	holdsConnectingVoiceServerGrant,
	isLiveVoiceConnectionAttempt,
	isVoiceConnectionFailed,
	isVoiceConnectionInChannelMove,
	settleVoiceConnectionServerUpdateDecision,
	transitionVoiceConnectionSnapshot,
	type VoiceConnectionEvent,
	type VoiceConnectionFailureReason,
	type VoiceConnectionInPlaceFailure,
	type VoiceConnectionLocalDisconnectReason,
	type VoiceConnectionReconnectKind,
	type VoiceConnectionRejoinTarget,
	type VoiceConnectionSettledServerUpdateDecision,
	type VoiceConnectionSnapshot,
} from '@app/features/voice/engine/VoiceConnectionStateMachine';
import {VoiceConnectionThrottle} from '@app/features/voice/engine/VoiceConnectionThrottle';
import {
	createE2EEKeyProvider,
	createE2EEWorker,
	ownE2EEWorker,
	releaseE2EEWorker,
} from '@app/features/voice/engine/VoiceE2EEKeyProvider';
import {voiceInputContexts} from '@app/features/voice/engine/VoiceInputAudioContext';
import {
	getSharedVoiceAudioContext,
	ownSharedVoiceAudioContext,
	releaseSharedVoiceAudioContext,
} from '@app/features/voice/engine/VoiceSharedAudioContext';
import {
	releaseCaptureWithRepublishedTrack,
	selectLocalMediaPublicationsForConnectionRepublish,
} from '@app/features/voice/engine/VoiceTrackPublicationUtils';
import {
	assertDisconnectReason,
	assertNonEmptyString,
	assertOptionalNonEmptyString,
	assertVoiceServerUpdateShape,
	hasAnyTerminalTransport,
	isReadyToRepublishTrack,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppAdapterAssertions';
import {VoiceEngineV2AppReconnectPolicy} from '@app/features/voice/engine/v2/VoiceEngineV2AppReconnectPolicy';
import {
	type VoiceRoomAttempt,
	VoiceRoomAttempts,
	type VoiceRoomSupersession,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppRoomAttempts';
import voiceEngineV2AppVoiceStateAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import {AUDIBLE_DEADLINE_MS} from '@app/features/voice/presentation/VoicePresentationTimings';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import VoiceRegionTeleport from '@app/features/voice/state/VoiceRegionTeleport';
import {
	findVideoPublishCodecPolicyViolation,
	getRoomVideoPublishDefaults,
} from '@app/features/voice/utils/CodecCapabilityDetector';
import {getH264HardwareProfilesSync} from '@app/features/voice/utils/GpuEncoderCapabilities';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {
	clearScreenShareDecodeFailures,
	getVideoDecoderExclusionsSync,
	loadVideoDecoderExclusions,
} from '@app/features/voice/utils/VideoDecoderCapabilities';
import {getScreenShareBitrateCeilingBps} from '@app/features/voice/utils/VideoQualityEntitlement';
import {buildVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {
	FluxerVoiceStageListenerSwitch,
	type FluxerVoiceStagePromotion,
	type FluxerVoiceStageRole,
	FluxerVoiceStageSwitchEnd,
	fluxerVoicePrewarmPolicy,
	fluxerVoiceStageJoin,
	fluxerVoiceStageRoleOf,
	isFluxerVoiceStageListenerSwitch,
	VoiceConnectStep,
	voiceConnectTimeline,
} from '@fluxer/voice_client/support';
import type {
	ExternalE2EEKeyProvider,
	LocalTrack,
	Room,
	RoomConnectOptions,
	RoomOptions,
	TrackPublishOptions,
} from 'livekit-client';
import {Room as LiveKitRoom, RoomEvent, Track} from 'livekit-client';
import {makeObservable, observableRef} from 'mobx';
import type {Subscription} from 'rxjs';
import {timer} from 'rxjs';

const logger = new Logger('VoiceEngineV2AppConnectionHostAdapter');
const voiceCallPriorityHold = new VoiceCallPriorityHold(getElectronAPI);
const fluxerVoiceLogger = new Logger('FluxerVoice');
const VOICE_SERVER_TIMEOUT_MS = 5000;
const HELD_STAGE_JOIN_TIMEOUT_MS = 65_000;
const LOST_VOICE_SERVER_TIMEOUT_MS = 30_000;
const QUEUED_JOIN_MAX_RETRY_MS = 30_000;
const QUEUED_JOIN_MIN_JITTER_MS = 250;
const QUEUED_JOIN_MAX_RETRIES = 30;

export type VoiceAudibleTimeoutHandler = (attemptId: number, guildId: string | null, channelId: string) => void;
const VIDEO_DECODER_EXCLUSION_TIMEOUT_MS = 500;

export interface VoiceServerUpdateData {
	token: string;
	endpoint: string;
	connection_id: string;
	guild_id?: string;
	channel_id?: string;
	e2ee_key?: string | null;
	ice_servers?: Array<Pick<RTCIceServer, 'urls'>>;
	room?: string | null;
	fluxer_voice?: boolean;
	region_id?: string;
	native_desktop?: boolean;
	media_transport?: unknown;
}

interface VoiceConnectionState {
	room: Room | null;
	guildId: string | null;
	channelId: string | null;
	connecting: boolean;
	connected: boolean;
	reconnecting: boolean;
	voiceServerEndpoint: string | null;
	connectionId: string | null;
}

interface RegionHotSwapState {
	pendingRoom: Room | null;
	previousRoom: Room | null;
	inProgress: boolean;
}

type HotSwapQueuedOperation = () => void | Promise<void>;
type VoiceConnectFailureHandler = (
	guildId: string | null,
	channelId: string,
	connectionId: string | null,
	attemptId: number,
	error: unknown,
) => void | Promise<void>;
export interface FluxerVoiceHandlers {
	onFailed: (failure: FluxerVoiceAppFailure, guildId: string | null, channelId: string) => void;
	rejoinTarget: () => VoiceConnectionRejoinTarget | null;
	onRejoinRequested: (room: Room, guildId: string | null, channelId: string) => void;
	microphoneOpening: (channelId: string) => boolean;
	microphoneFault: (failing: boolean) => void;
	stagePromoted: (room: Room, channelId: string, promotion: FluxerVoiceStagePromotion) => void;
	stageDemoted: (room: Room, channelId: string) => void;
}

const initialConnectionState: VoiceConnectionState = {
	room: null,
	guildId: null,
	channelId: null,
	connecting: false,
	connected: false,
	reconnecting: false,
	voiceServerEndpoint: null,
	connectionId: null,
};
const initialHotSwapState: RegionHotSwapState = {
	pendingRoom: null,
	previousRoom: null,
	inProgress: false,
};
const REGION_HOT_SWAP_TIMEOUT_MS = 10000;
const GRANTED_CONNECTION_IDS_MAX = 64;

function fluxerVoiceOwnStageRole(connectionId: string): FluxerVoiceStageRole {
	return fluxerVoiceStageRoleOf(voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId) ?? null);
}

function fluxerVoiceRoomStage(
	channelId: string,
	raw: VoiceServerUpdateData,
	handlers: Pick<FluxerVoiceHandlers, 'stagePromoted' | 'stageDemoted'> | undefined,
): FluxerVoiceRoomStage | null {
	const connectionId = raw.connection_id;
	const join = fluxerVoiceStageJoin(isStageChannelId(channelId), fluxerVoiceOwnStageRole(connectionId));
	if (join === null) return null;
	return {
		join,
		ownVoiceState: () => voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId),
		promoted: (room, promotion) => handlers?.stagePromoted(room, channelId, promotion),
		demoted: (room) => handlers?.stageDemoted(room, channelId),
	};
}

function fluxerVoiceRoomTarget(
	raw: VoiceServerUpdateData,
	guildId: string | null,
	channelId: string,
	handlers: FluxerVoiceHandlers | undefined,
	room: () => Room | null,
): FluxerVoiceRoomTarget {
	return {
		endpoint: raw.endpoint,
		token: raw.token,
		connectionId: raw.connection_id,
		userId: requireCurrentUserId(),
		guildId,
		channelId,
		identityOwnerKey: requireIdentityOwnerKey(),
		buildIdentity: buildVoiceParticipantIdentity,
		audioContext: requireSharedVoiceAudioContext,
		inputContexts: voiceInputContexts,
		...fluxerVoiceCaptureTargetOptions(),
		microphoneOpening: () => handlers?.microphoneOpening(channelId) === true,
		onMicrophoneError: (failing) => handlers?.microphoneFault(failing),
		logger: fluxerVoiceLogger,
		mediaTransport: raw.media_transport,
		onRejoinRequested: () => {
			const current = room();
			if (current !== null) handlers?.onRejoinRequested(current, guildId, channelId);
		},
		confirmMainGateway: (timeoutMs) =>
			GatewaySessions.foregroundConnection.socket?.confirmLive(timeoutMs) ?? Promise.resolve(false),
		watchMainGatewayRecovery: (onRecovered) =>
			safeReaction(
				() => GatewaySessions.foregroundConnection.isConnected,
				(connected) => {
					if (connected) onRecovered();
				},
			),
		checkVoiceServer: (endpoint, timeoutMs) => checkFluxerVoiceServer(raw.connection_id, endpoint, timeoutMs),
	};
}

type RoomCreatedHandler = (
	room: Room,
	attemptId: number,
	guildId: string | null,
	channelId: string,
	connected?: boolean,
) => void;

interface PreparedServerMove {
	readonly update: VoiceServerUpdateData;
	readonly handlers: FluxerVoiceHandlers;
	readonly lost: () => void;
	readonly settle: () => void;
	connecting: Promise<void> | null;
	room: Room | null;
	ready: boolean;
	adopted: boolean;
	previousLoss: (() => void) | null;
	promotion: FluxerVoiceStagePromotion | null;
	live: boolean;
}

function preparedFor(prepared: PreparedServerMove, raw: VoiceServerUpdateData): boolean {
	return (
		prepared.update.connection_id === raw.connection_id &&
		prepared.update.channel_id === raw.channel_id &&
		prepared.update.endpoint === raw.endpoint &&
		prepared.update.token === raw.token
	);
}

interface StageListenerSwitchFlight {
	readonly control: FluxerVoiceStageListenerSwitch<Room>;
	readonly connectionId: string;
	readonly previousRoom: Room;
}

async function getRoomVideoDecoderExclusions(): Promise<RoomOptions['subscriberVideoCodecExclusions']> {
	let timeoutId: NodeJS.Timeout | undefined;
	const timeout = new Promise<null>((resolve) => {
		timeoutId = setTimeout(() => resolve(null), VIDEO_DECODER_EXCLUSION_TIMEOUT_MS);
	});
	try {
		await Promise.race([loadVideoDecoderExclusions(), timeout]);
	} finally {
		if (timeoutId !== undefined) {
			clearTimeout(timeoutId);
		}
	}
	const exclusions = getVideoDecoderExclusionsSync();
	return exclusions && exclusions.length > 0 ? exclusions : undefined;
}

function createWebAudioMixOption(): RoomOptions['webAudioMix'] {
	const audioContext = getSharedVoiceAudioContext();
	if (audioContext) {
		assert.notEqual(audioContext.state, 'closed', 'shared voice AudioContext handed to LiveKit must not be closed');
		return {audioContext};
	}
	return true;
}

function createRoomPublishDefaults(): RoomOptions['publishDefaults'] {
	return {
		screenShareEncoding: {
			maxBitrate: getScreenShareBitrateCeilingBps(),
			maxFramerate: 30,
			priority: 'high',
		},
		...getRoomVideoPublishDefaults(),
	};
}

function createRoomOptions(
	e2eeKey: string | null,
	subscriberVideoCodecExclusions: RoomOptions['subscriberVideoCodecExclusions'],
): {
	roomOptions: RoomOptions;
	e2eeKeyProvider: ExternalE2EEKeyProvider | null;
	e2eeWorker: Worker | null;
} {
	const roomOptions: RoomOptions = {
		adaptiveStream: false,
		dynacast: true,
		webAudioMix: createWebAudioMixOption(),
		publishDefaults: createRoomPublishDefaults(),
		subscriberVideoCodecExclusions,
		h264HardwareProfiles: getH264HardwareProfilesSync()?.profiles,
	};
	let e2eeKeyProvider: ExternalE2EEKeyProvider | null = null;
	let e2eeWorker: Worker | null = null;
	if (e2eeKey) {
		try {
			e2eeKeyProvider = createE2EEKeyProvider();
			e2eeWorker = createE2EEWorker();
			roomOptions.e2ee = {keyProvider: e2eeKeyProvider, worker: e2eeWorker};
		} catch (error) {
			logger.error('Failed to construct E2EE key provider/worker', error);
			e2eeWorker?.terminate();
			e2eeKeyProvider = null;
			e2eeWorker = null;
		}
	}
	return {roomOptions, e2eeKeyProvider, e2eeWorker};
}

function requireCurrentUserId(): string {
	const userId = Authentication.currentUserId;
	assertNonEmptyString(userId, 'mesh room current user id');
	return userId;
}

function requireIdentityOwnerKey(): string {
	const accountKey = Accounts.currentAccountKey;
	assertNonEmptyString(accountKey, 'fluxer_voice identity owner key');
	return accountKey;
}

function requireSharedVoiceAudioContext(): AudioContext {
	const audioContext = getSharedVoiceAudioContext();
	assert.ok(audioContext !== null, 'fluxer_voice needs the shared voice AudioContext');
	return audioContext;
}

function createRoomConnectOptions(): RoomConnectOptions {
	const connectOptions: RoomConnectOptions = {
		autoSubscribe: false,
	};
	assert.equal(connectOptions.autoSubscribe, false, 'LiveKit connect options must not auto-subscribe');
	return connectOptions;
}

class VoiceEngineV2AppConnectionHostAdapter extends Store {
	connectionState: VoiceConnectionState = initialConnectionState;
	hotSwapState: RegionHotSwapState = initialHotSwapState;
	private connectionSnapshot: VoiceConnectionSnapshot = createVoiceConnectionSnapshot();
	private throttle = new VoiceConnectionThrottle({
		currentAttemptId: () => this.connectionSnapshot.context.connectionAttemptId,
		isLiveAttempt: (attemptId) => isLiveVoiceConnectionAttempt(this.connectionSnapshot, attemptId),
	});
	private readonly audibleDeadline = new VoiceAudibleDeadline();
	private audibleTimeoutHandler: VoiceAudibleTimeoutHandler | null = null;
	private reconnect = new VoiceEngineV2AppReconnectPolicy();
	private voiceServerTimeoutSub: Subscription | null = null;
	private queuedJoinRetrySub: Subscription | null = null;
	private abandonedAfterTimeout: string | null = null;
	private readonly grantedConnectionIds = new Set<string>();
	private queuedJoinRetries: {attemptId: number; count: number} = {attemptId: -1, count: 0};
	private heldStageJoinAttemptId = -1;
	private hotSwapTimeoutSub: Subscription | null = null;
	private attemptRoomEngine: {attemptId: number; engine: VoiceRoomEngine} | null = null;
	private readonly roomAttempts = new VoiceRoomAttempts<Room>();
	private isLocalDisconnecting = false;
	private hotSwapOperationQueue: Array<HotSwapQueuedOperation> = [];
	private stageListenerSwitch: StageListenerSwitchFlight | null = null;
	private preparedServerMove: PreparedServerMove | null = null;
	private heldMoveLoss: {loss: (() => void) | null} | null = null;

	constructor() {
		super();
		makeObservable(this, {
			connectionState: observableRef,
			hotSwapState: observableRef,
		});
		this.throttle.subscribe(() => this.emitChange());
		this.reconnect.subscribe(() => this.emitChange());
	}

	get room(): Room | null {
		return this.connectionState.room;
	}

	get guildId(): string | null {
		return this.connectionState.guildId;
	}

	get channelId(): string | null {
		return this.connectionState.channelId;
	}

	get connected(): boolean {
		return this.connectionState.connected;
	}

	get connecting(): boolean {
		return this.connectionState.connecting;
	}

	get reconnecting(): boolean {
		return this.connectionState.reconnecting;
	}

	get connectionId(): string | null {
		return this.connectionState.connectionId;
	}

	get voiceServerEndpoint(): string | null {
		return this.connectionState.voiceServerEndpoint;
	}

	get shouldAutoReconnect(): boolean {
		return this.reconnect.shouldAutoReconnect;
	}

	get reconnectDelay(): number {
		return this.reconnect.reconnectDelay;
	}

	get reconnectRetryLeft(): boolean {
		return this.reconnect.canRetry(this.connectionState.guildId, this.connectionState.channelId);
	}

	continueReconnect(): void {
		this.reconnect.setReconnectState('error');
	}

	wasGrantedConnection(connectionId: string): boolean {
		return this.grantedConnectionIds.has(connectionId);
	}

	private noteGrantedConnection(connectionId: string): void {
		if (this.grantedConnectionIds.has(connectionId)) return;
		if (this.grantedConnectionIds.size >= GRANTED_CONNECTION_IDS_MAX) {
			const oldest = this.grantedConnectionIds.values().next().value;
			if (oldest !== undefined) this.grantedConnectionIds.delete(oldest);
		}
		this.grantedConnectionIds.add(connectionId);
	}

	takeAbandonedAfterTimeout(connectionId: string): boolean {
		if (this.abandonedAfterTimeout !== connectionId) return false;
		this.abandonedAfterTimeout = null;
		return true;
	}

	get disconnecting(): boolean {
		return this.isLocalDisconnecting;
	}

	get localDisconnectReason(): VoiceConnectionLocalDisconnectReason {
		return this.connectionSnapshot.context.localDisconnectReason;
	}

	get connectFailed(): boolean {
		return isVoiceConnectionFailed(this.connectionSnapshot);
	}

	get inChannelMove(): boolean {
		return isVoiceConnectionInChannelMove(this.connectionSnapshot);
	}

	get connectFailedTarget(): {guildId: string | null; channelId: string} | null {
		return getVoiceConnectionFailedTarget(this.connectionSnapshot);
	}

	get connectFailureReason(): VoiceConnectionFailureReason {
		return this.connectionSnapshot.context.failureReason;
	}

	get connectionAttemptId(): number {
		return this.connectionSnapshot.context.connectionAttemptId;
	}

	get connectingRoom(): Room | null {
		return this.roomAttempts.connectingRoom(this.connectionAttemptId);
	}

	get attemptStartedAt(): number {
		return this.connectionSnapshot.context.attemptStartedAt;
	}

	get reconnectKind(): VoiceConnectionReconnectKind | null {
		return this.connectionSnapshot.context.reconnectKind;
	}

	get signalDownSince(): number | null {
		return this.connectionSnapshot.context.signalDownSince;
	}

	isLiveConnectionAttempt(attemptId: number): boolean {
		return this.throttle.isLatestAttempt(attemptId);
	}

	setAudibleTimeoutHandler(handler: VoiceAudibleTimeoutHandler | null): void {
		this.audibleTimeoutHandler = handler;
	}

	observeAudibleDeadline(
		attemptId: number,
		room: Room | null,
		input: VoiceAudibleInput,
		callKeysExpected: boolean,
	): void {
		this.audibleDeadline.observe(attemptId, room, input, callKeysExpected);
	}

	failAttemptInPlace(
		attemptId: number,
		guildId: string | null,
		channelId: string,
		reason: VoiceConnectionInPlaceFailure,
	): void {
		this.closeConnection('error');
		this.reconnect.endEpisode('error');
		this.throttle.setInFlightConnect(false);
		this.update(() => {
			this.transitionConnection({type: 'attempt.fail', attemptId, guildId, channelId, reason});
		});
		logger.debug('Failed in place', {attemptId, channelId, reason});
	}

	cancelAttemptForReplacement(): void {
		this.invalidateAttempt();
	}

	connectThrottleRemainingMs(): number {
		return this.throttle.remainingMs();
	}

	warnConnectThrottled(): void {
		logger.warn('Connection throttled');
	}

	noteConnectRequestSent(guildId: string | null, channelId: string): void {
		this.throttle.recordConnectRequest();
		this.scheduleVoiceServerTimeout(guildId, channelId);
	}

	private async drainHotSwapQueue(): Promise<void> {
		const ops = this.hotSwapOperationQueue.splice(0);
		if (ops.length === 0) return;
		this.update(() => {
			this.transitionConnection({type: 'hotSwap.drainQueue'});
		});
		logger.debug('Draining hot-swap operation queue', {count: ops.length});
		for (const op of ops) {
			try {
				await op();
			} catch (error) {
				logger.warn('Queued hot-swap operation failed during drain', {error});
			}
		}
	}

	private clearHotSwapQueue(): void {
		if (this.hotSwapOperationQueue.length > 0) {
			logger.debug('Clearing hot-swap operation queue', {discarded: this.hotSwapOperationQueue.length});
		}
		this.hotSwapOperationQueue.length = 0;
		this.update(() => {
			this.transitionConnection({type: 'hotSwap.clearQueue'});
		});
	}

	get lastConnectedChannel(): {
		guildId: string;
		channelId: string;
	} | null {
		return this.reconnect.lastConnectedChannel;
	}

	private transitionConnection(event: VoiceConnectionEvent): void {
		const wasTeleporting = this.hotSwapState.inProgress;
		this.connectionSnapshot = transitionVoiceConnectionSnapshot(this.connectionSnapshot, event);
		const {context} = this.connectionSnapshot;
		this.connectionState = {
			room: context.room as Room | null,
			guildId: context.guildId,
			channelId: context.channelId,
			connecting: context.connecting,
			connected: context.connected,
			reconnecting: context.reconnecting,
			voiceServerEndpoint: context.voiceServerEndpoint,
			connectionId: context.connectionId,
		};
		if (context.connectionId !== null) this.noteGrantedConnection(context.connectionId);
		this.hotSwapState = {
			pendingRoom: context.hotSwap.pendingRoom as Room | null,
			previousRoom: context.hotSwap.previousRoom as Room | null,
			inProgress: context.hotSwap.inProgress,
		};
		const roomEngine = this.currentRoomEngine(context.connectionAttemptId, this.connectionState.room);
		const fluxerVoiceRoom = roomEngine === VoiceRoomEngine.FLUXER_VOICE;
		voiceCallPriorityHold.set((context.connected || context.reconnecting) && fluxerVoiceRoom);
		setFluxerVoiceCaptureActive((context.connecting || context.connected) && fluxerVoiceRoom);
		setConfirmedCallRoomEngine(
			roomEngine === null ||
				context.channelId === null ||
				!(context.connecting || context.connected || context.reconnecting)
				? null
				: {channelId: context.channelId, engine: fluxerVoiceRoom ? 'fluxerVoice' : 'livekit'},
		);
		if (context.connected && this.connectionState.room !== null) {
			noteConnectedCallCaptureEngine(fluxerVoiceRoom ? 'fluxerVoice' : 'livekit');
		}
		const isTeleporting = this.hotSwapState.inProgress;
		if (isTeleporting && !wasTeleporting) {
			VoiceRegionTeleport.beginTeleport(context.channelId);
		}
		if (!isTeleporting && wasTeleporting) {
			VoiceRegionTeleport.endTeleport();
		}
	}

	private isLatestConnectionAttempt(attemptId: number): boolean {
		return this.throttle.isLatestAttempt(attemptId);
	}

	private invalidateAttempt(): void {
		this.audibleDeadline.clear();
		this.update(() => {
			this.transitionConnection({type: 'attempt.invalidate'});
		});
	}

	private scheduleAudibleTimeout(
		attemptId: number,
		guildId: string | null,
		channelId: string,
		supersededRoom: Room | null,
	): void {
		if (!isFluxerVoiceSwitchOn()) {
			this.audibleDeadline.clear();
			return;
		}
		this.audibleDeadline.arm(attemptId, supersededRoom, () => {
			if (!this.isLatestConnectionAttempt(attemptId)) return;
			logger.warn('Voice transport not ready before the join deadline', {attemptId, guildId, channelId});
			this.audibleTimeoutHandler?.(attemptId, guildId, channelId);
		});
	}

	startConnection(guildId: string | null, channelId: string, attemptStartedAt = performance.now()): void {
		assertOptionalNonEmptyString(guildId, 'startConnection.guildId');
		assertNonEmptyString(channelId, 'startConnection.channelId');
		this.update(() => {
			this.transitionConnection({type: 'connection.start', guildId, channelId, at: attemptStartedAt});
		});
		this.throttle.setInFlightConnect(true);
		this.scheduleVoiceServerTimeout(guildId, channelId);
		logger.debug('Connection started', {guildId, channelId});
	}

	recoverConnectionExpectation(guildId: string | null, channelId: string, held: VoiceServerUpdateData | null): void {
		assertOptionalNonEmptyString(guildId, 'recoverConnectionExpectation.guildId');
		assertNonEmptyString(channelId, 'recoverConnectionExpectation.channelId');
		this.throttle.recordConnectRequest();
		const adopt = held !== null && held.channel_id === channelId && this.adoptsPreparedServerMove(held);
		this.update(() => {
			this.transitionConnection({
				type: 'connection.recoverExpectation',
				guildId,
				channelId,
				adopt,
				at: performance.now(),
			});
		});
		this.throttle.setInFlightConnect(true);
		this.scheduleVoiceServerTimeout(guildId, channelId);
		logger.debug('Connection expectation recovered', {guildId, channelId});
	}

	prepareServerMove(raw: VoiceServerUpdateData, handlers: FluxerVoiceHandlers): Promise<boolean> {
		assertVoiceServerUpdateShape(raw, 'prepareServerMove.raw');
		const current = this.preparedServerMove;
		if (current !== null) this.supersedePreparedServerMove(current.update);
		const keptLoss = this.heldMoveLoss?.loss ?? null;
		this.heldMoveLoss = null;
		const {channel_id: channelId, endpoint, token} = raw;
		if (raw.fluxer_voice !== true || raw.e2ee_key || !channelId || !endpoint || !token) return Promise.resolve(false);
		let wake = (): void => {};
		const connecting = new Promise<void>((resolve) => {
			wake = resolve;
		});
		const deadline = timer(AUDIBLE_DEADLINE_MS).subscribe(() =>
			this.failPreparedServerMove(prepared, 'the target did not connect before the join deadline'),
		);
		const prepared: PreparedServerMove = {
			update: raw,
			handlers,
			lost: () => this.failPreparedServerMove(prepared, 'the target session ended before the switch'),
			settle: () => {
				deadline.unsubscribe();
				prepared.connecting = null;
				wake();
			},
			connecting,
			room: null,
			ready: false,
			adopted: false,
			previousLoss: keptLoss,
			promotion: null,
			live: false,
		};
		this.preparedServerMove = prepared;
		const settled = this.connectPreparedServerMove(prepared, channelId, endpoint, token);
		void settled.finally(prepared.settle);
		return Promise.race([settled, connecting.then(() => prepared.ready)]);
	}

	private async connectPreparedServerMove(
		prepared: PreparedServerMove,
		channelId: string,
		endpoint: string,
		token: string,
	): Promise<boolean> {
		const {update: raw, handlers} = prepared;
		const guildId = raw.guild_id ?? null;
		const stage: Pick<FluxerVoiceHandlers, 'stagePromoted' | 'stageDemoted'> = {
			stagePromoted: (room, stageChannelId, promotion) => {
				if (prepared.live) handlers.stagePromoted(room, stageChannelId, promotion);
				else prepared.promotion = promotion;
			},
			stageDemoted: (room, stageChannelId) => {
				prepared.promotion = null;
				if (prepared.live) handlers.stageDemoted(room, stageChannelId);
			},
		};
		let room: Room;
		try {
			room = await createFluxerVoiceRoom(
				createRoomOptions(null, undefined).roomOptions,
				fluxerVoiceRoomTarget(raw, guildId, channelId, handlers, () => (prepared.adopted ? prepared.room : null)),
				{
					regionId: raw.region_id ?? null,
					nativeDesktop: raw.native_desktop === true,
					stage: fluxerVoiceRoomStage(channelId, raw, stage),
					heldPlayout: {onFirstAudioDecoded: () => {}},
				},
			);
		} catch (error) {
			logger.warn('Server move: the target voice room could not be created', {error, channelId});
			this.failPreparedServerMove(prepared, null);
			return false;
		}
		if (this.preparedServerMove !== prepared) {
			releaseFluxerVoiceRoomEngine(room);
			return false;
		}
		prepared.room = room;
		ownSharedVoiceAudioContext(room);
		room.once(RoomEvent.Disconnected, prepared.lost);
		try {
			await room.connect(endpoint, token, createRoomConnectOptions());
		} catch (error) {
			logger.warn('Server move: the target voice room did not connect', {error, channelId});
			this.failPreparedServerMove(prepared, null);
			return false;
		}
		if (this.preparedServerMove !== prepared || prepared.room !== room) return false;
		prepared.ready = true;
		logger.debug('Server move: the target voice room is connected', {channelId, connectionId: raw.connection_id});
		return true;
	}

	discardPreparedServerMove(raw?: VoiceServerUpdateData): void {
		const prepared = this.preparedServerMove;
		if (raw !== undefined && prepared?.update !== raw) return;
		const keptLoss = this.heldMoveLoss?.loss ?? null;
		this.heldMoveLoss = null;
		if (prepared !== null) this.dropPreparedServerMove(prepared, null);
		keptLoss?.();
	}

	supersedePreparedServerMove(raw: VoiceServerUpdateData): void {
		const prepared = this.preparedServerMove;
		if (prepared === null || prepared.update !== raw) return;
		const {previousLoss} = prepared;
		prepared.previousLoss = null;
		this.heldMoveLoss = {loss: previousLoss};
		this.dropPreparedServerMove(prepared, null);
	}

	closePreparedServerMove(): void {
		this.heldMoveLoss = null;
		const prepared = this.preparedServerMove;
		if (prepared === null) return;
		prepared.previousLoss = null;
		this.dropPreparedServerMove(prepared, null);
	}

	holdServerMoveLoss(): void {
		if (this.preparedServerMove === null && this.heldMoveLoss === null) this.heldMoveLoss = {loss: null};
	}

	adoptsPreparedServerMove(raw: VoiceServerUpdateData): boolean {
		const prepared = this.preparedServerMove;
		return prepared?.ready === true && prepared.room !== null && preparedFor(prepared, raw);
	}

	private preparedServerMoveConnecting(raw: VoiceServerUpdateData): Promise<void> | null {
		const prepared = this.preparedServerMove;
		if (prepared?.connecting == null || !preparedFor(prepared, raw)) return null;
		logger.debug('Server move: waiting for the target voice room to connect before adopting it', {
			channelId: raw.channel_id,
		});
		return prepared.connecting;
	}

	private dropAwaitedServerMove(raw: VoiceServerUpdateData): void {
		const prepared = this.preparedServerMove;
		if (prepared === null || !preparedFor(prepared, raw)) return;
		this.dropPreparedServerMove(prepared, 'its server update was not taken');
	}

	private takePreparedServerMove(raw: VoiceServerUpdateData): PreparedServerMove | null {
		const prepared = this.preparedServerMove;
		if (prepared === null) return null;
		const matches = this.adoptsPreparedServerMove(raw);
		prepared.previousLoss = null;
		this.heldMoveLoss = null;
		if (!matches) {
			this.dropPreparedServerMove(prepared, null);
			return null;
		}
		prepared.adopted = true;
		this.preparedServerMove = null;
		prepared.room?.off(RoomEvent.Disconnected, prepared.lost);
		return prepared;
	}

	private goLivePreparedStage(prepared: PreparedServerMove): void {
		prepared.live = true;
		const {room, promotion} = prepared;
		prepared.promotion = null;
		const channelId = prepared.update.channel_id;
		if (room === null || promotion === null || !channelId || !promotion.current()) return;
		prepared.handlers.stagePromoted(room, channelId, promotion);
	}

	private failPreparedServerMove(prepared: PreparedServerMove, reason: string | null): void {
		if (this.preparedServerMove !== prepared) return;
		if (reason !== null) logger.warn('Server move: the prepared target voice room ended', {reason});
		this.releasePreparedRoom(prepared);
	}

	private dropPreparedServerMove(prepared: PreparedServerMove, reason: string | null): void {
		if (this.preparedServerMove !== prepared) return;
		this.preparedServerMove = null;
		if (reason !== null) logger.warn('Server move: dropping the prepared target voice room', {reason});
		const {previousLoss} = prepared;
		prepared.previousLoss = null;
		this.releasePreparedRoom(prepared);
		previousLoss?.();
	}

	private releasePreparedRoom(prepared: PreparedServerMove): void {
		const {room} = prepared;
		prepared.room = null;
		prepared.ready = false;
		prepared.settle();
		if (room === null) return;
		room.removeAllListeners();
		try {
			room.disconnect(false);
		} catch (error) {
			logger.warn('Server move: failed to disconnect the prepared target voice room', {error});
		}
		releaseSharedVoiceAudioContext(room);
		releaseFluxerVoiceRoomEngine(room);
	}

	handleVoiceServerUpdate(
		raw: VoiceServerUpdateData,
		onRoomCreated: RoomCreatedHandler,
		onBeforeReconnect?: (isChannelMove: boolean, previousRoom: Room) => boolean | undefined,
		onRoomClosed?: (room: Room, attemptId: number) => void,
		onHotSwapComplete?: (newRoom: Room, attemptId: number, guildId: string | null, channelId: string) => void,
		onConnectFailed?: VoiceConnectFailureHandler,
		fluxerVoiceHandlers?: FluxerVoiceHandlers,
	): void {
		assertVoiceServerUpdateShape(raw, 'handleVoiceServerUpdate.raw');
		assert.equal(typeof onRoomCreated, 'function', 'handleVoiceServerUpdate.onRoomCreated must be a function');
		void this.handleVoiceServerUpdateAsync(
			raw,
			onRoomCreated,
			onBeforeReconnect,
			onRoomClosed,
			onHotSwapComplete,
			onConnectFailed,
			fluxerVoiceHandlers,
		);
	}

	private async handleVoiceServerUpdateAsync(
		raw: VoiceServerUpdateData,
		onRoomCreated: RoomCreatedHandler,
		onBeforeReconnect?: (isChannelMove: boolean, previousRoom: Room) => boolean | undefined,
		onRoomClosed?: (room: Room, attemptId: number) => void,
		onHotSwapComplete?: (newRoom: Room, attemptId: number, guildId: string | null, channelId: string) => void,
		onConnectFailed?: VoiceConnectFailureHandler,
		fluxerVoiceHandlers?: FluxerVoiceHandlers,
	): Promise<void> {
		const preparedConnecting = this.preparedServerMoveConnecting(raw);
		if (preparedConnecting !== null) {
			const {guildId, channelId} = this.connectionState;
			if (guildId === (raw.guild_id ?? null) && channelId === raw.channel_id) this.clearVoiceServerTimeout();
			await preparedConnecting;
		}
		const decision = this.selectServerUpdateDecision(raw, fluxerVoiceHandlers?.rejoinTarget() ?? null);
		if (preparedConnecting !== null && decision.type !== 'accept') this.dropAwaitedServerMove(raw);
		const {
			guildId: expectedGuildId,
			channelId: expectedChannelId,
			connected,
			room: existingRoom,
			voiceServerEndpoint: currentEndpoint,
		} = this.connectionState;
		const guildId = raw.guild_id ?? null;
		const endpoint = raw.endpoint ?? null;
		const token = raw.token ?? null;
		const connectionId = raw.connection_id ?? null;
		const incomingChannelId = raw.channel_id ?? null;
		const attemptId = decision.attemptId;
		logger.debug('handleVoiceServerUpdate called', {
			incomingGuildId: guildId,
			expectedGuildId,
			incomingChannelId,
			expectedChannelId,
			endpoint,
			hasToken: !!token,
			connectionId,
			attemptId,
		});
		if (decision.type === 'ignore' && decision.reason === 'guild-or-channel-mismatch') {
			logger.warn('Ignoring VOICE_SERVER_UPDATE: guild or channel mismatch', {
				expectedGuildId: decision.expectedGuildId,
				incomingGuildId: decision.incomingGuildId,
				expectedChannelId: decision.expectedChannelId,
				incomingChannelId: decision.incomingChannelId,
			});
			return;
		}
		if (decision.type === 'ignore' && decision.reason === 'stale-channel-update') {
			logger.warn('Ignoring VOICE_SERVER_UPDATE: stale channel update', {
				expectedChannelId: decision.expectedChannelId,
				incomingChannelId: decision.incomingChannelId,
				connectionId,
			});
			return;
		}
		if (decision.type === 'ignore' && decision.reason === 'stale-attempt') {
			logger.warn('Ignoring VOICE_SERVER_UPDATE: not latest attempt', {attemptId});
			return;
		}
		if (decision.type !== 'accept') return;
		const isChannelMove = decision.isChannelMove;
		if (isChannelMove) {
			if (connected) {
				logger.debug('VOICE_SERVER_UPDATE: server-initiated channel move', {
					expectedChannelId,
					incomingChannelId,
					connectionId,
				});
			}
		}
		const fluxerVoice = raw.fluxer_voice === true;
		fluxerVoicePrewarmPolicy.noteGrant(decision.resolvedChannelId, fluxerVoice);
		if (fluxerVoice) voiceConnectTimeline.mark(VoiceConnectStep.VOICE_SERVER_UPDATE);
		const engineRefusal = selectFluxerVoiceEngineRefusal(
			fluxerVoice,
			isChannelMove,
			this.currentRoomEngine(attemptId, existingRoom),
		);
		if (engineRefusal !== null) {
			logger.warn('Refusing a VOICE_SERVER_UPDATE for another voice engine', {
				failure: engineRefusal,
				channelId: decision.resolvedChannelId,
			});
			fluxerVoiceHandlers?.onFailed(engineRefusal, decision.guildId, decision.resolvedChannelId);
			return;
		}
		if (
			fluxerVoice &&
			connected &&
			existingRoom !== null &&
			isFluxerVoiceStageListenerSwitch({
				stageChannel: isStageChannelId(decision.resolvedChannelId),
				sameChannel: !isChannelMove,
				currentRole: fluxerVoiceRoomStageRole(existingRoom),
				currentConnectionId: this.connectionState.connectionId,
				role: fluxerVoiceOwnStageRole(raw.connection_id),
				connectionId: raw.connection_id,
			})
		) {
			if (this.stageListenerSwitch?.connectionId === raw.connection_id) {
				logger.debug('Ignoring a repeated VOICE_SERVER_UPDATE for the stage listener switch in flight', {
					connectionId: raw.connection_id,
				});
				return;
			}
			await this.switchStageListener(
				raw,
				existingRoom,
				attemptId,
				decision.guildId,
				decision.resolvedChannelId,
				onRoomCreated,
				onHotSwapComplete,
				fluxerVoiceHandlers,
			);
			return;
		}
		if (this.stageListenerSwitch !== null) this.abortHotSwap();
		if (decision.isRegionChange && !fluxerVoice) {
			logger.debug('VOICE_SERVER_UPDATE: region change detected, attempting hot-swap', {
				previousEndpoint: currentEndpoint,
				newEndpoint: endpoint,
				guildId,
				channelId: decision.resolvedChannelId,
			});
			await this.handleRegionHotSwap(
				raw,
				decision.currentRoom as Room,
				attemptId,
				decision.guildId,
				decision.resolvedChannelId,
				onRoomCreated,
				onRoomClosed,
				onHotSwapComplete,
			);
			return;
		}
		const resolvedChannelId = decision.resolvedChannelId;
		this.clearVoiceServerTimeout();
		let previousRoom = connected && existingRoom ? existingRoom : null;
		let shouldStopPreviousRoomTracks = true;
		if (previousRoom) {
			shouldStopPreviousRoomTracks = isChannelMove || onBeforeReconnect?.(isChannelMove, previousRoom) !== true;
			previousRoom.removeAllListeners();
			holdVoiceMeshConversion(previousRoom, true);
			if (isChannelMove) {
				this.disconnectPreviousRoom(previousRoom);
				previousRoom = null;
			}
		}
		const supersession = this.roomAttempts.open(
			attemptId,
			previousRoom === null ? null : {room: previousRoom, stopTracks: shouldStopPreviousRoomTracks},
			!isChannelMove,
		);
		this.closeSupersededRoom(supersession);
		const roomAttempt = supersession.attempt;
		this.attemptRoomEngine = {attemptId, engine: voiceServerUpdateEngine(fluxerVoice, !!raw.ice_servers)};
		if (!fluxerVoice) noteConnectedCallCaptureEngine('livekit');
		this.update(() => {
			this.transitionConnection({
				type: 'voiceServer.accepted',
				guildId,
				channelId: resolvedChannelId,
				endpoint,
				room: raw.room ?? null,
				connectionId,
				isChannelMove,
				adopt: fluxerVoice && this.adoptsPreparedServerMove(raw),
				at: performance.now(),
			});
		});
		this.scheduleAudibleTimeout(attemptId, guildId, resolvedChannelId, existingRoom);
		this.throttle.setInFlightConnect(true);
		const e2eeKey = raw.e2ee_key ?? null;
		clearScreenShareDecodeFailures();
		const subscriberVideoCodecExclusions = fluxerVoice ? undefined : await getRoomVideoDecoderExclusions();
		if (
			roomAttempt.superseded ||
			!this.isLatestConnectionAttempt(attemptId) ||
			this.connectionState.guildId !== guildId ||
			this.connectionState.channelId !== resolvedChannelId
		) {
			logger.warn('Aborting voice room creation after codec probing because attempt is stale', {attemptId});
			this.abandonRoomAttempt(roomAttempt);
			return;
		}
		const {roomOptions, e2eeKeyProvider, e2eeWorker} = createRoomOptions(e2eeKey, subscriberVideoCodecExclusions);
		let room: Room;
		const prepared = fluxerVoice ? this.takePreparedServerMove(raw) : null;
		const preparedRoom = prepared?.room ?? null;
		if (preparedRoom !== null) {
			room = preparedRoom;
		} else if (fluxerVoice) {
			let fluxerVoiceRoom: Room | null = null;
			const target = fluxerVoiceRoomTarget(raw, guildId, resolvedChannelId, fluxerVoiceHandlers, () => fluxerVoiceRoom);
			try {
				fluxerVoiceRoom = await createFluxerVoiceRoom(roomOptions, target, {
					regionId: raw.region_id ?? null,
					nativeDesktop: raw.native_desktop === true,
					stage: fluxerVoiceRoomStage(resolvedChannelId, raw, fluxerVoiceHandlers),
					heldPlayout: null,
				});
			} catch (error) {
				logger.error('Failed to load the fluxer_voice client', {error, channelId: resolvedChannelId});
				if (!this.abandonRoomAttempt(roomAttempt) || !this.isLatestConnectionAttempt(attemptId)) return;
				this.throttle.setInFlightConnect(false);
				fluxerVoiceHandlers?.onFailed(FluxerVoiceAppFailure.CHUNK_LOAD_FAILED, guildId, resolvedChannelId);
				return;
			}
			if (
				roomAttempt.superseded ||
				!this.isLatestConnectionAttempt(attemptId) ||
				this.connectionState.guildId !== guildId ||
				this.connectionState.channelId !== resolvedChannelId
			) {
				logger.warn('Aborting fluxer_voice room creation because attempt is stale', {attemptId});
				releaseFluxerVoiceRoomEngine(fluxerVoiceRoom);
				this.abandonRoomAttempt(roomAttempt);
				return;
			}
			room = fluxerVoiceRoom;
		} else if (raw.ice_servers) {
			room = createVoiceMeshRoom(roomOptions, {
				iceServers: raw.ice_servers,
				guildId,
				channelId: resolvedChannelId,
				connectionId: raw.connection_id,
				userId: requireCurrentUserId(),
			});
		} else {
			room = new LiveKitRoom(roomOptions);
		}
		ownE2EEWorker(room, e2eeWorker);
		ownSharedVoiceAudioContext(room);
		let roomClosed = false;
		const closeRoom = () => {
			if (roomClosed) return;
			roomClosed = true;
			releaseE2EEWorker(room);
			releaseSharedVoiceAudioContext(room);
			releaseFluxerVoiceRoomEngine(room);
			onRoomClosed?.(room, attemptId);
		};
		const failConnectBeforeRoomConnect = (message: string, error?: unknown) => {
			logger.error(message, error);
			closeRoom();
			if (!this.abandonRoomAttempt(roomAttempt) || !this.isLatestConnectionAttempt(attemptId)) return;
			this.update(() => {
				this.transitionConnection({type: 'connection.failed', reason: 'error'});
			});
			this.throttle.setInFlightConnect(false);
			this.reconnect.setReconnectState('error');
			void onConnectFailed?.(guildId, resolvedChannelId, connectionId, attemptId, error ?? new Error(message));
		};
		const connectRoom = () => {
			if (!this.isLatestConnectionAttempt(attemptId) || !roomAttempt.connecting(room)) {
				closeRoom();
				this.abandonRoomAttempt(roomAttempt);
				return;
			}
			claimFluxerVoiceRoomNoiseState(room);
			onRoomCreated(room, attemptId, guildId, resolvedChannelId, preparedRoom !== null);
			this.emitChange();
			if (!endpoint || !token) {
				failConnectBeforeRoomConnect('Missing endpoint or token', {endpoint, hasToken: !!token});
				return;
			}
			logger.debug('Connecting the voice room', {endpoint, guildId, channelId: resolvedChannelId});
			const connecting =
				preparedRoom === null ? room.connect(endpoint, token, createRoomConnectOptions()) : Promise.resolve();
			connecting
				.then(() => {
					if (!this.roomAttempts.settle(roomAttempt)) {
						closeRoom();
						return;
					}
					if (fluxerVoice) voiceConnectTimeline.mark(VoiceConnectStep.ROOM_CONNECTED);
					if (preparedRoom !== null) holdFluxerVoiceRoomPlayout(preparedRoom, false);
					this.releasePreviousRoom(roomAttempt, true);
					logger.debug('Voice room connected');
					const connectionState = this.connectionState;
					const connectedEventAlreadyApplied = connectionState.connected && connectionState.room == null;
					if (
						!this.isLatestConnectionAttempt(attemptId) ||
						connectionState.guildId !== guildId ||
						connectionState.channelId !== resolvedChannelId ||
						(!connectionState.connecting && !connectedEventAlreadyApplied)
					) {
						logger.warn('Connection succeeded but attempt is stale, disconnecting');
						closeRoom();
						try {
							room.removeAllListeners();
							room.disconnect();
						} catch (error) {
							logger.warn('Failed to disconnect stale room', error);
						}
						return;
					}
					logger.debug('Initializing voice connection');
					this.update(() => {
						this.transitionConnection({type: 'connection.roomReady', room, attemptId});
					});
					if (prepared !== null) this.goLivePreparedStage(prepared);
				})
				.catch((error) => {
					closeRoom();
					if (!this.abandonRoomAttempt(roomAttempt)) return;
					logger.error('Voice room connection failed', {error, endpoint});
					if (fluxerVoiceRoomEndNotice(room) !== null) {
						if (this.isLatestConnectionAttempt(attemptId)) this.throttle.setInFlightConnect(false);
						return;
					}
					if (this.isLatestConnectionAttempt(attemptId)) {
						this.update(() => {
							this.transitionConnection({type: 'connection.failed', reason: 'error'});
						});
						this.throttle.setInFlightConnect(false);
						this.reconnect.setReconnectState('error');
						void onConnectFailed?.(guildId, resolvedChannelId, connectionId, attemptId, error);
					}
				});
		};
		if (e2eeKey) {
			if (!e2eeKeyProvider) {
				failConnectBeforeRoomConnect('Cannot join E2EE voice channel because E2EE setup failed');
				return;
			}
			void e2eeKeyProvider
				.setKey(e2eeKey)
				.then(() => room.setE2EEEnabled(true))
				.then(() => {
					connectRoom();
				})
				.catch((error) => {
					failConnectBeforeRoomConnect(
						'Cannot join E2EE voice channel because the E2EE key failed to initialize',
						error,
					);
				});
			return;
		}
		connectRoom();
	}

	private handleRegionHotSwap(
		raw: VoiceServerUpdateData,
		existingRoom: Room,
		attemptId: number,
		guildId: string | null,
		channelId: string,
		onRoomCreated: (room: Room, attemptId: number, guildId: string | null, channelId: string) => void,
		onRoomClosed?: (room: Room, attemptId: number) => void,
		onHotSwapComplete?: (newRoom: Room, attemptId: number, guildId: string | null, channelId: string) => void,
	): Promise<void> {
		return this.handleRegionHotSwapAsync(
			raw,
			existingRoom,
			attemptId,
			guildId,
			channelId,
			onRoomCreated,
			onRoomClosed,
			onHotSwapComplete,
		);
	}

	private async handleRegionHotSwapAsync(
		raw: VoiceServerUpdateData,
		existingRoom: Room,
		attemptId: number,
		guildId: string | null,
		channelId: string,
		onRoomCreated: (room: Room, attemptId: number, guildId: string | null, channelId: string) => void,
		onRoomClosed?: (room: Room, attemptId: number) => void,
		onHotSwapComplete?: (newRoom: Room, attemptId: number, guildId: string | null, channelId: string) => void,
	): Promise<void> {
		const endpoint = raw.endpoint!;
		const token = raw.token!;
		const connectionId = raw.connection_id ?? null;
		this.abortHotSwap();
		const cachedExclusions = getVideoDecoderExclusionsSync();
		const roomOptions: RoomOptions = {
			adaptiveStream: false,
			dynacast: true,
			webAudioMix: createWebAudioMixOption(),
			publishDefaults: createRoomPublishDefaults(),
			subscriberVideoCodecExclusions: cachedExclusions && cachedExclusions.length > 0 ? cachedExclusions : undefined,
		};
		if (!this.isLatestConnectionAttempt(attemptId) || this.connectionState.room !== existingRoom) {
			logger.warn('Region hot-swap: aborted before room creation because attempt is stale', {attemptId});
			return;
		}
		const newRoom = new LiveKitRoom(roomOptions);
		ownSharedVoiceAudioContext(newRoom);
		this.update(() => {
			this.transitionConnection({type: 'hotSwap.start', pendingRoom: newRoom, previousRoom: existingRoom});
		});
		holdVoiceMeshConversion(existingRoom, true);
		this.clearHotSwapTimeout();
		this.hotSwapTimeoutSub = timer(REGION_HOT_SWAP_TIMEOUT_MS).subscribe(() => {
			if (this.hotSwapState.inProgress && this.hotSwapState.pendingRoom === newRoom) {
				logger.warn('Region hot-swap timed out, aborting', {endpoint});
				this.abortHotSwap();
			}
		});
		const connectOptions = createRoomConnectOptions();
		logger.debug('Region hot-swap: connecting to new endpoint', {endpoint, guildId, channelId});
		newRoom
			.connect(endpoint, token, connectOptions)
			.then(async () => {
				if (
					!this.hotSwapState.inProgress ||
					this.hotSwapState.pendingRoom !== newRoom ||
					!this.isLatestConnectionAttempt(attemptId)
				) {
					logger.warn('Region hot-swap: new room connected but hot-swap was cancelled');
					try {
						newRoom.removeAllListeners();
						newRoom.disconnect(false);
					} catch (error) {
						logger.warn('Region hot-swap: cancelled cleanup disconnect failed', {error});
					}
					releaseSharedVoiceAudioContext(newRoom);
					return;
				}
				logger.debug('Region hot-swap: new room connected, republishing tracks');
				try {
					await this.republishLocalTracks(existingRoom, newRoom);
				} catch (error) {
					logger.warn('Region hot-swap: failed to republish tracks, aborting', {error});
					if (
						!this.hotSwapState.inProgress ||
						this.hotSwapState.pendingRoom !== newRoom ||
						!this.isLatestConnectionAttempt(attemptId)
					) {
						return;
					}
					this.abortHotSwap();
					return;
				}
				if (
					!this.hotSwapState.inProgress ||
					this.hotSwapState.pendingRoom !== newRoom ||
					!this.isLatestConnectionAttempt(attemptId)
				) {
					logger.warn('Region hot-swap: cancelled during track republishing');
					try {
						newRoom.removeAllListeners();
						newRoom.disconnect(false);
					} catch (error) {
						logger.warn('Region hot-swap: cancelled-during-republish disconnect failed', {error});
					}
					releaseSharedVoiceAudioContext(newRoom);
					return;
				}
				logger.debug('Region hot-swap: swapping room pointer');
				const previousRoom = existingRoom;
				this.scheduleAudibleTimeout(attemptId, guildId, channelId, previousRoom);
				onRoomCreated(newRoom, attemptId, guildId, channelId);
				previousRoom.removeAllListeners();
				this.update(() => {
					this.transitionConnection({
						type: 'hotSwap.complete',
						room: newRoom,
						endpoint,
						voiceServerRoom: raw.room ?? null,
						connectionId,
					});
				});
				this.clearHotSwapTimeout();
				onHotSwapComplete?.(newRoom, attemptId, guildId, channelId);
				await this.drainHotSwapQueue();
				try {
					previousRoom.disconnect(false);
				} catch (error) {
					logger.warn('Region hot-swap: failed to disconnect old room', {error});
				}
				releaseE2EEWorker(previousRoom);
				releaseSharedVoiceAudioContext(previousRoom);
				logger.debug('Region hot-swap: complete', {
					previousEndpoint: this.connectionState.voiceServerEndpoint,
					newEndpoint: endpoint,
				});
			})
			.catch((error) => {
				logger.error('Region hot-swap: failed to connect to new endpoint', {error, endpoint});
				onRoomClosed?.(newRoom, attemptId);
				try {
					newRoom.removeAllListeners();
					newRoom.disconnect();
				} catch (cleanupError) {
					logger.warn('Region hot-swap: failed disconnect after connect failure', {cleanupError});
				}
				if (this.connectionState.room !== newRoom) releaseSharedVoiceAudioContext(newRoom);
				if (
					!this.hotSwapState.inProgress ||
					this.hotSwapState.pendingRoom !== newRoom ||
					!this.isLatestConnectionAttempt(attemptId)
				) {
					return;
				}
				this.update(() => {
					this.transitionConnection({type: 'hotSwap.reset'});
				});
				holdVoiceMeshConversion(existingRoom, false);
				this.clearHotSwapTimeout();
				this.clearHotSwapQueue();
				logger.debug('Region hot-swap: keeping old room on previous endpoint');
			});
	}

	private async switchStageListener(
		raw: VoiceServerUpdateData,
		previousRoom: Room,
		attemptId: number,
		guildId: string | null,
		channelId: string,
		onRoomCreated: (room: Room, attemptId: number, guildId: string | null, channelId: string) => void,
		onHotSwapComplete?: (newRoom: Room, attemptId: number, guildId: string | null, channelId: string) => void,
		handlers?: FluxerVoiceHandlers,
	): Promise<void> {
		const keptLoss =
			this.stageListenerSwitch?.previousRoom === previousRoom
				? this.stageListenerSwitch.control.handOverPreviousLoss()
				: null;
		this.abortHotSwap();
		const lost = (): void => control.failed(new Error('The new stage listener session ended before the switch'));
		const live = (): boolean =>
			this.stageListenerSwitch?.control === control &&
			this.isLatestConnectionAttempt(attemptId) &&
			this.connectionState.room === previousRoom;
		const stageHandlers: FluxerVoiceHandlers | undefined =
			handlers === undefined
				? undefined
				: {
						...handlers,
						stagePromoted: (room, _channelId, promotion) => control.promoted(room, promotion),
						stageDemoted: (room) => control.demoted(room),
					};
		const control: FluxerVoiceStageListenerSwitch<Room> = new FluxerVoiceStageListenerSwitch<Room>({
			open: () =>
				createFluxerVoiceRoom(
					createRoomOptions(null, undefined).roomOptions,
					fluxerVoiceRoomTarget(raw, guildId, channelId, stageHandlers, () => control.nextRoom ?? control.switchedRoom),
					{
						regionId: raw.region_id ?? null,
						nativeDesktop: raw.native_desktop === true,
						stage: fluxerVoiceRoomStage(channelId, raw, stageHandlers),
						heldPlayout: {onFirstAudioDecoded: () => control.firstAudioDecoded()},
					},
				),
			admit: (room) => {
				if (!live()) return false;
				ownSharedVoiceAudioContext(room);
				this.update(() => {
					this.transitionConnection({type: 'hotSwap.start', pendingRoom: room, previousRoom});
				});
				room.once(RoomEvent.Disconnected, lost);
				logger.debug('Stage listener switch: connecting the new receive-only session', {
					channelId,
					connectionId: raw.connection_id,
				});
				return true;
			},
			connect: (room) => room.connect(raw.endpoint, raw.token, createRoomConnectOptions()),
			current: (room) => live() && this.hotSwapState.inProgress && this.hotSwapState.pendingRoom === room,
			releaseNextPlayout: (room) => holdFluxerVoiceRoomPlayout(room, false),
			holdPreviousPlayout: () => holdFluxerVoiceRoomPlayout(previousRoom, true),
			switched: (room) => {
				room.off(RoomEvent.Disconnected, lost);
				this.completeStageListenerSwitch(raw, control, previousRoom, room, attemptId, guildId, channelId, {
					onRoomCreated,
					onHotSwapComplete,
				});
			},
			abandoned: (end, error, room) => {
				if (this.stageListenerSwitch?.control === control) this.stageListenerSwitch = null;
				if (end === FluxerVoiceStageSwitchEnd.CANCELLED) return;
				fluxerVoiceLogger.warn('voice.fluxer_voice_stage_switch.failed', {
					end,
					error,
					outcome: room === null ? null : fluxerVoiceRoomEndNotice(room),
					channelId,
				});
			},
			dispose: (room) => this.disposeStageListenerRoom(room),
			promoted: (room, promotion) => handlers?.stagePromoted(room, channelId, promotion),
			demoted: (room) => handlers?.stageDemoted(room, channelId),
			schedule: (delayMs, run) => {
				const timeout = setTimeout(run, delayMs);
				return () => clearTimeout(timeout);
			},
		});
		this.stageListenerSwitch = {control, connectionId: raw.connection_id, previousRoom};
		if (keptLoss !== null) control.previousLost(keptLoss);
		await control.start();
	}

	absorbRoomDisconnect(room: Room, loss: () => void): boolean {
		const flight = this.stageListenerSwitch;
		if (flight !== null && flight.previousRoom === room) return flight.control.previousLost(loss);
		if (this.connectionState.room !== room) return false;
		const prepared = this.preparedServerMove;
		const superseded = this.heldMoveLoss;
		if (prepared === null && superseded === null) return false;
		logger.debug('Server move: the old room ended while the move keeps it, deferring its loss');
		if (prepared !== null) prepared.previousLoss = loss;
		else if (superseded !== null) superseded.loss = loss;
		return true;
	}

	private completeStageListenerSwitch(
		raw: VoiceServerUpdateData,
		control: FluxerVoiceStageListenerSwitch<Room>,
		previousRoom: Room,
		nextRoom: Room,
		attemptId: number,
		guildId: string | null,
		channelId: string,
		callbacks: {
			readonly onRoomCreated: (room: Room, attemptId: number, guildId: string | null, channelId: string) => void;
			readonly onHotSwapComplete?: (
				newRoom: Room,
				attemptId: number,
				guildId: string | null,
				channelId: string,
			) => void;
		},
	): void {
		if (this.stageListenerSwitch?.control === control) this.stageListenerSwitch = null;
		this.scheduleAudibleTimeout(attemptId, guildId, channelId, previousRoom);
		claimFluxerVoiceRoomNoiseState(nextRoom);
		callbacks.onRoomCreated(nextRoom, attemptId, guildId, channelId);
		previousRoom.removeAllListeners();
		this.update(() => {
			this.transitionConnection({
				type: 'hotSwap.complete',
				room: nextRoom,
				endpoint: raw.endpoint,
				voiceServerRoom: raw.room ?? null,
				connectionId: raw.connection_id,
			});
		});
		callbacks.onHotSwapComplete?.(nextRoom, attemptId, guildId, channelId);
		void this.drainHotSwapQueue();
		try {
			previousRoom.disconnect(false);
		} catch (error) {
			logger.warn('Stage listener switch: failed to disconnect the previous session', {error});
		}
		releaseSharedVoiceAudioContext(previousRoom);
		releaseFluxerVoiceRoomEngine(previousRoom);
		logger.debug('Stage listener switch: complete', {channelId, connectionId: raw.connection_id});
	}

	private disposeStageListenerRoom(room: Room): void {
		room.removeAllListeners();
		try {
			room.disconnect(false);
		} catch (error) {
			logger.warn('Stage listener switch: failed to disconnect the new session', {error});
		}
		releaseSharedVoiceAudioContext(room);
		releaseFluxerVoiceRoomEngine(room);
		if (this.hotSwapState.inProgress && this.hotSwapState.pendingRoom === room) {
			this.update(() => {
				this.transitionConnection({type: 'hotSwap.reset'});
			});
			this.clearHotSwapQueue();
		}
	}

	private async republishLocalTracks(oldRoom: Room, newRoom: Room): Promise<void> {
		const oldParticipant = oldRoom.localParticipant;
		const newParticipant = newRoom.localParticipant;
		if (!oldParticipant || !newParticipant) {
			logger.warn('Region hot-swap: missing participant for track republishing');
			return;
		}
		const isMeshConversion = isVoiceMeshRoom(oldRoom);
		const publications = selectLocalMediaPublicationsForConnectionRepublish(
			Array.from(oldParticipant.trackPublications.values()),
		).filter(
			(publication) =>
				!isMeshConversion ||
				(publication.source !== Track.Source.ScreenShare && publication.source !== Track.Source.ScreenShareAudio),
		);
		const errors: Array<{source: string; error: unknown}> = [];
		let codecPolicyFailure: Error | null = null;
		for (const publication of publications) {
			const track = publication.track as LocalTrack | undefined;
			if (!isReadyToRepublishTrack(track)) {
				logger.debug('Region hot-swap: skipping ended or missing track', {
					source: publication.source,
					trackSid: publication.trackSid,
				});
				continue;
			}
			try {
				logger.debug('Region hot-swap: republishing track', {
					source: publication.source,
					kind: track.kind,
				});
				const publishOptions = {
					...((publication as {options?: TrackPublishOptions}).options ?? {}),
					source: publication.source,
					name: publication.trackName,
				};
				const republished = await newParticipant.publishTrack(track.mediaStreamTrack, publishOptions);
				releaseCaptureWithRepublishedTrack(newParticipant, republished, track);
				const violation = publishOptions.videoCodec
					? findVideoPublishCodecPolicyViolation(publishOptions.videoCodec, republished.options?.videoCodec)
					: null;
				if (violation) {
					codecPolicyFailure = new Error(
						`Region hot-swap: ${publication.source} negotiated ${violation.negotiated} after requesting ${violation.requested}`,
					);
					break;
				}
			} catch (error) {
				errors.push({source: publication.source ?? 'unknown', error});
				logger.warn('Region hot-swap: failed to republish track', {
					source: publication.source,
					error,
				});
			}
		}
		if (codecPolicyFailure) throw codecPolicyFailure;
		const screenShareFailure = errors.find(
			(error) => error.source === Track.Source.ScreenShare || error.source === Track.Source.ScreenShareAudio,
		);
		if (screenShareFailure) {
			throw new Error(`Screen share track republish failed for ${screenShareFailure.source}`);
		}
		if (errors.length > 0 && errors.length === publications.length) {
			throw new Error(`All ${errors.length} track republications failed`);
		}
		if (errors.length > 0) {
			logger.warn('Region hot-swap: some tracks failed to republish', {
				total: publications.length,
				failed: errors.length,
			});
		}
	}

	abortHotSwap(): void {
		assert.ok(this.hotSwapOperationQueue.length <= 4096, 'abortHotSwap pre-condition: queue under cap');
		assert.ok(this.connectionSnapshot !== null, 'abortHotSwap pre-condition: connection snapshot present');
		this.stageListenerSwitch?.control.cancel();
		if (!this.hotSwapState.inProgress) return;
		const {pendingRoom, previousRoom} = this.hotSwapState;
		logger.debug('Aborting region hot-swap');
		if (pendingRoom) {
			try {
				pendingRoom.removeAllListeners();
				pendingRoom.disconnect(false);
			} catch (error) {
				logger.warn('Failed to disconnect pending hot-swap room', {error});
			}
			releaseSharedVoiceAudioContext(pendingRoom);
			releaseFluxerVoiceRoomEngine(pendingRoom);
		}
		this.update(() => {
			this.transitionConnection({type: 'hotSwap.abort'});
		});
		holdVoiceMeshConversion(previousRoom, false);
		this.clearHotSwapTimeout();
		this.clearHotSwapQueue();
	}

	markConnected(): void {
		assert.ok(this.connectionSnapshot !== null, 'markConnected pre-condition: connection snapshot present');
		const {guildId, channelId} = this.connectionState;
		assertNonEmptyString(channelId, 'markConnected pre-condition: channelId present');
		this.update(() => {
			this.transitionConnection({type: 'connection.connected'});
		});
		this.reconnect.setLastConnectedChannel(guildId, channelId);
		this.throttle.setInFlightConnect(false);
		this.reconnect.resetOnConnection();
		assert.ok(this.connectionState.connected, 'markConnected post-condition: connection state reflects connected');
		logger.debug('Connection established');
	}

	markDisconnected(reason: 'user' | 'error' | 'server' = 'user'): void {
		assertDisconnectReason(reason, 'markDisconnected.reason');
		this.stageListenerSwitch?.control.cancel();
		this.update(() => {
			this.transitionConnection({type: 'connection.disconnected', reason});
		});
		this.invalidateAttempt();
		this.throttle.setInFlightConnect(false);
		this.reconnect.setReconnectState(reason);
		logger.debug('Connection terminated', {reason});
	}

	markReconnecting(kind: VoiceConnectionReconnectKind = 'media'): void {
		assert.ok(this.connectionSnapshot !== null, 'markReconnecting pre-condition: connection snapshot present');
		this.update(() => {
			this.transitionConnection({type: 'connection.reconnecting', kind, at: performance.now()});
		});
		logger.debug('Connection reconnecting', {kind});
	}

	markSignalReconnecting(): void {
		this.update(() => {
			this.transitionConnection({type: 'connection.signalReconnecting', at: performance.now()});
		});
		logger.debug('Signalling reconnecting while media flows');
	}

	markReconnected(): void {
		assert.ok(this.connectionSnapshot !== null, 'markReconnected pre-condition: connection snapshot present');
		this.update(() => {
			this.transitionConnection({type: 'connection.reconnected'});
		});
		this.reconnect.resetOnConnection();
		logger.debug('Connection reconnected');
	}

	disconnectFromVoiceChannel(reason: 'user' | 'error' | 'server' = 'user'): void {
		assertDisconnectReason(reason, 'disconnectFromVoiceChannel.reason');
		this.closeConnection(reason);
		this.reconnect.setReconnectState(reason);
		logger.debug('Disconnected from voice channel', {reason});
	}

	private closeConnection(reason: 'user' | 'error' | 'server'): void {
		const {room} = this.connectionState;
		this.update(() => {
			this.isLocalDisconnecting = reason === 'user';
		});
		this.clearVoiceServerTimeout();
		this.abortHotSwap();
		this.closePreparedServerMove();
		if (room) this.endRoom(room);
		this.closeAbandonedRoom(room);
		this.update(() => {
			this.transitionConnection({type: 'connection.disconnected', reason});
		});
		this.invalidateAttempt();
		this.update(() => {
			this.isLocalDisconnecting = false;
		});
	}

	handleVoiceServerLost(connectionId: string): void {
		if (this.connectionState.connectionId !== connectionId) return;
		const {room, guildId, channelId} = this.connectionState;
		this.abortHotSwap();
		if (room) this.endRoom(room);
		this.update(() => {
			this.transitionConnection({type: 'voiceServer.lost'});
		});
		if (channelId !== null) {
			this.scheduleVoiceServerTimeout(guildId, channelId, LOST_VOICE_SERVER_TIMEOUT_MS);
		}
	}

	disconnectForChannelMove(adopt = false): void {
		assert.ok(this.connectionSnapshot !== null, 'disconnectForChannelMove pre-condition: connection snapshot present');
		const {room} = this.connectionState;
		const adopting = adopt && this.preparedServerMove?.ready === true;
		if (this.preparedServerMove !== null) this.preparedServerMove.previousLoss = null;
		this.heldMoveLoss = null;
		this.clearVoiceServerTimeout();
		this.abortHotSwap();
		if (room) this.endRoom(room);
		this.update(() => {
			this.transitionConnection({type: 'connection.disconnectForChannelMove', adopt: adopting});
		});
		this.invalidateAttempt();
		logger.debug('Disconnected for channel move (preserving connectionId)');
	}

	private disconnectRoomForTerminalUnload(room: Room | null, label: string): void {
		if (!room) return;
		try {
			this.endRoom(room);
			logger.debug('Terminal unload voice room disconnect requested', {label});
		} catch (error) {
			logger.warn('Terminal unload voice room disconnect failed', {label, error});
		}
	}

	private endRoom(room: Room): void {
		try {
			room.removeAllListeners();
			room.disconnect();
		} finally {
			releaseE2EEWorker(room);
			releaseSharedVoiceAudioContext(room);
			releaseFluxerVoiceRoomEngine(room);
		}
	}

	hasTerminalUnloadTransports(): boolean {
		assert.ok(this.connectionSnapshot !== null, 'hasTerminalUnloadTransports pre-condition: snapshot present');
		return hasAnyTerminalTransport({current: this.connectionState, hotSwap: this.hotSwapState});
	}

	disconnectTransportsForTerminalUnload(): void {
		assert.ok(
			this.connectionSnapshot !== null,
			'disconnectTransportsForTerminalUnload pre-condition: snapshot present',
		);
		this.stageListenerSwitch?.control.cancel();
		this.closePreparedServerMove();
		const {room} = this.connectionState;
		const {pendingRoom, previousRoom} = this.hotSwapState;
		this.clearVoiceServerTimeout();
		this.clearHotSwapTimeout();
		this.clearHotSwapQueue();
		this.disconnectRoomForTerminalUnload(pendingRoom, 'pending-hot-swap');
		if (previousRoom && previousRoom !== room && previousRoom !== pendingRoom) {
			this.disconnectRoomForTerminalUnload(previousRoom, 'previous-hot-swap');
		}
		this.disconnectRoomForTerminalUnload(room, 'current');
		this.throttle.setInFlightConnect(false);
		this.update(() => {
			this.isLocalDisconnecting = false;
			this.transitionConnection({type: 'connection.cleanup'});
		});
		this.invalidateAttempt();
	}

	markReconnectionAttempted(): void {
		assert.ok(this.reconnect !== null, 'markReconnectionAttempted pre-condition: reconnect policy present');
		this.reconnect.markAttempted();
	}

	forgetReconnectChannel(channelId: string): void {
		assertNonEmptyString(channelId, 'forgetReconnectChannel.channelId');
		this.reconnect.forgetChannel(channelId);
	}

	createGuardedHandler<T extends ReadonlyArray<unknown>>(
		attemptId: number,
		handler: (...args: T) => void | Promise<void>,
	): (...args: T) => void {
		assert.equal(typeof attemptId, 'number', 'createGuardedHandler.attemptId must be a number');
		assert.ok(Number.isFinite(attemptId), 'createGuardedHandler.attemptId must be finite');
		assert.equal(typeof handler, 'function', 'createGuardedHandler.handler must be a function');
		return (...args: T) => {
			if (!this.isLatestConnectionAttempt(attemptId)) {
				return;
			}
			try {
				const result = handler(...args);
				if (result && typeof (result as Promise<void>).catch === 'function') {
					void (result as Promise<void>).catch((error) => {
						logger.error('Guarded voice handler failed', {attemptId, error});
					});
				}
			} catch (error) {
				logger.error('Guarded voice handler failed', {attemptId, error});
			}
		};
	}

	resetConnectionState(): void {
		assert.ok(this.connectionSnapshot !== null, 'resetConnectionState pre-condition: snapshot present');
		this.abortHotSwap();
		this.closePreparedServerMove();
		this.update(() => {
			this.isLocalDisconnecting = false;
			this.transitionConnection({type: 'connection.reset'});
		});
		this.invalidateAttempt();
		this.throttle.setInFlightConnect(false);
	}

	clearInFlightConnect(): void {
		assert.ok(this.throttle !== null, 'clearInFlightConnect pre-condition: throttle present');
		this.throttle.setInFlightConnect(false);
	}

	private closeSupersededRoom({supersededRoom, releasedPrevious}: VoiceRoomSupersession<Room>): void {
		if (releasedPrevious !== null) this.disconnectPreviousRoom(releasedPrevious.room);
		if (supersededRoom === null) return;
		logger.info('Closing the voice room a newer VOICE_SERVER_UPDATE superseded before it connected');
		supersededRoom.removeAllListeners();
		supersededRoom.disconnect();
		releaseFluxerVoiceRoomEngine(supersededRoom);
	}

	private closeAbandonedRoom(closedRoom: Room | null): void {
		const {supersededRoom, releasedPrevious} = this.roomAttempts.abandon();
		if (releasedPrevious !== null && releasedPrevious.room !== closedRoom) {
			this.disconnectPreviousRoom(releasedPrevious.room);
		}
		if (supersededRoom === null) return;
		logger.info('Closing the voice room still connecting at teardown');
		supersededRoom.removeAllListeners();
		supersededRoom.disconnect();
		releaseFluxerVoiceRoomEngine(supersededRoom);
	}

	private abandonRoomAttempt(attempt: VoiceRoomAttempt<Room>): boolean {
		if (!this.roomAttempts.settle(attempt)) return false;
		this.releasePreviousRoom(attempt, false);
		return true;
	}

	private releasePreviousRoom(attempt: VoiceRoomAttempt<Room>, connected: boolean): void {
		const previous = attempt.takePrevious();
		if (previous === null) return;
		this.disconnectPreviousRoom(previous.room, connected ? previous.stopTracks : true);
	}

	abortConnection(): void {
		assert.ok(this.connectionSnapshot !== null, 'abortConnection pre-condition: snapshot present');
		this.clearVoiceServerTimeout();
		this.abortHotSwap();
		this.closePreparedServerMove();
		this.update(() => {
			this.isLocalDisconnecting = false;
			this.transitionConnection({type: 'connection.abort'});
		});
		this.invalidateAttempt();
		this.throttle.setInFlightConnect(false);
		logger.debug('Connection aborted due to gateway error');
	}

	noteHeldStageJoin(guildId: string | null, channelId: string): void {
		if (!isFluxerVoiceSwitchOn()) return;
		const state = this.connectionState;
		if (state.connected || state.guildId !== guildId || state.channelId !== channelId) return;
		if (this.voiceServerTimeoutSub === null) return;
		const attemptId = this.connectionSnapshot.context.connectionAttemptId;
		if (this.heldStageJoinAttemptId === attemptId) return;
		this.heldStageJoinAttemptId = attemptId;
		logger.debug('Stage join queued by the gateway, waiting for the voice server', {guildId, channelId});
		this.scheduleVoiceServerTimeout(guildId, channelId, HELD_STAGE_JOIN_TIMEOUT_MS);
	}

	private scheduleVoiceServerTimeout(
		guildId: string | null,
		channelId: string,
		timeoutMs = VOICE_SERVER_TIMEOUT_MS,
	): void {
		this.clearVoiceServerTimeout();
		this.voiceServerTimeoutSub = timer(timeoutMs).subscribe(() => {
			let didTimeout = false;
			let abandonedConnectionId: string | null = null;
			this.update(() => {
				if (
					this.connectionState.guildId === guildId &&
					this.connectionState.channelId === channelId &&
					!this.connectionState.connected
				) {
					logger.warn('Voice server timeout', {guildId, channelId});
					didTimeout = true;
					abandonedConnectionId = this.connectionState.connectionId;
					this.transitionConnection({type: 'voiceServer.timeout', guildId, channelId});
					this.invalidateAttempt();
					this.throttle.setInFlightConnect(false);
					this.reconnect.setReconnectState('error');
				}
			});
			if (didTimeout) {
				this.abandonedAfterTimeout = this.reconnect.canRetry(guildId, channelId) ? abandonedConnectionId : null;
				logger.debug('Sending voice state disconnect for abandoned voice connection after timeout', {
					guildId,
					channelId,
					connectionId: abandonedConnectionId,
				});
				sendVoiceStateDisconnect(guildId, abandonedConnectionId);
			}
		});
	}

	private selectServerUpdateDecision(
		raw: VoiceServerUpdateData,
		rejoin: VoiceConnectionRejoinTarget | null,
	): VoiceConnectionSettledServerUpdateDecision {
		return settleVoiceConnectionServerUpdateDecision(this.connectionSnapshot, raw, rejoin, (guildId, channelId) => {
			logger.info('Taking a VOICE_SERVER_UPDATE for the running rejoin back into its channel', {
				guildId,
				channelId,
				connectionId: raw.connection_id,
			});
			this.recoverConnectionExpectation(guildId, channelId, null);
			return this.connectionSnapshot;
		});
	}

	get holdsConnectingGrant(): boolean {
		return holdsConnectingVoiceServerGrant(this.connectionSnapshot, this.roomAttempts.pendingAttemptId);
	}

	get holdsStageJoin(): boolean {
		return this.heldStageJoinAttemptId === this.connectionSnapshot.context.connectionAttemptId;
	}

	private currentRoomEngine(attemptId: number, existingRoom: Room | null): VoiceRoomEngine | null {
		if (this.attemptRoomEngine?.attemptId === attemptId) return this.attemptRoomEngine.engine;
		return existingRoom !== null ? voiceRoomEngine(existingRoom) : null;
	}

	private disconnectPreviousRoom(previousRoom: Room | null, stopTracks = true): void {
		if (!previousRoom) return;
		try {
			const tracksToStop = stopTracks ? [] : this.getPreviousRoomNonScreenShareTracks(previousRoom);
			previousRoom.disconnect(stopTracks);
			this.stopPreviousRoomTracks(tracksToStop);
			logger.debug('Previous room disconnected', {stopTracks});
		} catch (error) {
			logger.warn('Failed to disconnect previous room', error);
		}
		releaseE2EEWorker(previousRoom);
		releaseSharedVoiceAudioContext(previousRoom);
		releaseFluxerVoiceRoomEngine(previousRoom);
	}

	private getPreviousRoomNonScreenShareTracks(previousRoom: Room): Array<LocalTrack> {
		const tracks: Array<LocalTrack> = [];
		previousRoom.localParticipant.trackPublications.forEach((publication) => {
			if (publication.source === Track.Source.ScreenShare || publication.source === Track.Source.ScreenShareAudio) {
				return;
			}
			if (publication.track) {
				tracks.push(publication.track);
			}
		});
		return tracks;
	}

	private stopPreviousRoomTracks(tracks: Array<LocalTrack>): void {
		for (const track of tracks) {
			try {
				track.stop();
			} catch (error) {
				logger.warn('Failed to stop previous room local track', {error});
			}
		}
	}

	private clearVoiceServerTimeout(): void {
		this.voiceServerTimeoutSub?.unsubscribe();
		this.voiceServerTimeoutSub = null;
		this.queuedJoinRetrySub?.unsubscribe();
		this.queuedJoinRetrySub = null;
	}

	scheduleQueuedJoinRetry(
		guildId: string | null,
		channelId: string,
		retryAfterMs: number,
		resend: () => void,
		giveUp: () => void,
	): void {
		const state = this.connectionState;
		if (state.connected || state.guildId !== guildId || state.channelId !== channelId) {
			logger.debug('Ignoring VOICE_JOIN_QUEUED for a connection that is not pending', {guildId, channelId});
			return;
		}
		const attemptId = this.connectionSnapshot.context.connectionAttemptId;
		const retries = this.queuedJoinRetries.attemptId === attemptId ? this.queuedJoinRetries.count + 1 : 1;
		this.queuedJoinRetries = {attemptId, count: retries};
		if (retries > QUEUED_JOIN_MAX_RETRIES) {
			logger.warn('Voice join stayed queued too long, giving up', {guildId, channelId, retries});
			this.clearVoiceServerTimeout();
			giveUp();
			return;
		}
		const baseDelay = Math.max(0, Math.min(retryAfterMs, QUEUED_JOIN_MAX_RETRY_MS));
		const jitter = Math.floor(Math.random() * Math.max(QUEUED_JOIN_MIN_JITTER_MS, baseDelay / 2));
		this.clearVoiceServerTimeout();
		logger.debug('Voice join queued, retrying later', {guildId, channelId, delayMs: baseDelay + jitter});
		this.queuedJoinRetrySub = timer(baseDelay + jitter).subscribe(() => {
			this.queuedJoinRetrySub = null;
			const current = this.connectionState;
			if (
				!this.isLatestConnectionAttempt(attemptId) ||
				current.connected ||
				current.guildId !== guildId ||
				current.channelId !== channelId
			) {
				return;
			}
			this.scheduleVoiceServerTimeout(guildId, channelId);
			resend();
		});
	}

	private clearHotSwapTimeout(): void {
		this.hotSwapTimeoutSub?.unsubscribe();
		this.hotSwapTimeoutSub = null;
	}

	cleanup(): void {
		assert.ok(this.connectionSnapshot !== null, 'cleanup pre-condition: snapshot present');
		assert.ok(this.hotSwapOperationQueue.length <= 4096, 'cleanup pre-condition: queue under cap');
		const {room} = this.connectionState;
		this.clearVoiceServerTimeout();
		this.abortHotSwap();
		this.closePreparedServerMove();
		if (room) this.endRoom(room);
		this.update(() => {
			this.isLocalDisconnecting = false;
			this.transitionConnection({type: 'connection.cleanup'});
		});
		this.throttle.reset();
		this.invalidateAttempt();
		this.reconnect.cleanup();
		logger.debug('Cleanup complete');
	}
}

export default new VoiceEngineV2AppConnectionHostAdapter();
