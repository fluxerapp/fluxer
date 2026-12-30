// SPDX-License-Identifier: AGPL-3.0-or-later

import Config from '@app/features/app/config/Config';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import AuthSession from '@app/features/auth/state/AuthSession';
import InputKeybind from '@app/features/input/state/InputKeybind';
import {getProtectedLocalStorage} from '@app/features/platform/state/ProtectedWebStorage';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {getClientInfoSync} from '@app/features/platform/utils/ClientInfo';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {getNativePlatformSync} from '@app/features/ui/utils/NativeUtils';
import Users from '@app/features/user/state/Users';
import type {VideoCodec} from '@app/features/voice/call/CallModel';
import {selectChannelVoiceMembers} from '@app/features/voice/engine/ChannelVoiceMembers';
import {watchFluxerVoiceDeepFilterModule} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceDeepFilterModule';
import {
	noteFluxerVoiceScreenEncoder,
	showFluxerVoiceLocalVideoEncodeFailed,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceEncoderNotice';
import FluxerVoiceGoLive from '@app/features/voice/engine/fluxer_voice/FluxerVoiceGoLive';
import {fluxerVoiceIdentityTransport} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceIdentityTransport';
import {noteFluxerVoiceNoiseFallback} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceNoiseNotice';
import {
	protectedDAVEIdentityDatabase,
	registerFluxerVoiceRoom,
	setFluxerVoiceMeshUnreachable,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {
	fluxerVoiceStreamTargets,
	subscribeFluxerVoiceStreamTargets,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceStreamTargets';
import {showFluxerVoiceOwnStreamEnded} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceStreamWatchNotice';
import {isPushToTalkActiveFromAppState} from '@app/features/voice/engine/VoiceAudioControls';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import {
	getSharedVoiceAudioContext,
	getVoiceAudioContextOutputNode,
} from '@app/features/voice/engine/VoiceSharedAudioContext';
import {fluxerVoiceStreamWatchLivePath} from '@app/features/voice/engine/VoiceStreamWatchState';
import CallMediaPrefs from '@app/features/voice/state/CallMediaPrefs';
import CallState from '@app/features/voice/state/CallState';
import VoiceCallViewPresence from '@app/features/voice/state/VoiceCallViewPresence';
import VoiceGalleryView from '@app/features/voice/state/VoiceGalleryView';
import VoiceP2pConsent from '@app/features/voice/state/VoiceP2pConsent';
import VoiceSavedIdentity, {noteDeviceVoiceIdentitySaved} from '@app/features/voice/state/VoiceSavedIdentity';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import {getVoiceChannelPermissions} from '@app/features/voice/utils/VoicePermissionUtils';
import {resolveFluxerVoiceCaptureFromState} from '@app/features/voice/utils/VoiceProcessingProfile';
import Window from '@app/features/window/state/Window';
import type {VoiceFluxerVoiceOutcomeReportRequest} from '@fluxer/schema/src/domains/voice/VoiceFluxerVoiceOutcomeReportSchemas';
import {NsMode} from '@fluxer/voice_client/policy';
import type {
	FluxerVoiceCallView,
	FluxerVoiceCallViewSource,
	FluxerVoiceCaptureProcessing,
	FluxerVoiceLiveVideoCapSource,
	FluxerVoiceMediaRoom,
	FluxerVoiceMediaRoomFactory,
	FluxerVoiceMembersExpectedSource,
	FluxerVoiceOutcomeReport,
	FluxerVoicePrioritySpeakerSource,
	FluxerVoicePushToTalkSource,
	FluxerVoiceReportClient,
	FluxerVoiceSelfDeafSource,
	FluxerVoiceTargetOptions,
	NativeScreenWindowShown,
} from '@fluxer/voice_client/room';
import {
	type FluxerVoiceStageJoin,
	type FluxerVoiceStagePromotion,
	FluxerVoiceStagePublishGate,
	type FluxerVoiceStageVoiceState,
	VoiceConnectStep,
	voiceConnectTimeline,
} from '@fluxer/voice_client/support';
import {compareStructural, observable, runInAction} from 'mobx';

const FLUXER_VOICE_APP_VIDEO_CODECS: ReadonlyArray<VideoCodec> = ['vp8', 'h264', 'vp9', 'av1', 'h265'];

export type FluxerVoiceRoomTarget = Omit<
	FluxerVoiceTargetOptions,
	| 'identityPersistence'
	| 'staticClientSessionId'
	| 'identityTransport'
	| 'privacy'
	| 'streamWatch'
	| 'quality'
	| 'migration'
	| 'direct'
	| 'directEnabled'
	| 'engine'
	| 'onEnhancedNoiseAvailability'
	| 'onNoiseSuppressionFallback'
	| 'onVideoCodecChanged'
	| 'onHandshake'
	| 'onConnectMark'
	| 'onMediaFamily'
	| 'mediaProtection'
	| 'receiveOnly'
	| 'packetPriority'
>;

export interface FluxerVoiceRoomStage<R extends object> {
	readonly join: FluxerVoiceStageJoin;
	readonly ownVoiceState: () => FluxerVoiceStageVoiceState | null;
	readonly promoted: (room: R, promotion: FluxerVoiceStagePromotion) => void;
	readonly demoted: (room: R) => void;
}

export interface FluxerVoiceRoomHeldPlayout {
	readonly onFirstAudioDecoded: () => void;
}

export interface FluxerVoiceRoomGrant<R extends object> {
	readonly regionId: string | null;
	readonly nativeDesktop: boolean;
	readonly stage: FluxerVoiceRoomStage<R> | null;
	readonly heldPlayout: FluxerVoiceRoomHeldPlayout | null;
}

export interface FluxerVoiceRoomMountEvents {
	readonly connected: () => void;
	readonly disconnected: () => void;
}

export type FluxerVoiceRoomMount<R extends object> = (
	rooms: FluxerVoiceMediaRoomFactory,
	events: FluxerVoiceRoomMountEvents,
) => R;

export function loadFluxerVoiceClient(): Promise<typeof import('@fluxer/voice_client/room')> {
	return import(/* webpackChunkName: "fluxer-voice" */ '@fluxer/voice_client/room').then((client) => {
		client.setFluxerVoiceNativeGrantStorage(getProtectedLocalStorage());
		return client;
	});
}

const fluxerVoicePrewarmLogger = new Logger('FluxerVoice');

export function prewarmFluxerVoiceClient(): void {
	loadFluxerVoiceClient().then(
		({prewarmFluxerVoice}) =>
			prewarmFluxerVoice(
				window.electron ?? null,
				fluxerVoicePrewarmLogger,
				resolveFluxerVoiceCaptureFromState(VoiceSettings).noiseMode === NsMode.DEEP_FILTER,
			),
		() => {},
	);
}

export function noteFluxerVoiceClientGrant(nativeDesktop: boolean): void {
	loadFluxerVoiceClient().then(
		({noteFluxerVoiceNativeGrant}) =>
			noteFluxerVoiceNativeGrant(window.electron ?? null, nativeDesktop, fluxerVoicePrewarmLogger),
		() => {},
	);
}

export async function mountFluxerVoiceRoom<R extends object>(
	target: FluxerVoiceRoomTarget,
	grant: FluxerVoiceRoomGrant<R>,
	mount: FluxerVoiceRoomMount<R>,
): Promise<R> {
	const {
		AudioSource,
		DAVEIdentityPersistence,
		DAVEIdentityStore,
		FluxerVoiceDirectView,
		FluxerVoiceMigration,
		FluxerVoiceMoveOutcome,
		FluxerVoiceOutcomeReporter,
		FluxerVoicePrivacy,
		FluxerVoiceQuality,
		FluxerVoiceSender,
		FluxerVoiceStreamWatch,
		FluxerVoiceConnectMark,
		mediaProtectionForJoin,
		createFluxerVoiceTarget,
		fluxerVoiceEngineDiagnostic,
		fluxerVoiceRoomFactory,
		fluxerVoiceNativeFailure,
		FluxerVoiceEngineKind,
		FluxerVoiceNativeHostMark,
		fluxerVoicePrewarmState,
		loadFluxerVoiceCodecs,
		nativeScreenShareFactory,
		selectFluxerVoiceEngine,
		windowShownNativeScreenEnvironment,
		FluxerVoiceAssets,
	} = await loadFluxerVoiceClient();
	voiceConnectTimeline.mark(VoiceConnectStep.CLIENT_LOADED);
	voiceConnectTimeline.noteMediaWorker(fluxerVoicePrewarmState());
	const codecsLoad = loadFluxerVoiceCodecs().then((loaded) => {
		voiceConnectTimeline.mark(VoiceConnectStep.CODECS_READY);
		return loaded;
	});
	codecsLoad.catch(() => {});
	const engine = await selectFluxerVoiceEngine(
		{
			electron: window.electron ?? null,
			connectionId: target.connectionId,
			nativeDesktop: grant.nativeDesktop,
			onNativeHost: (mark) =>
				voiceConnectTimeline.mark(
					mark === FluxerVoiceNativeHostMark.PORT
						? VoiceConnectStep.NATIVE_HOST_PORT
						: VoiceConnectStep.NATIVE_HOST_READY,
				),
		},
		target.logger,
	);
	voiceConnectTimeline.mark(VoiceConnectStep.ENGINE_SELECTED);
	let enhancedNoise: boolean | null = null;
	let deepFilterSuspended = false;
	if (engine.kind === FluxerVoiceEngineKind.NATIVE) {
		voiceConnectTimeline.mark(VoiceConnectStep.NATIVE_HOST_OPEN);
		enhancedNoise = engine.capabilities.enhancedNoise !== 'unavailable';
		voiceConnectTimeline.noteNativeHost(engine.origin);
	}
	const stage = grant.stage;
	const heldPlayout = grant.heldPlayout;
	const playoutHeld = observable.box(heldPlayout !== null);
	let stageRoom: R | null = null;
	let voiceRooms: FluxerVoiceMediaRoomFactory | null = null;
	const stageGate =
		stage === null
			? null
			: new FluxerVoiceStagePublishGate(stage.join, target.connectionId, {
					setReceiveOnly: (receiveOnly) => {
						if (stageRoom !== null) voiceRooms?.current()?.setReceiveOnly(receiveOnly);
					},
					promoted: (promotion) => {
						if (stageRoom !== null) stage.promoted(stageRoom, promotion);
					},
					demoted: () => {
						if (stageRoom !== null) stage.demoted(stageRoom);
					},
				});
	let stopStage: (() => void) | null = null;
	let stopDirectConsent: (() => void) | null = null;
	const direct = new FluxerVoiceDirectView();
	const stopMeshUnreachable = direct.subscribe(() => {
		const snapshot = direct.snapshot;
		setFluxerVoiceMeshUnreachable(
			snapshot.mode === 'mesh'
				? snapshot.links.filter((link) => link.state === 'unreachable').map((link) => link.connectionId)
				: [],
		);
	});
	let reporter: InstanceType<typeof FluxerVoiceOutcomeReporter> | null = null;
	let released = false;
	const noiseOwner: object = {};
	const claimNoiseState = (): void => {
		if (released) return;
		NoiseSuppressionAvailability.claimNoiseState(noiseOwner, enhancedNoise);
		noteFluxerVoiceNoiseFallback(noiseOwner, deepFilterSuspended);
	};
	const deepFilterModule =
		engine.kind === FluxerVoiceEngineKind.NATIVE
			? null
			: watchFluxerVoiceDeepFilterModule(FluxerVoiceAssets.deepFilterModelUrl, target.capture, target.logger);
	const releaseEngine = (): void => {
		if (released) return;
		released = true;
		deepFilterModule?.stop();
		NoiseSuppressionAvailability.releaseNoiseState(noiseOwner);
		reporter?.end();
		stopStage?.();
		stopStage = null;
		stopDirectConsent?.();
		stopDirectConsent = null;
		stopMeshUnreachable();
		setFluxerVoiceMeshUnreachable([]);
		direct.dispose();
		stageGate?.dispose();
		if (engine.kind !== FluxerVoiceEngineKind.NATIVE) return;
		engine.hosts.release();
	};
	try {
		const codecs = await codecsLoad;
		const staticClientSessionId = AuthSession.staticClientSessionId;
		const identityPersistence =
			VoiceSavedIdentity.enabled && staticClientSessionId !== null
				? DAVEIdentityPersistence.DEVICE
				: DAVEIdentityPersistence.EPHEMERAL;
		if (identityPersistence === DAVEIdentityPersistence.DEVICE) noteDeviceVoiceIdentitySaved();
		const encodeCodecs = FLUXER_VOICE_APP_VIDEO_CODECS.filter((codec) =>
			codecs.some((offered) => offered.type === 'video' && offered.encode && offered.name.toLowerCase() === codec),
		);
		const videoCodecVersion = observable.box(0);
		const privacy = new FluxerVoicePrivacy({
			localKey: {userId: target.userId, sessionId: target.connectionId},
			identityOwnerKey: target.identityOwnerKey,
			store: new DAVEIdentityStore({persistence: identityPersistence, database: protectedDAVEIdentityDatabase}),
			logger: target.logger,
		});
		const streamScope = {guildId: target.guildId, channelId: target.channelId, connectionId: target.connectionId};
		const streamWatch = new FluxerVoiceStreamWatch({
			readViewerStreamKeys: fluxerVoiceStreamWatchLivePath.keys,
			writeViewerStreamKeys: fluxerVoiceStreamWatchLivePath.write,
			endWatch: fluxerVoiceStreamWatchLivePath.end,
			targets: () => fluxerVoiceStreamTargets(streamScope),
			subscribeTargets: (listener) => subscribeFluxerVoiceStreamTargets(streamScope, listener),
			pingStream: (streamKey) => FluxerVoiceGoLive.ping(streamKey),
		});
		privacy.attachStreams(streamWatch);
		const quality = new FluxerVoiceQuality();
		const qualityVersion = observable.box(0);
		quality.subscribe(() => runInAction(() => qualityVersion.set(qualityVersion.get() + 1)));
		const identityThisCallOnly = observable.box(false);
		const mediaConnecting = observable.box(false);
		const captureProcessing = observable.box<FluxerVoiceCaptureProcessing | null>(null, {deep: false});
		const prioritySpeakers = observable.box<ReadonlyArray<string>>([], {deep: false});
		const migration = new FluxerVoiceMigration(target.connectionId);
		const regionId = observable.box(grant.regionId);
		migration.subscribe(() => {
			const owner = migration.owner;
			const relocated = migration.moves.some((move) => move.outcome !== FluxerVoiceMoveOutcome.FAILED);
			if (relocated && owner?.regionId != null && owner.regionId !== regionId.get()) {
				runInAction(() => regionId.set(owner.regionId));
			}
		});
		const screenEncoderMode = VoiceSettings.getScreenShareEncoderMode();
		const hardwareScreenCodecs: ReadonlySet<string> = new Set(
			engine.kind === FluxerVoiceEngineKind.NATIVE
				? engine.capabilities.screenEncoders.filter((encoder) => encoder.hardware).map(({codec}) => codec)
				: [],
		);
		const rooms = fluxerVoiceRoomFactory(
			createFluxerVoiceTarget(
				{
					...target,
					capture: deepFilterModule?.capture ?? target.capture,
					identityPersistence,
					staticClientSessionId,
					identityTransport: fluxerVoiceIdentityTransport,
					privacy,
					quality,
					migration,
					direct,
					directEnabled: stage === null,
					engine,
					onEnhancedNoiseAvailability: (available) => {
						if (enhancedNoise !== null) enhancedNoise = available;
						NoiseSuppressionAvailability.settleNativeEnhancedNoise(noiseOwner, available);
					},
					onNoiseSuppressionFallback: (active) => {
						deepFilterSuspended = active;
						noteFluxerVoiceNoiseFallback(noiseOwner, active);
					},
					screenEncoderMode,
					onVideoCodecChanged: () => runInAction(() => videoCodecVersion.set(videoCodecVersion.get() + 1)),
					onHandshake: () => voiceConnectTimeline.beginHandshake(),
					onConnectMark: (mark) => {
						voiceConnectTimeline.markHandshake(mark);
						if (mark === FluxerVoiceConnectMark.READY) runInAction(() => mediaConnecting.set(true));
						if (mark === FluxerVoiceConnectMark.CONNECTED) runInAction(() => mediaConnecting.set(false));
						if (mark === FluxerVoiceConnectMark.FIRST_AUDIO_DECODED) heldPlayout?.onFirstAudioDecoded();
					},
					onMediaFamily: (family) => voiceConnectTimeline.noteDialFamily(family),
					mediaProtection: mediaProtectionForJoin(stage !== null, stage?.join.role ?? null),
					receiveOnly: () => stageGate?.receiveOnly ?? false,
					hasRemoteMembers: () => hasRemoteVoiceMembers(target.guildId, target.channelId),
					packetPriority: () => VoiceSettings.qosHighPacketPriority,
				},
				codecs,
			),
			{
				callView: fluxerVoiceCallViewSource(target.channelId),
				liveVideoCap: FLUXER_VOICE_LIVE_VIDEO_CAP,
				prioritySpeaker: fluxerVoicePrioritySpeakerSource(target.channelId),
				pushToTalk: FLUXER_VOICE_PUSH_TO_TALK,
				selfDeaf: fluxerVoiceSelfDeafSource(target.connectionId),
				membersExpected: fluxerVoiceMembersExpectedSource(target.guildId, target.channelId),
				playoutHeld: {
					current: () => playoutHeld.get(),
					subscribe: (listener) => safeReaction(() => playoutHeld.get(), listener),
				},
				streams: streamWatch,
				onOwnStreamEnded: showFluxerVoiceOwnStreamEnded,
				onLocalIdentityUnsaved: () => runInAction(() => identityThisCallOnly.set(true)),
				onCaptureProcessing: (processing) => runInAction(() => captureProcessing.set(processing)),
				onPrioritySpeakers: (identities) => runInAction(() => prioritySpeakers.set(identities)),
				onLocalVideoEncodeFailed: showFluxerVoiceLocalVideoEncodeFailed,
				onScreenEncoder: (report) =>
					noteFluxerVoiceScreenEncoder(report, screenEncoderMode, hardwareScreenCodecs.has(report.codec)),
			},
		);
		voiceRooms = rooms;
		const current = (): FluxerVoiceMediaRoom | null => rooms.current();
		let sessionReporter: InstanceType<typeof FluxerVoiceOutcomeReporter> | null = null;
		const room = mount(rooms, {
			connected: () => sessionReporter?.noteConnected(),
			disconnected: () => runInAction(() => mediaConnecting.set(false)),
		});
		sessionReporter = new FluxerVoiceOutcomeReporter({
			connectionId: target.connectionId,
			choice: engine,
			nativeFailure: fluxerVoiceNativeFailure,
			outcome: rooms.outcome,
			client: fluxerVoiceReportClient(),
			qoe: () => current()?.fluxerVoiceCallQoe ?? null,
			send: sendFluxerVoiceOutcomeReport,
		});
		reporter = sessionReporter;
		voiceConnectTimeline.mark(VoiceConnectStep.ROOM_CREATED);
		registerFluxerVoiceRoom(room, {
			regionId: () => regionId.get(),
			migration,
			engine: fluxerVoiceEngineDiagnostic(engine),
			releaseEngine,
			claimNoiseState,
			privacy: stageGate === null ? privacy : null,
			direct: stageGate === null ? direct : null,
			stageRole: () => stageGate?.role ?? null,
			voiceRoom: current,
			sessionDiagnostics: () => current()?.fluxerVoiceSessionDiagnostics ?? null,
			stats: () => current()?.fluxerVoiceStats ?? null,
			captureProcessing: () => captureProcessing.get(),
			nativeCapture: engine.kind === FluxerVoiceEngineKind.NATIVE,
			localSpeaking: () => current()?.localMicrophoneSpeaking ?? false,
			prioritySpeakers,
			outcome: rooms.outcome,
			setPan: (identity, pan) => current()?.setRemotePan(identity, pan),
			setRemoteVolume: (identity, screenAudio, volume, muted) =>
				current()?.setRemoteVolume(
					identity,
					screenAudio ? AudioSource.SCREEN_AUDIO : AudioSource.MICROPHONE,
					volume,
					muted,
				),
			silenceOutbound: () => current()?.silenceOutbound(),
			playoutContext: () => (engine.kind === FluxerVoiceEngineKind.NATIVE ? null : getSharedVoiceAudioContext()),
			rejoin: () => current()?.requestRejoin(),
			holdPlayout: (held) => runInAction(() => playoutHeld.set(held)),
			holdCapture: (held) => current()?.setCaptureHeld(held),
			setOutputDevice: (deviceId) => {
				current()
					?.setOutputDevice(deviceId)
					.catch((error: unknown) => target.logger.warn('voice.fluxer_voice_output_device.failed', {error}));
			},
			setStreamsOutputDevice: (deviceId) => {
				current()
					?.setStreamsOutputDevice(deviceId)
					.catch((error: unknown) => target.logger.warn('voice.fluxer_voice_streams_output_device.failed', {error}));
			},
			encodeCodecs,
			screenCodec: () => {
				videoCodecVersion.get();
				return current()?.fluxerVoiceScreenCodec ?? null;
			},
			streamWatch,
			quality,
			qualityVersion,
			identityThisCallOnly,
			mediaConnecting,
			nativeScreenShare:
				engine.kind === FluxerVoiceEngineKind.NATIVE
					? nativeScreenShareFactory(
							engine.capabilities.screenEncoders,
							windowShownNativeScreenEnvironment(WINDOW_ON_SCREEN),
							screenEncoderMode,
						)
					: null,
			nativeHardwareEncoders:
				engine.kind === FluxerVoiceEngineKind.NATIVE ? (engine.capabilities.hardwareEncoders ?? []) : null,
			showLocalVideoPreviews: (video) => current()?.showLocalPreviews(video) ?? (() => {}),
			presentRemoteVideo: (identity, source, ownerDocument, listener) =>
				current()?.presentRemoteVideo(identity, source, ownerDocument, listener) ?? (() => {}),
			senderHandle: (sender) => (sender instanceof FluxerVoiceSender ? sender : null),
			watchLoweredFrameRate: (sender, listener) => {
				const reset = (): void => listener(null);
				sender.on('rateLowered', listener);
				sender.on('rateReset', reset);
				return () => {
					sender.off('rateLowered', listener);
					sender.off('rateReset', reset);
				};
			},
		});
		stopDirectConsent = safeReaction(
			() => ({
				consent: VoiceP2pConsent.isAgreed(target.channelId),
				relayOnly: VoiceP2pConsent.relayOnly,
				seq: VoiceP2pConsent.seq,
			}),
			({consent, relayOnly, seq}) => direct.setConsent(consent, relayOnly, seq),
			{fireImmediately: true, equals: compareStructural},
		);
		if (stage !== null && stageGate !== null) {
			stageRoom = room;
			stopStage = safeReaction(
				() => stage.ownVoiceState(),
				(state) => stageGate.observe(state),
				{fireImmediately: true},
			);
		}
		return room;
	} catch (error) {
		releaseEngine();
		throw error;
	}
}

const fluxerVoiceReportLogger = new Logger('FluxerVoiceOutcomeReport');

function fluxerVoiceReportClient(): FluxerVoiceReportClient {
	const platform = getNativePlatformSync();
	return {
		os: platform === 'unknown' ? 'other' : platform,
		appVersion: Config.BUILD_VERSION,
		desktopVersion: getClientInfoSync().desktopVersion ?? null,
	};
}

function sendFluxerVoiceOutcomeReport(report: FluxerVoiceOutcomeReport): void {
	const body: VoiceFluxerVoiceOutcomeReportRequest = report;
	http.post(Endpoints.VOICE_FLUXER_VOICE_OUTCOME_REPORTS, {body}).catch((error: unknown) => {
		fluxerVoiceReportLogger.debug('Dropped the fluxer_voice outcome report', {error});
	});
}

function fluxerVoiceCallViewSource(channelId: string): FluxerVoiceCallViewSource {
	const current = (): FluxerVoiceCallView | null =>
		VoiceCallViewPresence.isShown(channelId)
			? {
					hiddenVideoUserIds: new Set(CallMediaPrefs.disabledVideoUserIds()),
					focusedVideo: VoiceGalleryView.focusedVideo,
					onScreenVideo: VoiceGalleryView.onScreenVideo,
					pageSize: VoiceGalleryView.pageSize,
				}
			: null;
	return {
		current,
		subscribe: (listener) =>
			safeReaction(
				() => [
					VoiceCallViewPresence.isShown(channelId),
					...CallMediaPrefs.disabledVideoUserIds(),
					VoiceGalleryView.focusedVideo,
					VoiceGalleryView.onScreenVideo,
					VoiceGalleryView.pageSize,
				],
				listener,
				{equals: compareStructural},
			),
	};
}

const FLUXER_VOICE_LIVE_VIDEO_CAP: FluxerVoiceLiveVideoCapSource = Object.freeze({
	current: () => VoiceSettings.getMaxLiveVideos(),
	subscribe: (listener: () => void) => safeReaction(() => VoiceSettings.getMaxLiveVideos(), listener),
});

function fluxerVoicePrioritySpeakerSource(channelId: string): FluxerVoicePrioritySpeakerSource {
	const current = (): boolean =>
		InputKeybind.prioritySpeakerHeld && getVoiceChannelPermissions(channelId)?.canPrioritySpeaker === true;
	return {
		current,
		subscribe: (listener) => safeReaction(current, listener),
	};
}

const FLUXER_VOICE_PUSH_TO_TALK: FluxerVoicePushToTalkSource = Object.freeze({
	current: isPushToTalkActiveFromAppState,
	subscribe: (listener: () => void) => safeReaction(isPushToTalkActiveFromAppState, listener),
});

const WINDOW_ON_SCREEN: NativeScreenWindowShown = Object.freeze({
	hosts: (element: HTMLMediaElement) => element.ownerDocument === document,
	shown: () => Window.onScreen,
	subscribe: (listener: () => void) => safeReaction(() => Window.onScreen, listener),
});

function fluxerVoiceSelfDeafSource(connectionId: string): FluxerVoiceSelfDeafSource {
	const current = (): boolean => getEffectiveAudioState({connectionId}).effectiveDeaf;
	return {
		current,
		subscribe: (listener) => safeReaction(current, listener),
	};
}

function hasRemoteVoiceMembers(guildId: string | null, channelId: string): boolean {
	return selectChannelVoiceMembers(channelId, guildId).some((member) => !member.isSelf);
}

function fluxerVoiceMembersExpectedSource(guildId: string | null, channelId: string): FluxerVoiceMembersExpectedSource {
	const current = (): boolean => {
		const currentUserId = Users.currentUserId;
		const ringing = CallState.getCall(channelId)?.ringing ?? [];
		return ringing.some((userId) => userId !== currentUserId) || hasRemoteVoiceMembers(guildId, channelId);
	};
	return {
		current,
		subscribe: (listener) => safeReaction(current, listener),
	};
}

export type FluxerVoiceCaptureTargetOptions = Pick<
	FluxerVoiceTargetOptions,
	'referenceTapNode' | 'capture' | 'onEnhancedNoiseFailed' | 'onDeepFilterPending'
>;

export function fluxerVoiceCaptureTargetOptions(): FluxerVoiceCaptureTargetOptions {
	const current = () => resolveFluxerVoiceCaptureFromState(VoiceSettings);
	return {
		referenceTapNode: getVoiceAudioContextOutputNode,
		capture: {
			current,
			subscribe: (listener) => safeReaction(current, listener, {equals: compareStructural}),
		},
		onEnhancedNoiseFailed: (stage) =>
			NoiseSuppressionAvailability.markBackendFailed('deep_filter', stage === 'load' ? 'build' : 'runtime', Date.now()),
		onDeepFilterPending: (pending) => NoiseSuppressionAvailability.setDeepFilterPending(pending),
	};
}
