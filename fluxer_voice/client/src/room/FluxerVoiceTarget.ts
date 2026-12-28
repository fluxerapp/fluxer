// SPDX-License-Identifier: AGPL-3.0-or-later

import type {DAVEIdentityPersistence} from '../e2ee/DAVEIdentityStore';
import type {DaveIdentityTransport} from '../e2ee/DaveIdentityTransport';
import type {FluxerVoicePrivacy} from '../e2ee/FluxerVoicePrivacy';
import {LocalSendStreamType} from '../internal/MediaBridgeProtocolTypes';
import {MAX_VIDEO_BITRATE_BPS, MAX_VIDEO_FRAME_RATE} from '../internal/VideoCaptureLimits';
import {type ClientCoreAssets, type MediaProtection, NsMode} from '../media/core/ClientCoreBinding';
import {
	type FluxerVoiceEngineChoice,
	FluxerVoiceEngineKind,
	FluxerVoicePrewarmPath,
	prewarmFluxerVoiceEngine,
} from '../media/EngineSelection';
import {FluxerVoiceMediaPump} from '../media/FluxerVoiceMediaPump';
import {
	type MediaAddressFamily,
	type MediaPumpCapabilities,
	type MediaPumpChannel,
	type NoiseStageFailure,
	nativeMediaPumpCapabilities,
	WEB_MEDIA_PUMP_CAPABILITIES,
} from '../media/MediaPumpProtocol';
import {type MediaWorkerPrewarmState, mediaWorkerPrewarm} from '../media/MediaWorkerPrewarm';
import {NativeScreenEncoderMode, nativeScreenEncodersForMode} from '../media/NativeScreenShare';
import {
	cameraBackupRung,
	cameraSimulcastLadder,
	SimulcastLayerRID,
	screenSimulcastLadder,
} from '../media/ScreenShareCodecNegotiationCore';
import type {VoiceInputContexts} from '../media/VoiceAudioContexts';
import {videoEncoderSupported, webVideoDecoderConfig, webVideoEncoderConfig} from '../media/WebCodecsVideoConfig';
import {
	buildVoiceVideoCodecParameters,
	type CodecParameters,
	VoiceCodecAdvertisementValidation,
	voiceVideoCodecFromName,
} from '../protocol/VoiceCodecConfig';
import {
	VOICE_OPUS_CODEC_PARAMETERS,
	VOICE_VIDEO_CODEC_ORDER,
	VOICE_VIDEO_CODEC_PROTOCOL_TABLE,
	type VoiceVideoCodecInternalName,
} from '../protocol/VoiceCodecContract.generated';
import {VoiceCameraCodecContract} from '../protocol/VoiceOpcode.generated';
import {type StreamParameters, VoiceVideoSource} from '../protocol/VoiceProtocol';
import {decodeVoiceQosClaim, type VoiceQosClaim} from '../protocol/VoiceQos';
import type {FluxerVoiceDirectView} from '../session/FluxerVoiceDirect';
import type {FluxerVoiceMigration} from '../session/FluxerVoiceMigration';
import type {FluxerVoiceQuality} from '../session/FluxerVoiceQuality';
import {
	type FluxerVoiceConnectMark,
	type FluxerVoiceEarlyMedia,
	type FluxerVoiceServerStatus,
	FluxerVoiceSession,
} from '../session/FluxerVoiceSession';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {decodeEarlyMediaTransport} from '../signalling/VoiceGatewayPayloadDecoder';
import type {VoiceTimers} from '../signalling/VoiceGatewaySocketContracts';
import {createBrowserVoiceGatewayFactory} from '../signalling/VoiceGatewaySocketFactory';
import {FluxerVoiceAssets} from './FluxerVoiceAssets';
import type {FluxerVoiceCaptureSource} from './FluxerVoiceCaptureProcessing';
import {FluxerVoiceRemoteMedia, remoteVideoSurfaceKindForUserAgent} from './FluxerVoiceRemoteMedia';
import type {FluxerVoiceEngineTarget} from './FluxerVoiceRoom';

const CODEC_PROBE_WIDTH = 640;
const CODEC_PROBE_HEIGHT = 360;
const CODEC_PROBE_BITRATE_BPS = 500_000;
const CODEC_PROBE_FRAMERATE = 30;
const CAMERA_FRAMERATE = 30;
const NEGOTIATED_CAMERA_FRAMERATE = 60;
const SCREEN_OFFER_FRAMERATE = 120;
const SPARE_RESTOCK_AFTER_KEYED_MS = 1_000;

const CAMERA_BITRATE_BPS: Readonly<Record<SimulcastLayerRID, number>> = Object.freeze({
	[SimulcastLayerRID.PRIMARY]: 2_500_000,
	[SimulcastLayerRID.SECONDARY]: 500_000,
	[SimulcastLayerRID.TERTIARY]: 150_000,
});

export interface FluxerVoiceTargetOptions {
	readonly endpoint: string;
	readonly token: string;
	readonly connectionId: string;
	readonly userId: string;
	readonly guildId: string | null;
	readonly channelId: string;
	readonly identityOwnerKey: string;
	readonly identityPersistence: DAVEIdentityPersistence;
	readonly staticClientSessionId: string | null;
	readonly identityTransport: DaveIdentityTransport;
	readonly privacy: FluxerVoicePrivacy;
	readonly quality: FluxerVoiceQuality;
	readonly migration: FluxerVoiceMigration;
	readonly direct: FluxerVoiceDirectView;
	readonly directEnabled: boolean;
	readonly engine: FluxerVoiceEngineChoice;
	readonly screenEncoderMode?: NativeScreenEncoderMode;
	readonly buildIdentity: (userId: string, connectionId: string) => string;
	readonly audioContext: () => AudioContext;
	readonly inputContexts: VoiceInputContexts;
	readonly referenceTapNode: (context: AudioContext) => AudioNode | null;
	readonly capture: FluxerVoiceCaptureSource;
	readonly onEnhancedNoiseFailed: (stage: NoiseStageFailure) => void;
	readonly onEnhancedNoiseAvailability: (available: boolean) => void;
	readonly onNoiseSuppressionFallback: (active: boolean) => void;
	readonly onDeepFilterPending: (pending: boolean) => void;
	readonly onMicrophoneError: (failing: boolean) => void;
	readonly logger: VoiceClientLogger;
	readonly onRejoinRequested: () => void;
	readonly confirmMainGateway: (timeoutMs: number) => Promise<boolean>;
	readonly watchMainGatewayRecovery?: (onRecovered: () => void) => () => void;
	readonly checkVoiceServer: (endpoint: string, timeoutMs: number) => Promise<FluxerVoiceServerStatus>;
	readonly onVideoCodecChanged: () => void;
	readonly onHandshake: () => void;
	readonly onConnectMark: (mark: FluxerVoiceConnectMark) => void;
	readonly onMediaFamily: (family: MediaAddressFamily) => void;
	readonly microphoneOpening: () => boolean;
	readonly mediaTransport?: unknown;
	readonly mediaProtection: MediaProtection;
	readonly receiveOnly: () => boolean;
	readonly hasRemoteMembers?: () => boolean;
	readonly packetPriority: () => boolean;
}

function earlyMediaOf(mediaTransport: unknown): FluxerVoiceEarlyMedia | null {
	const decoded = decodeEarlyMediaTransport(mediaTransport);
	return decoded == null ? null : {quicUrl: decoded.url, quicTlsAuthentication: decoded.quicTlsAuthentication};
}

const browserTimers: VoiceTimers = {
	now: () => performance.now(),
	wallNow: () => Date.now(),
	setTimeout: (handler, delayMs) => window.setTimeout(handler, delayMs),
	clearTimeout: (handle) => window.clearTimeout(handle),
	setInterval: (handler, intervalMs) => window.setInterval(handler, intervalMs),
	clearInterval: (handle) => window.clearInterval(handle),
};

async function probeEncode(codec: VoiceVideoCodecInternalName): Promise<boolean> {
	if (typeof VideoEncoder === 'undefined') return false;
	return videoEncoderSupported(VideoEncoder, ({hardwareAcceleration, bitrateMode}) =>
		webVideoEncoderConfig({
			codec,
			width: CODEC_PROBE_WIDTH,
			height: CODEC_PROBE_HEIGHT,
			bitrateBps: CODEC_PROBE_BITRATE_BPS,
			framerate: CODEC_PROBE_FRAMERATE,
			scalabilityMode: null,
			contentHint: null,
			hardwareAcceleration,
			bitrateMode,
		}),
	);
}

async function probeDecode(codec: VoiceVideoCodecInternalName): Promise<boolean> {
	if (typeof VideoDecoder === 'undefined') return false;
	try {
		const support = await VideoDecoder.isConfigSupported(webVideoDecoderConfig(codec, 'no-preference'));
		return support.supported === true;
	} catch {
		return false;
	}
}

let fluxerVoiceCodecs: Promise<ReadonlyArray<CodecParameters>> | null = null;
let fluxerVoicePlayoutModule: Promise<WebAssembly.Module> | null = null;

async function compileFluxerVoicePlayout(url: string): Promise<WebAssembly.Module> {
	const response = await fetch(url);
	if (!response.ok) {
		throw new Error(`libfluxplayout fetch failed with ${response.status}`);
	}
	return WebAssembly.compile(await response.arrayBuffer());
}

export function loadFluxerVoicePlayoutModule(): Promise<WebAssembly.Module> {
	if (fluxerVoicePlayoutModule === null) {
		const loading = compileFluxerVoicePlayout(FluxerVoiceAssets.libfluxplayoutWasmUrl);
		fluxerVoicePlayoutModule = loading;
		loading.catch(() => {
			if (fluxerVoicePlayoutModule === loading) {
				fluxerVoicePlayoutModule = null;
			}
		});
	}
	return fluxerVoicePlayoutModule;
}

export function fluxerVoiceCoreAssets(): ClientCoreAssets {
	return {
		libfluxvoiceUrl: FluxerVoiceAssets.libfluxvoiceWasmUrl,
		libdaveUrl: FluxerVoiceAssets.libdaveWasmUrl,
		deepFilterModelUrl: FluxerVoiceAssets.deepFilterModelUrl,
	};
}

export function prewarmFluxerVoice(
	electron: unknown,
	logger: VoiceClientLogger,
	deepFilter: boolean,
): FluxerVoicePrewarmPath {
	void loadFluxerVoiceCodecs();
	const path = prewarmFluxerVoiceEngine(electron, logger);
	if (path === FluxerVoicePrewarmPath.WEB) {
		mediaWorkerPrewarm.prewarm(fluxerVoiceCoreAssets(), deepFilter);
	}
	return path;
}

export function fluxerVoicePrewarmState(): MediaWorkerPrewarmState {
	return mediaWorkerPrewarm.state;
}

export function loadFluxerVoiceCodecs(): Promise<ReadonlyArray<CodecParameters>> {
	fluxerVoiceCodecs ??= probeFluxerVoiceCodecs();
	return fluxerVoiceCodecs;
}

async function probeFluxerVoiceCodecs(): Promise<ReadonlyArray<CodecParameters>> {
	const support = await Promise.all(
		VOICE_VIDEO_CODEC_ORDER.map(async (codec) => {
			const [encode, decode] = await Promise.all([probeEncode(codec), probeDecode(codec)]);
			return {codec, encode, decode};
		}),
	);
	const codecs: Array<CodecParameters> = [Object.freeze({...VOICE_OPUS_CODEC_PARAMETERS, encode: true, decode: true})];
	for (const {codec, encode, decode} of support) {
		if (encode || decode) {
			codecs.push(Object.freeze(buildVoiceVideoCodecParameters({codec, encode, decode})));
		}
	}
	const advertised = Object.freeze(codecs);
	VoiceCodecAdvertisementValidation.markRustValidated(advertised);
	return advertised;
}

const CAMERA_CODEC_NAMES: ReadonlySet<string> = new Set(VoiceCameraCodecContract.CAMERA_VIDEO_CODECS);

export function fluxerVoiceEngineCodecs(
	codecs: ReadonlyArray<CodecParameters>,
	engine: FluxerVoiceEngineChoice,
	encoderMode: NativeScreenEncoderMode = NativeScreenEncoderMode.AUTO,
): ReadonlyArray<CodecParameters> {
	if (engine.kind !== FluxerVoiceEngineKind.NATIVE) {
		return codecs;
	}
	const screenEncoders = nativeScreenEncodersForMode(engine.capabilities.screenEncoders, encoderMode);
	const cameraPinned = offersCameraBackup(codecs);
	const screenOnly: ReadonlySet<VoiceVideoCodecInternalName> = new Set(
		screenEncoders
			.map(({codec}) => codec)
			.filter((codec) => cameraPinned && !CAMERA_CODEC_NAMES.has(VOICE_VIDEO_CODEC_PROTOCOL_TABLE[codec].protocolName)),
	);
	const hardware: ReadonlySet<VoiceVideoCodecInternalName> = new Set(
		screenEncoders.filter((encoder) => encoder.hardware).map(({codec}) => codec),
	);
	const video: Array<{
		codec: VoiceVideoCodecInternalName;
		encode: boolean;
		decode: boolean;
		web: CodecParameters | undefined;
	}> = [];
	for (const codec of VOICE_VIDEO_CODEC_ORDER) {
		const web = codecs.find((entry) => entry.name === VOICE_VIDEO_CODEC_PROTOCOL_TABLE[codec].protocolName);
		const encode = web?.encode === true || screenOnly.has(codec);
		const decode = web?.decode === true;
		if (encode || decode) {
			video.push({codec, encode, decode, web});
		}
	}
	const ranked = [
		...video.filter((entry) => entry.encode && hardware.has(entry.codec)),
		...video.filter((entry) => !(entry.encode && hardware.has(entry.codec))),
	];
	const priorities = video.map(({codec}) => VOICE_VIDEO_CODEC_PROTOCOL_TABLE[codec].priority).sort((a, b) => a - b);
	const advertised: Array<CodecParameters> = codecs.filter((entry) => voiceVideoCodecFromName(entry.name) === null);
	for (const {codec, encode, decode, web} of video) {
		const priority = priorities[ranked.findIndex((entry) => entry.codec === codec)];
		if (web !== undefined && web.encode === encode && web.priority === priority) {
			advertised.push(web);
		} else {
			advertised.push(Object.freeze({...buildVoiceVideoCodecParameters({codec, encode, decode}), priority}));
		}
	}
	const frozen = Object.freeze(advertised);
	VoiceCodecAdvertisementValidation.markRustValidated(frozen);
	return frozen;
}

export function fluxerVoiceCameraCodecs(
	codecs: ReadonlyArray<CodecParameters>,
): ReadonlyArray<VoiceVideoCodecInternalName> {
	const encodable: Array<VoiceVideoCodecInternalName> = [];
	for (const name of VoiceCameraCodecContract.CAMERA_VIDEO_CODECS) {
		const codec = voiceVideoCodecFromName(name);
		if (codec != null && codecs.some((candidate) => candidate.name === name && candidate.encode)) {
			encodable.push(codec);
		}
	}
	return encodable;
}

function offersCameraBackup(codecs: ReadonlyArray<CodecParameters>): boolean {
	return fluxerVoiceCameraCodecs(codecs).length >= 2;
}

interface FluxerVoiceOfferCeilings {
	readonly cameraFramerate: number;
	readonly cameraTopBitrateBps: number;
	readonly screenFramerate: number;
	readonly screenBitrateBps: number;
}

function offerCeilings(claim: VoiceQosClaim | null): FluxerVoiceOfferCeilings {
	if (claim == null) {
		return {
			cameraFramerate: CAMERA_FRAMERATE,
			cameraTopBitrateBps: CAMERA_BITRATE_BPS[SimulcastLayerRID.PRIMARY],
			screenFramerate: SCREEN_OFFER_FRAMERATE,
			screenBitrateBps: MAX_VIDEO_BITRATE_BPS,
		};
	}
	return {
		cameraFramerate: NEGOTIATED_CAMERA_FRAMERATE,
		cameraTopBitrateBps: MAX_VIDEO_BITRATE_BPS,
		screenFramerate: MAX_VIDEO_FRAME_RATE,
		screenBitrateBps: MAX_VIDEO_BITRATE_BPS,
	};
}

function cameraLayerBitrate(rid: SimulcastLayerRID, ceilings: FluxerVoiceOfferCeilings): number {
	return rid === SimulcastLayerRID.PRIMARY ? ceilings.cameraTopBitrateBps : CAMERA_BITRATE_BPS[rid];
}

function cameraBackupOffer(
	codecs: ReadonlyArray<CodecParameters>,
	ceilings: FluxerVoiceOfferCeilings,
): ReadonlyArray<StreamParameters> {
	if (!offersCameraBackup(codecs)) {
		return [];
	}
	const {rung} = cameraBackupRung(VoiceCameraCodecContract.BACKUP_VIDEO_QUALITY_MAX);
	return [
		Object.freeze({
			type: LocalSendStreamType.VIDEO,
			rid: VoiceCameraCodecContract.CAMERA_BACKUP_RID,
			quality: rung.quality,
			active: false,
			max_bitrate: cameraLayerBitrate(rung.rid as SimulcastLayerRID, ceilings),
			max_framerate: ceilings.cameraFramerate,
		}),
	];
}

export function fluxerVoiceOfferedStreams(
	codecs: ReadonlyArray<CodecParameters>,
	claim: VoiceQosClaim | null = null,
): ReadonlyArray<StreamParameters> {
	const ceilings = offerCeilings(claim);
	const camera = cameraSimulcastLadder().map((layer) =>
		Object.freeze({
			type: LocalSendStreamType.VIDEO,
			rid: layer.rid,
			quality: layer.quality,
			active: layer.active,
			max_bitrate: cameraLayerBitrate(layer.rid as SimulcastLayerRID, ceilings),
			max_framerate: ceilings.cameraFramerate,
		}),
	);
	const screen = screenSimulcastLadder().map((layer) =>
		Object.freeze({
			type: LocalSendStreamType.SCREEN,
			rid: layer.rid,
			quality: layer.quality,
			active: layer.active,
			max_bitrate: Math.max(1, Math.floor(ceilings.screenBitrateBps / layer.scaleResolutionDownBy ** 2)),
			max_framerate: ceilings.screenFramerate,
		}),
	);
	return Object.freeze([...camera, ...cameraBackupOffer(codecs, ceilings), ...screen]);
}

export interface FluxerVoicePumpEngine {
	readonly capabilities: MediaPumpCapabilities;
	readonly createChannel: (() => MediaPumpChannel) | undefined;
}

export function fluxerVoicePumpEngine(
	engine: FluxerVoiceEngineChoice,
	deepFilter: () => boolean,
): FluxerVoicePumpEngine {
	if (engine.kind === FluxerVoiceEngineKind.NATIVE) {
		return {
			capabilities: nativeMediaPumpCapabilities(engine.capabilities.direct === true),
			createChannel: () => engine.hosts.createChannel(),
		};
	}
	const assets = fluxerVoiceCoreAssets();
	return {
		capabilities: WEB_MEDIA_PUMP_CAPABILITIES,
		createChannel: () => mediaWorkerPrewarm.takeOrCreate(assets, deepFilter()),
	};
}

export function createFluxerVoiceTarget(
	options: FluxerVoiceTargetOptions,
	codecs: ReadonlyArray<CodecParameters>,
): FluxerVoiceEngineTarget<FluxerVoiceMediaPump> {
	const {logger, engine} = options;
	const streams = fluxerVoiceOfferedStreams(codecs, decodeVoiceQosClaim(options.token));
	const advertised = fluxerVoiceEngineCodecs(codecs, engine, options.screenEncoderMode);
	const wantsDeepFilter = (): boolean => options.capture.current().noiseMode === NsMode.DEEP_FILTER;
	const {capabilities: pumpCapabilities, createChannel} = fluxerVoicePumpEngine(engine, wantsDeepFilter);
	const {createChannel: createStreamChannel} = fluxerVoicePumpEngine(engine, () => false);
	const mediaPumpFactory = (channel: (() => MediaPumpChannel) | undefined) => (): FluxerVoiceMediaPump =>
		new FluxerVoiceMediaPump({
			logger,
			createChannel: channel,
			capabilities: pumpCapabilities,
			deviceSigningKey: (staticClientSessionId) => options.privacy.deviceSigningKey(staticClientSessionId),
			inputContexts: options.inputContexts,
			prewarmMicrophoneCapture: options.microphoneOpening(),
		});
	const createMediaPump = mediaPumpFactory(createChannel);
	const createStreamMediaPump = mediaPumpFactory(createStreamChannel);
	return {
		userId: options.userId,
		connectionId: options.connectionId,
		buildIdentity: options.buildIdentity,
		audioContext: options.audioContext,
		referenceTapNode: options.referenceTapNode,
		capture: options.capture,
		onEnhancedNoiseFailed: options.onEnhancedNoiseFailed,
		onEnhancedNoiseAvailability: options.onEnhancedNoiseAvailability,
		onNoiseSuppressionFallback: options.onNoiseSuppressionFallback,
		onDeepFilterPending: options.onDeepFilterPending,
		onMicrophoneError: options.onMicrophoneError,
		logger,
		createSession: (selfDeaf) => {
			const session = new FluxerVoiceSession<FluxerVoiceMediaPump>({
				endpoint: options.endpoint,
				token: options.token,
				connectionId: options.connectionId,
				userId: options.userId,
				serverId: options.guildId ?? options.channelId,
				channelId: options.channelId,
				daveGroupId: options.channelId,
				videoSource: VoiceVideoSource.CAMERA,
				identityOwnerKey: options.identityOwnerKey,
				identityPersistence: options.identityPersistence,
				staticClientSessionId: options.staticClientSessionId,
				identityTransport: options.identityTransport,
				streams: streams.filter((stream) => stream.type !== LocalSendStreamType.SCREEN),
				screenStreams: streams.filter((stream) => stream.type === LocalSendStreamType.SCREEN),
				codecs: advertised,
				assets: fluxerVoiceCoreAssets(),
				logger,
				timers: browserTimers,
				gatewayFactory: createBrowserVoiceGatewayFactory(logger),
				createMediaPump,
				pumpCapabilities,
				onRejoinRequested: options.onRejoinRequested,
				confirmMainGateway: options.confirmMainGateway,
				watchMainGatewayRecovery: options.watchMainGatewayRecovery,
				checkVoiceServer: options.checkVoiceServer,
				earlyMedia: earlyMediaOf(options.mediaTransport),
				hasRemoteMembers: options.hasRemoteMembers,
				migrate: true,
				direct: options.directEnabled,
				mediaProtection: options.mediaProtection,
				receiveOnly: options.receiveOnly(),
				packetPriority: options.packetPriority(),
				selfDeaf,
			});
			options.privacy.attach(session);
			options.direct.attach(session);
			options.quality.attach(session);
			options.migration.attach(session);
			session.on('handshake', () => options.onHandshake());
			session.on('connectMark', (mark) => options.onConnectMark(mark));
			session.on('mediaFamily', (family) => options.onMediaFamily(family));
			session.on('videoCodec', () => options.onVideoCodecChanged());
			if (engine.kind === FluxerVoiceEngineKind.NATIVE) {
				session.on('closed', () => engine.hosts.release());
			} else {
				const restockSpare = () => mediaWorkerPrewarm.prewarm(fluxerVoiceCoreAssets(), wantsDeepFilter());
				let restockTimer: number | null = null;
				const cancelRestock = () => {
					if (restockTimer != null) {
						browserTimers.clearTimeout(restockTimer);
						restockTimer = null;
					}
				};
				session.on('media', (media) => {
					cancelRestock();
					if (media != null) {
						restockTimer = browserTimers.setTimeout(() => {
							restockTimer = null;
							restockSpare();
						}, SPARE_RESTOCK_AFTER_KEYED_MS);
					}
				});
				session.on('closed', () => {
					cancelRestock();
					restockSpare();
				});
			}
			return session;
		},
		createStreamSession: (spec, selfDeaf) => {
			const session = new FluxerVoiceSession<FluxerVoiceMediaPump>({
				endpoint: spec.connection.endpoint,
				token: spec.connection.token,
				grantReceivedAt: spec.connection.grantReceivedAt,
				connectionId: options.connectionId,
				userId: options.userId,
				serverId: spec.streamKey,
				channelId: options.channelId,
				daveGroupId: spec.connection.daveGroupId,
				videoSource: VoiceVideoSource.SCREEN,
				identityOwnerKey: options.identityOwnerKey,
				identityPersistence: options.identityPersistence,
				staticClientSessionId: options.staticClientSessionId,
				identityTransport: options.identityTransport,
				streams: spec.own ? streams.filter((stream) => stream.type === LocalSendStreamType.SCREEN) : [],
				codecs: advertised,
				assets: fluxerVoiceCoreAssets(),
				logger,
				timers: browserTimers,
				gatewayFactory: createBrowserVoiceGatewayFactory(logger),
				createMediaPump: createStreamMediaPump,
				pumpCapabilities,
				onRejoinRequested: () => {},
				confirmMainGateway: options.confirmMainGateway,
				watchMainGatewayRecovery: options.watchMainGatewayRecovery,
				checkVoiceServer: options.checkVoiceServer,
				earlyMedia: null,
				migrate: false,
				mediaProtection: options.mediaProtection,
				receiveOnly: false,
				packetPriority: options.packetPriority(),
				selfDeaf,
			});
			options.privacy.attachStream(session, spec.streamKey);
			session.on('videoCodec', () => options.onVideoCodecChanged());
			return session;
		},
		createRemoteMedia: (pump) =>
			new FluxerVoiceRemoteMedia({
				pump,
				logger,
				videoSurfaceKind: remoteVideoSurfaceKindForUserAgent(navigator.userAgent),
				loadPlayoutModule: loadFluxerVoicePlayoutModule,
			}),
	};
}
