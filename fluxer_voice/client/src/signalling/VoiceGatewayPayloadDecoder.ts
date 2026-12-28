// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import {LocalSendStreamType} from '../internal/MediaBridgeProtocolTypes';
import type {MediaEngineQUICTLSAuthentication} from '../internal/MediaBridgeTypes';
import {UINT32_MAX} from '../internal/UnsignedIntegerBounds';
import {MAX_VIDEO_BITRATE_BPS, MAX_VIDEO_FRAME_RATE} from '../internal/VideoCaptureLimits';
import {VOICE_MEDIA_SINK_WANTS_LAYERS_MAX} from '../protocol/MediaEngineTypes';
import {voiceVideoCodecFromName} from '../protocol/VoiceCodecConfig';
import {decodeVoiceReadyMigrate, decodeVoiceReadyMove} from '../protocol/VoiceMigrate';
import {
	VOICE_SINK_WANTS_MAX_FPS_MAX,
	VoiceCameraCodecContract,
	VoiceMediaTransportContract,
	VoiceMediaTransportMode,
} from '../protocol/VoiceOpcode.generated';
import type {ReadyStream, StreamParameters, VideoStream} from '../protocol/VoiceProtocol';
import {requireVoiceConnectToken, VoiceTransportMode, VoiceVideoSource} from '../protocol/VoiceProtocol';
import {decodeVoiceReadyQosVersion, decodeVoiceReadyStreamQos, decodeVoiceStreamGrant} from '../protocol/VoiceQos';
import {VoiceQUICTLSAuthenticationMode} from '../protocol/VoiceQUICTLS';
import type {
	VoiceClientFlagsEvent,
	VoiceClientPlatformEvent,
	VoiceClientsConnectEvent,
	VoiceMediaSinkWantLayer,
	VoiceMediaSinkWantsEvent,
	VoiceMediaSinkWantsSSRC,
	VoiceParticipantKeyEvent,
	VoiceParticipantSpeakingEvent,
	VoiceParticipantVideoEvent,
	VoiceReadyEvent,
	VoiceReadyHostedTransport,
	VoiceSessionUpdateEvent,
} from './VoiceGatewaySocketContracts';
import {
	isRecord,
	requireFiniteNonNegativeNumber,
	requireNonEmptyString,
	requireSafeUnsignedInteger,
	requireSSRC,
	requireSSRCOrZero,
} from './VoiceWireValidation';

const HTTPS_DEFAULT_PORT = 443;
const MEDIA_SINK_WANTS_QUALITY_MAX = 100;
const MEDIA_SINK_WANTS_SSRC_MAX = VOICE_MEDIA_SINK_WANTS_LAYERS_MAX;
const VOICE_VIDEO_QUALITY_MIN = 1;
const VOICE_VIDEO_QUALITY_MAX = 100;
export const VOICE_GATEWAY_STREAMS_MAX = 16;
const voiceRIDEncoder = new TextEncoder();

interface VoiceMediaSinkWantsGlobal {
	readonly any: boolean;
	readonly quality: number;
}

function normalizeWireRTXSSRC(value: unknown, context: string): number | null {
	const RTXSSRC = requireSSRCOrZero(value, context);
	if (RTXSSRC === 0) {
		return null;
	}
	return RTXSSRC;
}

function requireVoiceVideoSource(value: unknown, context: string): VoiceVideoSource {
	invariant(
		value === VoiceVideoSource.CAMERA || value === VoiceVideoSource.SCREEN,
		`${context} must be camera or screen`,
	);
	return value;
}

function requireVoiceStreamActive(value: unknown, context: string): boolean {
	invariant(typeof value === 'boolean', `${context} must be boolean`);
	return value;
}

function requireVoiceVideoQuality(value: unknown, context: string): number {
	invariant(typeof value === 'number' && Number.isSafeInteger(value), `${context} must be a safe integer`);
	invariant(
		value >= VOICE_VIDEO_QUALITY_MIN && value <= VOICE_VIDEO_QUALITY_MAX,
		`${context} must be ${VOICE_VIDEO_QUALITY_MIN}-${VOICE_VIDEO_QUALITY_MAX}`,
	);
	return value;
}

function requireVoiceStreamMaxBitrate(value: unknown, context: string): number {
	invariant(typeof value === 'number' && Number.isSafeInteger(value), `${context} must be a safe integer`);
	invariant(value >= 1 && value <= MAX_VIDEO_BITRATE_BPS, `${context} must be 1-${MAX_VIDEO_BITRATE_BPS}`);
	return value;
}

function requireVoiceStreamMaxFramerate(value: unknown, context: string): number {
	invariant(typeof value === 'number' && Number.isSafeInteger(value), `${context} must be a safe integer`);
	invariant(value >= 1 && value <= MAX_VIDEO_FRAME_RATE, `${context} must be 1-${MAX_VIDEO_FRAME_RATE}`);
	return value;
}

function isMediaSinkWantsReservedKey(key: string): boolean {
	if (key === 'any') {
		return true;
	}
	return key === 'pixelCounts';
}

export class VoiceGatewayPayloadDecoder {
	decodeReady(
		data: unknown,
		identifyStreamCount: number,
		qosLimitsOffered = false,
		migrateOffered = false,
		moveOffered = false,
	): VoiceReadyEvent {
		invariant(isRecord(data), 'voice ready payload must be an object');
		const ssrc = requireSSRC(data.ssrc, 'voice ready');
		const mediaCapabilities = requireSafeUnsignedInteger(data.media_capabilities, 'voice ready media_capabilities');
		invariant(
			(mediaCapabilities & VoiceMediaTransportContract.MEDIA_CAPABILITIES_REQUIRED) ===
				VoiceMediaTransportContract.MEDIA_CAPABILITIES_REQUIRED,
			'voice ready is missing required media capabilities',
		);
		const qosVersion = qosLimitsOffered ? decodeVoiceReadyQosVersion(data) : 0;
		const qosLimits = qosVersion > 0;
		const streams = normalizeReadyStreams(data.streams, qosLimits);
		if (identifyStreamCount === 0) {
			invariant(streams.length === 0, 'voice ready must not assign send streams without identify stream offers');
		}
		return {
			ssrc,
			mediaCapabilities,
			streams,
			transport: decodeReadyTransport(data),
			qosLimits,
			qosVersion,
			migrate: decodeVoiceReadyMigrate(data, migrateOffered),
			move: decodeVoiceReadyMove(data, moveOffered),
		};
	}

	decodeSessionUpdate(data: unknown): VoiceSessionUpdateEvent {
		invariant(isRecord(data), 'voice session update must be an object');
		invariant(Object.hasOwn(data, 'audio_codec'), 'voice session update audio_codec must be present');
		invariant(Object.hasOwn(data, 'video_codec'), 'voice session update video_codec must be present');
		return {
			audioCodec: requireAudioCodec(data.audio_codec, 'voice session update audio_codec'),
			videoCodec: requireVideoCodec(data.video_codec, 'voice session update video_codec'),
			backupVideoCodec: decodeOptionalBackupVideoCodec(data.backup_video_codec),
			backupVideoQuality: decodeBackupVideoQuality(data),
			mediaSessionId: null,
			keyframeIntervalMs: null,
		};
	}

	decodeMediaSinkWants(data: unknown): VoiceMediaSinkWantsEvent {
		invariant(isRecord(data), 'media sink wants payload must be an object');
		const global = parseMediaSinkWantsGlobal(data.any);
		return {
			any: global.any,
			anyQuality: global.quality,
			ssrcWants: parseMediaSinkWantsSSRCEntries(data),
		};
	}

	decodeSpeaking(data: unknown): VoiceParticipantSpeakingEvent {
		invariant(isRecord(data), 'voice speaking payload must be an object');
		return {
			userId: requireNonEmptyString(data.user_id, 'voice speaking user_id'),
			sessionId: requireNonEmptyString(data.session_id, 'voice speaking session_id'),
			ssrc: requireSSRC(data.ssrc, 'voice speaking'),
			speaking: requireSafeUnsignedInteger(data.speaking, 'voice speaking flags'),
		};
	}

	decodeVideo(data: unknown, sessionSource: VoiceVideoSource, qosNegotiated = false): VoiceParticipantVideoEvent {
		invariant(isRecord(data), 'voice video payload must be an object');
		const userId = requireNonEmptyString(data.user_id, 'voice video user_id');
		const sessionId = requireNonEmptyString(data.session_id, 'voice video session_id');
		const audioSSRC = requireSSRCOrZero(data.audio_ssrc, 'voice video audio');
		const videoSSRC = requireSSRCOrZero(data.video_ssrc, 'voice video video');
		const streams = normalizeVideoStreams(data.streams, 'inbound voice video', qosNegotiated);
		invariant(
			data.source === undefined || sessionSource === VoiceVideoSource.CAMERA,
			'voice video source is only sent on the voice connection',
		);
		const source =
			data.source === undefined ? sessionSource : requireVoiceVideoSource(data.source, 'voice video source');
		if (videoSSRC === 0) {
			invariant(streams.length === 0, 'voice video clear state must not include streams');
			return {
				userId,
				sessionId,
				source,
				audioSsrc: audioSSRC,
				videoSsrc: videoSSRC,
				rtxSsrc: null,
				streams,
				...(data.refused === undefined ? {} : {refused: requireNonEmptyString(data.refused, 'voice video refused')}),
			};
		}
		invariant(streams.length > 0, 'voice video state with published video must include streams');
		const primary = streams.find((stream) => stream.ssrc === videoSSRC);
		invariant(primary != null, 'voice video state must include its primary video stream');
		return {
			userId,
			sessionId,
			source,
			audioSsrc: audioSSRC,
			videoSsrc: videoSSRC,
			rtxSsrc: primary.rtxSsrc,
			streams,
		};
	}

	decodeClientsConnect(data: unknown): VoiceClientsConnectEvent {
		invariant(isRecord(data), 'voice clients connect payload must be an object');
		invariant(Array.isArray(data.user_ids), 'voice clients connect user_ids must be an array');
		invariant(Array.isArray(data.session_ids), 'voice clients connect session_ids must be an array');
		invariant(
			data.user_ids.length === data.session_ids.length,
			'voice clients connect session_ids must pair with user_ids',
		);
		const sessionIds = data.session_ids;
		return {
			connections: data.user_ids.map((userId, index) => ({
				userId: requireNonEmptyString(userId, 'voice clients connect user_id'),
				sessionId: requireNonEmptyString(sessionIds[index], 'voice clients connect session_id'),
			})),
		};
	}

	decodeClientDisconnect(data: unknown): VoiceParticipantKeyEvent {
		return decodeParticipantKey(data, 'voice client disconnect');
	}

	decodeClientFlags(data: unknown): VoiceClientFlagsEvent {
		invariant(isRecord(data), 'voice client flags payload must be an object');
		return {
			...decodeParticipantKey(data, 'voice client flags'),
			flags: data.flags == null ? null : requireSafeUnsignedInteger(data.flags, 'voice client flags flags'),
		};
	}

	decodeClientPlatform(data: unknown): VoiceClientPlatformEvent {
		invariant(isRecord(data), 'voice client platform payload must be an object');
		return {
			...decodeParticipantKey(data, 'voice client platform'),
			platform:
				data.platform == null ? null : requireSafeUnsignedInteger(data.platform, 'voice client platform platform'),
		};
	}
}

export function assertOfferedVoiceStream(stream: StreamParameters, index: number): void {
	invariant(
		stream.type === LocalSendStreamType.VIDEO || stream.type === LocalSendStreamType.SCREEN,
		`voice identify streams[${index}].type must be known`,
	);
	requireVoiceRID(stream.rid, `voice identify streams[${index}].rid`);
	requireVoiceVideoQuality(stream.quality, `voice identify streams[${index}].quality`);
	requireVoiceStreamActive(stream.active, `voice identify streams[${index}].active`);
	requireVoiceStreamMaxBitrate(stream.max_bitrate, `voice identify streams[${index}].max_bitrate`);
	requireVoiceStreamMaxFramerate(stream.max_framerate, `voice identify streams[${index}].max_framerate`);
}

export function normalizeOutboundVoiceVideoStreams(
	streams: ReadonlyArray<VideoStream> | null,
): ReadonlyArray<VideoStream> | null {
	if (streams == null) {
		return null;
	}
	invariant(streams.length <= VOICE_GATEWAY_STREAMS_MAX, 'outbound voice video streams exceeds its bounded maximum');
	for (const [index, stream] of streams.entries()) {
		const context = `outbound voice video streams[${index}]`;
		invariant(stream.type === LocalSendStreamType.VIDEO, `${context}.type must be video`);
		requireVoiceRID(stream.rid, `${context}.rid`);
		requireSSRC(stream.ssrc, context);
		invariant(stream.rtxSsrc != null, `${context}.rtxSsrc must be present`);
		requireSSRC(stream.rtxSsrc, `${context}.rtxSsrc`);
		requireVoiceStreamActive(stream.active, `${context}.active`);
		requireVoiceVideoQuality(stream.quality, `${context}.quality`);
	}
	return streams;
}

export function assertOutboundMediaSinkLayer(layer: VoiceMediaSinkWantLayer, index: number): void {
	requireSSRC(layer.ssrc, `media sink wants layers[${index}]`);
	requireMediaSinkWantsQuality(layer.quality, `media sink wants layers[${index}].quality`);
	if (layer.pixelCount != null) {
		requireFiniteNonNegativeNumber(layer.pixelCount, `media sink wants layers[${index}].pixelCount`);
	}
	if (layer.maxFps != null) {
		invariant(
			Number.isInteger(layer.maxFps) && layer.maxFps >= 1 && layer.maxFps <= VOICE_SINK_WANTS_MAX_FPS_MAX,
			`media sink wants layers[${index}].maxFps must be 1-${VOICE_SINK_WANTS_MAX_FPS_MAX}`,
		);
	}
}

function decodeParticipantKey(entry: unknown, context: string): VoiceParticipantKeyEvent {
	invariant(isRecord(entry), `${context} connection must be an object`);
	return {
		userId: requireNonEmptyString(entry.user_id, `${context} user_id`),
		sessionId: requireNonEmptyString(entry.session_id, `${context} session_id`),
	};
}

function decodeReadyTransport(data: Record<string, unknown>): VoiceReadyHostedTransport {
	const ip = requireNonEmptyString(data.ip, 'voice ready ip');
	const hostname = Object.hasOwn(data, 'hostname') ? requireNonEmptyString(data.hostname, 'voice ready hostname') : ip;
	const quicPort = requireSafeUnsignedInteger(data.port, 'voice ready port');
	invariant(quicPort >= 1 && quicPort <= 65_535, 'voice ready port must fit a QUIC UDP port');
	invariant(
		Array.isArray(data.experiments) && data.experiments.every((experiment) => typeof experiment === 'string'),
		'voice ready experiments must be an array of strings',
	);
	return {
		mode: VoiceMediaTransportMode.HOSTED,
		ip,
		hostname,
		quicPort,
		url: buildReadyURL(hostname, quicPort),
		connectToken: requireVoiceConnectToken(data.connect_token),
		quicTlsAuthentication: decodeQUICTLSAuthentication(data.quic_tls_authentication),
		modes: normalizeReadyModes(data.modes),
	};
}

export interface VoiceEarlyMediaTransport {
	readonly url: string;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication;
}

export function decodeEarlyMediaTransport(value: unknown): VoiceEarlyMediaTransport | null {
	if (!isRecord(value) || value.v !== VoiceMediaTransportContract.EARLY_MEDIA_VERSION) {
		return null;
	}
	try {
		const hostname = requireNonEmptyString(value.hostname, 'voice early media hostname');
		const quicPort = requireSafeUnsignedInteger(value.quic_port, 'voice early media quic_port');
		invariant(quicPort >= 1 && quicPort <= 65_535, 'voice early media quic_port must fit a QUIC UDP port');
		return {
			url: buildReadyURL(hostname, quicPort),
			quicTlsAuthentication: decodeQUICTLSAuthentication(value.quic_tls_authentication),
		};
	} catch {
		return null;
	}
}

function normalizeReadyModes(value: unknown): ReadonlyArray<VoiceTransportMode> {
	invariant(Array.isArray(value), 'voice ready modes must be an array');
	invariant(value.includes(VoiceTransportMode.QUIC_TLS_1_3), 'voice ready must advertise the QUIC transport mode');
	return [VoiceTransportMode.QUIC_TLS_1_3];
}

function normalizeReadyStreams(value: unknown, qosLimits: boolean): ReadonlyArray<ReadyStream> {
	invariant(Array.isArray(value), 'voice ready streams must be an array');
	invariant(value.length <= VOICE_GATEWAY_STREAMS_MAX, 'voice ready streams exceeds its bounded maximum');
	return value.map((stream, index) => normalizeReadyStream(stream, `voice ready streams[${index}]`, qosLimits));
}

function normalizeReadyStream(value: unknown, context: string, qosLimits: boolean): ReadyStream {
	invariant(isRecord(value), `${context} must be an object`);
	const type = value.type;
	invariant(type === LocalSendStreamType.VIDEO, `${context}.type must be video`);
	return {
		type,
		source: requireVoiceVideoSource(value.source, `${context}.source`),
		rid: requireVoiceRID(value.rid, `${context}.rid`),
		ssrc: requireSSRC(value.ssrc, context),
		rtx_ssrc: requireSSRC(value.rtx_ssrc, `${context}.rtx_ssrc`),
		quality: requireVoiceVideoQuality(value.quality, `${context}.quality`),
		active: requireVoiceStreamActive(value.active, `${context}.active`),
		max_bitrate: requireVoiceStreamMaxBitrate(value.max_bitrate, `${context}.max_bitrate`),
		max_framerate: requireVoiceStreamMaxFramerate(value.max_framerate, `${context}.max_framerate`),
		...readyStreamQos(value, context, qosLimits),
	};
}

function readyStreamQos(
	value: Record<string, unknown>,
	context: string,
	qosLimits: boolean,
): Pick<ReadyStream, 'max_height' | 'max_pixels' | 'max_long_edge'> {
	const qos = decodeVoiceReadyStreamQos(value, context);
	return {
		...(qos.maxHeight == null ? {} : {max_height: qos.maxHeight}),
		...(qosLimits && qos.maxPixels != null ? {max_pixels: qos.maxPixels} : {}),
		...(qosLimits && qos.maxLongEdge != null ? {max_long_edge: qos.maxLongEdge} : {}),
	};
}

function normalizeVideoStreams(value: unknown, context: string, qosNegotiated = false): ReadonlyArray<VideoStream> {
	invariant(Array.isArray(value), `${context} streams must be an array`);
	invariant(value.length <= VOICE_GATEWAY_STREAMS_MAX, `${context} streams exceeds its bounded maximum`);
	return value.map((stream, index) => normalizeVideoStream(stream, `${context} streams[${index}]`, qosNegotiated));
}

function normalizeVideoStream(value: unknown, context: string, qosNegotiated = false): VideoStream {
	invariant(isRecord(value), `${context} must be an object`);
	const type = value.type;
	invariant(type === LocalSendStreamType.VIDEO, `${context}.type must be video`);
	return {
		type,
		rid: requireVoiceRID(value.rid, `${context}.rid`),
		ssrc: requireSSRC(value.ssrc, context),
		rtxSsrc: normalizeWireRTXSSRC(value.rtx_ssrc, `${context}.rtx_ssrc`),
		active: requireVoiceStreamActive(value.active, `${context}.active`),
		quality: requireVoiceVideoQuality(value.quality, `${context}.quality`),
		...(qosNegotiated
			? {grant: Object.hasOwn(value, 'max_bitrate') ? decodeVoiceStreamGrant(value, context) : null}
			: {}),
	};
}

function requireVoiceRID(value: unknown, context: string): string {
	const RID = requireNonEmptyString(value, context);
	invariant(
		voiceRIDEncoder.encode(RID).byteLength <= VoiceMediaTransportContract.RTP_RID_BYTES_MAX,
		`${context} exceeds the RTP RID byte bound`,
	);
	return RID;
}

function decodeQUICTLSAuthentication(value: unknown): MediaEngineQUICTLSAuthentication {
	invariant(isRecord(value), 'voice ready quic_tls_authentication must be an object');
	if (value.mode === VoiceQUICTLSAuthenticationMode.WEB_PKI) {
		return {mode: value.mode};
	}
	invariant(value.mode === VoiceQUICTLSAuthenticationMode.CERTIFICATE_HASH, 'voice ready TLS mode is invalid');
	invariant(Object.hasOwn(value, 'leaf_certificate_sha256s'), 'voice ready certificate hashes must be present');
	return {mode: value.mode, leafCertificateSHA256s: decodeLeafCertificateSHA256s(value.leaf_certificate_sha256s)};
}

function decodeLeafCertificateSHA256s(value: unknown): ReadonlyArray<Uint8Array> {
	invariant(Array.isArray(value), 'voice ready leaf_certificate_sha256s must be an array');
	invariant(value.length > 0, 'voice ready leaf_certificate_sha256s must be non-empty');
	invariant(value.length <= VoiceMediaTransportContract.CERTIFICATE_SHA256S_MAX, 'too many certificate hashes');
	const seen = new Set<string>();
	return value.map((entry, index) => {
		invariant(typeof entry === 'string', `voice ready leaf_certificate_sha256s[${index}] must be a string`);
		invariant(!seen.has(entry), 'voice ready leaf_certificate_sha256s must contain distinct hashes');
		seen.add(entry);
		return decodeLeafCertificateSHA256(entry, `voice ready leaf_certificate_sha256s[${index}]`);
	});
}

function decodeLeafCertificateSHA256(value: string, context: string): Uint8Array {
	invariant(/^[0-9a-f]{64}$/.test(value), `${context} must be 64 lowercase hexadecimal characters`);
	const bytes = new Uint8Array(VoiceMediaTransportContract.CERTIFICATE_SHA256_BYTES);
	for (let index = 0; index < bytes.length; index += 1) {
		bytes[index] = Number.parseInt(value.slice(index * 2, index * 2 + 2), 16);
	}
	return bytes;
}

function buildReadyURL(hostname: string, quicPort: number): string {
	const authorityHost = buildReadyAuthorityHost(hostname);
	let parsed: URL;
	try {
		parsed = new URL(`https://${authorityHost}:${quicPort}`);
	} catch {
		throw new Error('voice ready hostname must form a valid QUIC authority');
	}
	invariant(parsed.protocol === 'https:', 'voice ready QUIC authority must use https');
	invariant(parsed.username === '' && parsed.password === '', 'voice ready hostname must not contain user information');
	let parsedPort = HTTPS_DEFAULT_PORT;
	if (parsed.port !== '') {
		parsedPort = Number(parsed.port);
	}
	invariant(parsedPort === quicPort, 'voice ready QUIC authority port must match quic_port');
	invariant(parsed.pathname === '/', 'voice ready hostname must not contain a path');
	invariant(parsed.search === '', 'voice ready hostname must not contain a query');
	invariant(parsed.hash === '', 'voice ready hostname must not contain a fragment');
	return parsed.origin;
}

function buildReadyAuthorityHost(hostname: string): string {
	if (!hostname.includes(':')) {
		return hostname;
	}
	if (hostname.startsWith('[')) {
		return hostname;
	}
	return `[${hostname}]`;
}

export function requireAudioCodec(value: unknown, context: string): string {
	invariant(value === 'opus', `${context} must be opus`);
	return value;
}

export function requireVideoCodec(value: unknown, context: string): string {
	invariant(typeof value === 'string', `${context} must be a string`);
	invariant(voiceVideoCodecFromName(value) != null, `${context} must be supported`);
	return value;
}

function decodeBackupVideoQuality(data: Record<string, unknown>): number | null {
	const value = data.backup_video_quality;
	if (data.backup_video_codec === undefined) {
		invariant(value === undefined, 'voice session update backup_video_quality needs backup_video_codec');
		return null;
	}
	if (value === undefined) {
		return VoiceCameraCodecContract.BACKUP_VIDEO_QUALITY_MAX;
	}
	invariant(
		typeof value === 'number' &&
			Number.isInteger(value) &&
			value >= 1 &&
			value <= VoiceCameraCodecContract.BACKUP_VIDEO_QUALITY_MAX,
		'voice session update backup_video_quality must be an integer from 1 to 100',
	);
	return value;
}

function decodeOptionalBackupVideoCodec(value: unknown): string | null {
	if (value === undefined) {
		return null;
	}
	invariant(
		typeof value === 'string' &&
			(VoiceCameraCodecContract.BACKUP_VIDEO_CODECS as ReadonlyArray<string>).includes(value),
		'voice session update backup_video_codec must be H264 or VP8',
	);
	return value;
}

export function requireMediaSinkWantsQuality(value: unknown, context: string): number {
	invariant(typeof value === 'number', `${context} must be a number`);
	invariant(Number.isInteger(value), `${context} must be an integer`);
	invariant(value >= 0 && value <= MEDIA_SINK_WANTS_QUALITY_MAX, `${context} must be 0-100`);
	return value;
}

function parseMediaSinkWantsGlobal(value: unknown): VoiceMediaSinkWantsGlobal {
	if (value == null) {
		return {any: false, quality: 0};
	}
	const quality = requireMediaSinkWantsQuality(value, 'media sink wants any');
	return {any: quality > 0, quality};
}

function parseMediaSinkWantsSSRCEntries(data: Record<string, unknown>): ReadonlyArray<VoiceMediaSinkWantsSSRC> {
	const pixelCounts = parseMediaSinkWantsPixelCounts(data.pixelCounts);
	const entries: Array<VoiceMediaSinkWantsSSRC> = [];
	const seenSSRCs = new Set<number>();
	for (const [key, value] of Object.entries(data)) {
		if (isMediaSinkWantsReservedKey(key) || !isDecimalKey(key)) {
			continue;
		}
		invariant(isCanonicalPositiveSSRCKey(key), `media sink wants top-level key must be a canonical SSRC: ${key}`);
		invariant(entries.length < MEDIA_SINK_WANTS_SSRC_MAX, 'media sink wants exceeds its bound');
		const ssrc = Number(key);
		invariant(!seenSSRCs.has(ssrc), `media sink wants top-level keys must not alias SSRC ${ssrc}`);
		seenSSRCs.add(ssrc);
		entries.push({
			ssrc,
			quality: requireMediaSinkWantsQuality(value, `media sink wants SSRC ${key}`),
			pixelCount: pixelCounts.get(ssrc) ?? null,
		});
	}
	return entries;
}

function parseMediaSinkWantsPixelCounts(value: unknown): ReadonlyMap<number, number> {
	if (value == null) {
		return new Map();
	}
	invariant(isRecord(value), 'media sink wants pixelCounts must be an object');
	const counts = new Map<number, number>();
	const seenSSRCs = new Set<number>();
	for (const [key, pixelCount] of Object.entries(value)) {
		if (!isDecimalKey(key)) {
			continue;
		}
		invariant(isCanonicalPositiveSSRCKey(key), `media sink wants pixelCounts key must be a canonical SSRC: ${key}`);
		invariant(counts.size < MEDIA_SINK_WANTS_SSRC_MAX, 'media sink wants pixelCounts exceeds its bound');
		const ssrc = Number(key);
		invariant(!seenSSRCs.has(ssrc), `media sink wants pixelCounts keys must not alias SSRC ${ssrc}`);
		seenSSRCs.add(ssrc);
		counts.set(ssrc, requireFiniteNonNegativeNumber(pixelCount, `media sink wants pixelCounts.${key}`));
	}
	return counts;
}

function isDecimalKey(key: string): boolean {
	return /^[0-9]+$/.test(key);
}

function isCanonicalPositiveSSRCKey(key: string): boolean {
	if (!isDecimalKey(key)) {
		return false;
	}
	const ssrc = Number(key);
	return Number.isSafeInteger(ssrc) && ssrc > 0 && ssrc <= UINT32_MAX && key === String(ssrc);
}
