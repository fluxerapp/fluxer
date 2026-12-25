// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import type {SSRC} from './MediaEngineTypes';
import {VoiceVideoSource} from './VoiceProtocol';

export const VOICE_QOS_LIMITS_VERSION = 2;
export const VOICE_QOS_RECEIVE_BUDGET_VERSION = 2;
const VOICE_QOS_CLAIM_VERSION = 1;
export const VOICE_QOS_IDENTIFY_FIELD = 'qos_limits';
export const VOICE_QOS_ACK_INTERVAL_MS = 500;
export const VOICE_QOS_RECEIVE_BUDGET_REPORT_INTERVAL_MS = 1_000;
const VOICE_QOS_REPORT_INTERVAL_MIN_MS = 1_000;
const VOICE_QOS_REPORT_INTERVAL_MAX_MS = 60_000;
const VOICE_QOS_LAYERS_MAX = 16;
const VOICE_QOS_SOURCES_MAX = 4;
const VOICE_QOS_REPORTS_MAX = 64;
const VOICE_QOS_REVISION_MAX = Number.MAX_SAFE_INTEGER;
const VOICE_QOS_BITRATE_MAX_BPS = 100_000_000;
const VOICE_QOS_AUDIO_BITRATE_MAX_BPS = 512_000;
const VOICE_QOS_FRAMERATE_MAX = 240;
const VOICE_QOS_EDGE_MAX = 16_384;
const VOICE_QOS_PIXELS_MAX = VOICE_QOS_EDGE_MAX * VOICE_QOS_EDGE_MAX;
const VOICE_QOS_GRACE_MAX_MS = 60_000;
const VOICE_QOS_BUDGET_LIVE_VIDEOS_MAX = 4_096;
const VOICE_QOS_BUDGET_PIXELS_PER_SECOND_MAX = VOICE_QOS_PIXELS_MAX * VOICE_QOS_FRAMERATE_MAX;
const VOICE_QOS_SINK_STATE_FIELDS: ReadonlySet<string> = new Set(['revision', 'sinks']);
const VOICE_QOS_SINK_STATE_ENTRY_FIELDS: ReadonlySet<string> = new Set(['ssrc', 'state', 'rid']);
const JWT_SEGMENTS = 3;

export const VoiceQosReason = Object.freeze({
	ENTITLEMENT: 'entitlement',
	CHANNEL: 'channel',
	COMMUNITY: 'community',
	STAFF: 'staff',
	NODE_BUSY: 'node_busy',
	NETWORK: 'network',
	OVER_LIMIT: 'over_limit',
	RESTORED: 'restored',
} as const);

export type VoiceQosReason = (typeof VoiceQosReason)[keyof typeof VoiceQosReason];

const VOICE_QOS_REASONS: ReadonlySet<string> = new Set(Object.values(VoiceQosReason));

export function isVoiceQosReason(value: unknown): value is VoiceQosReason {
	return typeof value === 'string' && VOICE_QOS_REASONS.has(value);
}

export const VoiceQosMode = Object.freeze({
	OFF: 'off',
	OBSERVE: 'observe',
	HINT: 'hint',
	ENFORCE: 'enforce',
} as const);

export type VoiceQosMode = (typeof VoiceQosMode)[keyof typeof VoiceQosMode];

const VOICE_QOS_MODES: ReadonlySet<string> = new Set(Object.values(VoiceQosMode));

export const VoiceQosDegradation = Object.freeze({
	MAINTAIN_RESOLUTION: 'maintain_resolution',
	MAINTAIN_FRAMERATE: 'maintain_framerate',
	BALANCED: 'balanced',
} as const);

export type VoiceQosDegradation = (typeof VoiceQosDegradation)[keyof typeof VoiceQosDegradation];

const VOICE_QOS_DEGRADATIONS: ReadonlySet<string> = new Set(Object.values(VoiceQosDegradation));

export const VoiceQosTier = Object.freeze({
	STANDARD: 'standard',
	PREMIUM: 'premium',
	GUILD_PERK: 'guild_perk',
	STAFF: 'staff',
} as const);

export type VoiceQosTier = (typeof VoiceQosTier)[keyof typeof VoiceQosTier];

const VOICE_QOS_CLAIM_TIERS: Readonly<Record<string, VoiceQosTier>> = Object.freeze({
	s: VoiceQosTier.STANDARD,
	p: VoiceQosTier.PREMIUM,
	g: VoiceQosTier.GUILD_PERK,
	t: VoiceQosTier.STAFF,
});

export interface VoiceQosVideoCeiling {
	readonly maxBitrateBps: number | null;
	readonly maxFramerate: number | null;
	readonly maxPixels: number | null;
	readonly maxLongEdge: number | null;
	readonly maxLayers: number | null;
}

export interface VoiceQosClaim {
	readonly tier: VoiceQosTier | null;
	readonly screen: VoiceQosVideoCeiling;
	readonly camera: VoiceQosVideoCeiling;
	readonly micMaxBitrateBps: number | null;
	readonly screenAudioMaxBitrateBps: number | null;
}

export interface VoiceMediaLimitResolution {
	readonly width: number;
	readonly height: number;
}

export interface VoiceMediaLimitLayer {
	readonly rid: string;
	readonly ssrc: SSRC;
	readonly maxBitrateBps: number;
	readonly maxFramerate: number;
	readonly maxResolution: VoiceMediaLimitResolution | null;
	readonly maxPixels: number | null;
	readonly active: boolean;
}

export interface VoiceMediaLimitSource {
	readonly source: VoiceVideoSource;
	readonly ssrc: SSRC;
	readonly degradation: VoiceQosDegradation;
	readonly active: boolean;
	readonly layers: ReadonlyArray<VoiceMediaLimitLayer>;
}

export interface VoiceMediaLimitAudio {
	readonly micMaxBitrateBps: number | null;
	readonly screenAudioMaxBitrateBps: number | null;
}

export interface VoiceMediaLimitAttest {
	readonly ssrcs: ReadonlyArray<SSRC>;
	readonly intervalMs: number;
}

export interface VoiceMediaLimits {
	readonly revision: number;
	readonly reason: VoiceQosReason;
	readonly mode: VoiceQosMode;
	readonly graceMs: number;
	readonly sources: ReadonlyArray<VoiceMediaLimitSource>;
	readonly audio: VoiceMediaLimitAudio;
	readonly attest: VoiceMediaLimitAttest | null;
}

interface VoiceMediaSinkStateEntry {
	readonly ssrc: number;
	readonly paused: boolean;
	readonly rid: string | null;
}

export interface VoiceMediaSinkState {
	readonly revision: number;
	readonly sinks: ReadonlyArray<VoiceMediaSinkStateEntry>;
}

export interface VoiceMediaLimitsAckLayer {
	readonly ssrc: SSRC;
	readonly width: number;
	readonly height: number;
	readonly framerate: number;
	readonly bitrate: number;
}

export interface VoiceMediaLimitsAck {
	readonly revision: number;
	readonly applied: boolean;
	readonly layers: ReadonlyArray<VoiceMediaLimitsAckLayer>;
}

export interface VoiceMediaReceiveReport {
	readonly ssrc: SSRC;
	readonly decodedWidth: number;
	readonly decodedHeight: number;
	readonly decodedFps: number;
	readonly framesDropped: number;
}

export const VoiceCpuPressure = Object.freeze({
	NOMINAL: 'nominal',
	FAIR: 'fair',
	SERIOUS: 'serious',
	CRITICAL: 'critical',
} as const);

export type VoiceCpuPressure = (typeof VoiceCpuPressure)[keyof typeof VoiceCpuPressure];

const VOICE_CPU_PRESSURES: ReadonlySet<string> = new Set(Object.values(VoiceCpuPressure));

export function isVoiceCpuPressure(value: unknown): value is VoiceCpuPressure {
	return typeof value === 'string' && VOICE_CPU_PRESSURES.has(value);
}

export interface VoiceMediaReceiveBudget {
	readonly maxLiveVideos: number;
	readonly maxDecodedPixelsPerSecond: number;
	readonly cpuPressure: VoiceCpuPressure;
}

export function voiceQosReceiveBudgetNegotiated(version: number): boolean {
	return version >= VOICE_QOS_RECEIVE_BUDGET_VERSION;
}

export interface VoiceStreamGrant {
	readonly maxResolution: VoiceMediaLimitResolution | null;
	readonly maxFramerate: number | null;
	readonly maxBitrateBps: number | null;
}

export interface VoiceReadyStreamQos {
	readonly maxHeight: number | null;
	readonly maxPixels: number | null;
	readonly maxLongEdge: number | null;
}

function isRecord(value: unknown): value is Record<string, unknown> {
	return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function boundedInteger(value: unknown, min: number, max: number): number | null {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= min && value <= max ? value : null;
}

function requireBoundedInteger(value: unknown, min: number, max: number, context: string): number {
	const integer = boundedInteger(value, min, max);
	invariant(integer != null, `${context} must be an integer ${min}-${max}`);
	return integer;
}

function optionalBoundedInteger(
	data: Record<string, unknown>,
	field: string,
	min: number,
	max: number,
	context: string,
): number | null {
	if (!Object.hasOwn(data, field) || data[field] == null) {
		return null;
	}
	return requireBoundedInteger(data[field], min, max, `${context}.${field}`);
}

function requireSsrc(value: unknown, context: string): SSRC {
	return requireBoundedInteger(value, 1, 0xffff_ffff, context);
}

function requireBoolean(value: unknown, context: string): boolean {
	invariant(typeof value === 'boolean', `${context} must be boolean`);
	return value;
}

function base64UrlJson(segment: string): unknown {
	const standard = segment.replaceAll('-', '+').replaceAll('_', '/');
	const binary = atob(standard.padEnd(Math.ceil(standard.length / 4) * 4, '='));
	const bytes = Uint8Array.from(binary, (character) => character.charCodeAt(0));
	return JSON.parse(new TextDecoder('utf-8', {fatal: true}).decode(bytes));
}

function claimCeiling(value: unknown): VoiceQosVideoCeiling {
	const data = isRecord(value) ? value : {};
	return {
		maxBitrateBps: boundedInteger(data.b, 1, VOICE_QOS_BITRATE_MAX_BPS),
		maxFramerate: boundedInteger(data.f, 1, VOICE_QOS_FRAMERATE_MAX),
		maxPixels: boundedInteger(data.p, 1, VOICE_QOS_PIXELS_MAX),
		maxLongEdge: boundedInteger(data.e, 1, VOICE_QOS_EDGE_MAX),
		maxLayers: boundedInteger(data.l, 1, VOICE_QOS_LAYERS_MAX),
	};
}

export function decodeVoiceQosClaim(token: string): VoiceQosClaim | null {
	const segments = token.split('.');
	if (segments.length !== JWT_SEGMENTS || segments[1] == null || segments[1].length === 0) {
		return null;
	}
	let payload: unknown;
	try {
		payload = base64UrlJson(segments[1]);
	} catch {
		return null;
	}
	if (!isRecord(payload) || !isRecord(payload.qos) || payload.qos.v !== VOICE_QOS_CLAIM_VERSION) {
		return null;
	}
	const qos = payload.qos;
	const audio = isRecord(qos.a) ? qos.a : {};
	return {
		tier: typeof qos.t === 'string' ? (VOICE_QOS_CLAIM_TIERS[qos.t] ?? null) : null,
		screen: claimCeiling(qos.s),
		camera: claimCeiling(qos.k),
		micMaxBitrateBps: boundedInteger(audio.m, 1, VOICE_QOS_AUDIO_BITRATE_MAX_BPS),
		screenAudioMaxBitrateBps: boundedInteger(audio.s, 1, VOICE_QOS_AUDIO_BITRATE_MAX_BPS),
	};
}

export function decodeVoiceReadyQosVersion(data: Record<string, unknown>): number {
	if (!Object.hasOwn(data, VOICE_QOS_IDENTIFY_FIELD)) {
		return 0;
	}
	return requireBoundedInteger(
		data[VOICE_QOS_IDENTIFY_FIELD],
		1,
		VOICE_QOS_LIMITS_VERSION,
		`voice ready ${VOICE_QOS_IDENTIFY_FIELD}`,
	);
}

export function decodeVoiceReadyStreamQos(data: Record<string, unknown>, context: string): VoiceReadyStreamQos {
	return {
		maxHeight: decodeReadyResolutionHeight(data.max_resolution, `${context}.max_resolution`),
		maxPixels: optionalBoundedInteger(data, 'max_pixels', 1, VOICE_QOS_PIXELS_MAX, context),
		maxLongEdge: optionalBoundedInteger(data, 'max_long_edge', 1, VOICE_QOS_EDGE_MAX, context),
	};
}

function decodeReadyResolutionHeight(value: unknown, context: string): number | null {
	if (value == null) {
		return null;
	}
	invariant(isRecord(value), `${context} must be an object`);
	if (value.type === 'source') {
		return null;
	}
	return decodeResolution(value, context)?.height ?? null;
}

function decodeResolution(value: unknown, context: string): VoiceMediaLimitResolution | null {
	if (value == null) {
		return null;
	}
	invariant(isRecord(value), `${context} must be an object`);
	invariant(value.type === 'fixed', `${context}.type must be fixed`);
	return {
		width: requireBoundedInteger(value.width, 1, VOICE_QOS_EDGE_MAX, `${context}.width`),
		height: requireBoundedInteger(value.height, 1, VOICE_QOS_EDGE_MAX, `${context}.height`),
	};
}

export function decodeVoiceStreamGrant(data: Record<string, unknown>, context: string): VoiceStreamGrant | null {
	const maxResolution = decodeResolution(data.max_resolution, `${context}.max_resolution`);
	const maxFramerate = optionalBoundedInteger(data, 'max_framerate', 1, VOICE_QOS_FRAMERATE_MAX, context);
	const maxBitrateBps = optionalBoundedInteger(data, 'max_bitrate', 1, VOICE_QOS_BITRATE_MAX_BPS, context);
	if (maxResolution == null && maxFramerate == null && maxBitrateBps == null) {
		return null;
	}
	return {maxResolution, maxFramerate, maxBitrateBps};
}

function decodeLimitLayer(value: unknown, context: string): VoiceMediaLimitLayer {
	invariant(isRecord(value), `${context} must be an object`);
	invariant(typeof value.rid === 'string' && value.rid.length > 0 && value.rid.length <= 16, `${context}.rid`);
	return {
		rid: value.rid,
		ssrc: requireSsrc(value.ssrc, `${context}.ssrc`),
		maxBitrateBps: requireBoundedInteger(value.max_bitrate, 0, VOICE_QOS_BITRATE_MAX_BPS, `${context}.max_bitrate`),
		maxFramerate: requireBoundedInteger(value.max_framerate, 0, VOICE_QOS_FRAMERATE_MAX, `${context}.max_framerate`),
		maxResolution: decodeResolution(value.max_resolution, `${context}.max_resolution`),
		maxPixels: optionalBoundedInteger(value, 'max_pixels', 1, VOICE_QOS_PIXELS_MAX, context),
		active: requireBoolean(value.active, `${context}.active`),
	};
}

function decodeLimitSource(value: unknown, context: string): VoiceMediaLimitSource {
	invariant(isRecord(value), `${context} must be an object`);
	invariant(
		value.source === VoiceVideoSource.CAMERA || value.source === VoiceVideoSource.SCREEN,
		`${context}.source must be camera or screen`,
	);
	invariant(
		typeof value.degradation === 'string' && VOICE_QOS_DEGRADATIONS.has(value.degradation),
		`${context}.degradation must be known`,
	);
	invariant(Array.isArray(value.layers), `${context}.layers must be an array`);
	invariant(value.layers.length <= VOICE_QOS_LAYERS_MAX, `${context}.layers exceeds its bound`);
	const layers = value.layers.map((layer, index) => decodeLimitLayer(layer, `${context}.layers[${index}]`));
	const ssrcs = new Set(layers.map((layer) => layer.ssrc));
	invariant(ssrcs.size === layers.length, `${context}.layers must name distinct SSRCs`);
	return {
		source: value.source,
		ssrc: requireBoundedInteger(value.ssrc, 0, 0xffff_ffff, `${context}.ssrc`),
		degradation: value.degradation as VoiceQosDegradation,
		active: requireBoolean(value.active, `${context}.active`),
		layers,
	};
}

function decodeLimitAudio(value: unknown): VoiceMediaLimitAudio {
	if (value == null) {
		return {micMaxBitrateBps: null, screenAudioMaxBitrateBps: null};
	}
	invariant(isRecord(value), 'voice media limits audio must be an object');
	return {
		micMaxBitrateBps: audioCap(value, 'mic_max_bitrate'),
		screenAudioMaxBitrateBps: audioCap(value, 'screen_audio_max_bitrate'),
	};
}

function audioCap(value: Record<string, unknown>, field: string): number | null {
	const bps = optionalBoundedInteger(value, field, 0, VOICE_QOS_AUDIO_BITRATE_MAX_BPS, 'audio');
	return bps === 0 ? null : bps;
}

function decodeLimitAttest(value: unknown): VoiceMediaLimitAttest | null {
	if (value == null) {
		return null;
	}
	invariant(isRecord(value), 'voice media limits attest must be an object');
	invariant(Array.isArray(value.ssrcs), 'voice media limits attest ssrcs must be an array');
	invariant(value.ssrcs.length <= VOICE_QOS_REPORTS_MAX, 'voice media limits attest ssrcs exceeds its bound');
	return {
		ssrcs: [...new Set(value.ssrcs.map((ssrc, index) => requireSsrc(ssrc, `attest.ssrcs[${index}]`)))],
		intervalMs: requireBoundedInteger(
			value.interval_ms,
			VOICE_QOS_REPORT_INTERVAL_MIN_MS,
			VOICE_QOS_REPORT_INTERVAL_MAX_MS,
			'voice media limits attest interval_ms',
		),
	};
}

export function decodeVoiceMediaLimits(data: unknown): VoiceMediaLimits {
	invariant(isRecord(data), 'voice media limits payload must be an object');
	invariant(isVoiceQosReason(data.reason), 'voice media limits reason must be known');
	invariant(typeof data.mode === 'string' && VOICE_QOS_MODES.has(data.mode), 'voice media limits mode must be known');
	invariant(Array.isArray(data.sources), 'voice media limits sources must be an array');
	invariant(data.sources.length <= VOICE_QOS_SOURCES_MAX, 'voice media limits sources exceeds its bound');
	const sources = data.sources.map((source, index) =>
		decodeLimitSource(source, `voice media limits sources[${index}]`),
	);
	invariant(
		new Set(sources.map((source) => source.source)).size === sources.length,
		'voice media limits sources must name each source once',
	);
	return {
		revision: requireBoundedInteger(data.revision, 0, VOICE_QOS_REVISION_MAX, 'voice media limits revision'),
		reason: data.reason,
		mode: data.mode as VoiceQosMode,
		graceMs: requireBoundedInteger(data.grace_ms, 0, VOICE_QOS_GRACE_MAX_MS, 'voice media limits grace_ms'),
		sources,
		audio: decodeLimitAudio(data.audio),
		attest: decodeLimitAttest(data.attest),
	};
}

function requireKnownFields(value: Record<string, unknown>, fields: ReadonlySet<string>, context: string): void {
	invariant(
		Object.keys(value).every((field) => fields.has(field)),
		`${context} must not have unknown fields`,
	);
}

function decodeSinkStateEntry(value: unknown, context: string): VoiceMediaSinkStateEntry {
	invariant(isRecord(value), `${context} must be an object`);
	requireKnownFields(value, VOICE_QOS_SINK_STATE_ENTRY_FIELDS, context);
	invariant(value.state === 'forwarded' || value.state === 'paused', `${context}.state must be known`);
	const rid = value.rid ?? null;
	invariant(rid === null || (typeof rid === 'string' && rid.length > 0), `${context}.rid must be a non-empty string`);
	return {
		ssrc: requireBoundedInteger(value.ssrc, 0, 0xffff_ffff, `${context}.ssrc`),
		paused: value.state === 'paused',
		rid,
	};
}

export function decodeVoiceMediaSinkState(data: unknown): VoiceMediaSinkState {
	invariant(isRecord(data), 'voice media sink state payload must be an object');
	requireKnownFields(data, VOICE_QOS_SINK_STATE_FIELDS, 'voice media sink state');
	invariant(Array.isArray(data.sinks), 'voice media sink state sinks must be an array');
	return {
		revision: requireBoundedInteger(data.revision, 0, VOICE_QOS_REVISION_MAX, 'voice media sink state revision'),
		sinks: data.sinks.map((entry, index) => decodeSinkStateEntry(entry, `voice media sink state sinks[${index}]`)),
	};
}

export function voiceMediaLimitsAckPayload(ack: VoiceMediaLimitsAck): Record<string, unknown> {
	invariant(ack.layers.length <= VOICE_QOS_LAYERS_MAX, 'voice media limits ack layers exceeds its bound');
	return {
		revision: requireBoundedInteger(ack.revision, 0, VOICE_QOS_REVISION_MAX, 'voice media limits ack revision'),
		applied: ack.applied,
		layers: ack.layers.map((layer, index) => ({
			ssrc: requireSsrc(layer.ssrc, `voice media limits ack layers[${index}].ssrc`),
			width: requireBoundedInteger(layer.width, 0, VOICE_QOS_EDGE_MAX, 'voice media limits ack width'),
			height: requireBoundedInteger(layer.height, 0, VOICE_QOS_EDGE_MAX, 'voice media limits ack height'),
			framerate: requireBoundedInteger(layer.framerate, 0, VOICE_QOS_FRAMERATE_MAX, 'voice media limits ack framerate'),
			bitrate: requireBoundedInteger(layer.bitrate, 0, VOICE_QOS_BITRATE_MAX_BPS, 'voice media limits ack bitrate'),
		})),
	};
}

function voiceMediaReceiveBudgetPayload(budget: VoiceMediaReceiveBudget): Record<string, unknown> {
	invariant(isVoiceCpuPressure(budget.cpuPressure), 'voice media receive budget cpu_pressure must be known');
	return {
		max_live_videos: requireBoundedInteger(
			budget.maxLiveVideos,
			0,
			VOICE_QOS_BUDGET_LIVE_VIDEOS_MAX,
			'voice media receive budget max_live_videos',
		),
		max_decoded_pixels_per_second: requireBoundedInteger(
			budget.maxDecodedPixelsPerSecond,
			0,
			VOICE_QOS_BUDGET_PIXELS_PER_SECOND_MAX,
			'voice media receive budget max_decoded_pixels_per_second',
		),
		cpu_pressure: budget.cpuPressure,
	};
}

export function voiceMediaReceiveReportPayload(
	reports: ReadonlyArray<VoiceMediaReceiveReport>,
	budget: VoiceMediaReceiveBudget | null = null,
): Record<string, unknown> {
	invariant(
		reports.length <= VOICE_QOS_REPORTS_MAX && (reports.length > 0 || budget != null),
		'voice media receive reports out of bounds',
	);
	return {
		reports: reports.map((report, index) => ({
			ssrc: requireSsrc(report.ssrc, `voice media receive reports[${index}].ssrc`),
			decoded_width: requireBoundedInteger(report.decodedWidth, 0, VOICE_QOS_EDGE_MAX, 'decoded_width'),
			decoded_height: requireBoundedInteger(report.decodedHeight, 0, VOICE_QOS_EDGE_MAX, 'decoded_height'),
			decoded_fps: requireBoundedInteger(report.decodedFps, 0, VOICE_QOS_FRAMERATE_MAX, 'decoded_fps'),
			frames_dropped: requireBoundedInteger(report.framesDropped, 0, 0xffff_ffff, 'frames_dropped'),
		})),
		...(budget == null ? {} : {budget: voiceMediaReceiveBudgetPayload(budget)}),
	};
}
