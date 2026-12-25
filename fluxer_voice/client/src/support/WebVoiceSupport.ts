// SPDX-License-Identifier: AGPL-3.0-or-later

declare const FLUXER_VOICE_CLIENT_ENABLED: boolean | undefined;

export const FLUXER_VOICE_DESKTOP_MIN_CHROMIUM = 152;

export type FluxerVoiceJoinGateReason =
	| 'CLIENT_DISABLED'
	| 'INSECURE_ORIGIN'
	| 'DESKTOP_SHELL_TOO_OLD'
	| 'FIREFOX_ANDROID'
	| 'NO_WEBTRANSPORT'
	| 'NO_WEBCODECS'
	| 'NO_WASM_SIMD'
	| 'NO_AUDIO_WORKLET'
	| 'OPUS_UNSUPPORTED';

export type FluxerVoiceJoinGate = {ok: true} | {ok: false; reason: FluxerVoiceJoinGateReason};

export type FluxerVoicePreJoinDecision =
	| {type: 'refuse'; reason: FluxerVoiceJoinGateReason}
	| {type: 'send'; withField: boolean};

export interface FluxerVoiceTargetVoiceState {
	readonly fluxer_voice?: boolean;
}

export interface FluxerVoiceGatewayRefusal {
	readonly code: string;
	readonly fluxer_voice?: unknown;
}

type GlobalApi = {isConfigSupported?: unknown; prototype?: Record<string, unknown>} | undefined;

const scope = globalThis;

const g = scope as unknown as Record<string, GlobalApi>;

const OPUS_PROBE_TIMEOUT_MS = 250;

const SIMD128_MODULE = new Uint8Array([
	0, 97, 115, 109, 1, 0, 0, 0, 1, 5, 1, 96, 0, 1, 123, 3, 2, 1, 0, 10, 10, 1, 8, 0, 65, 0, 253, 15, 253, 98, 11,
]);

const OK: FluxerVoiceJoinGate = {ok: true};

let opusSupported = false;
let opusProbe: Promise<void> | null = null;

const has = (name: string): boolean => name in g;

const isFunction = (owner: Record<string, unknown> | GlobalApi, key: string): boolean =>
	typeof owner?.[key as keyof typeof owner] === 'function';

function startOpusProbe(): Promise<void> | null {
	if (opusSupported || opusProbe !== null || !has('AudioEncoder')) return opusProbe;
	try {
		const probe: Promise<void> = AudioEncoder.isConfigSupported({codec: 'opus', sampleRate: 48000, numberOfChannels: 1})
			.then(
				(support) => {
					opusSupported ||= support.supported === true;
				},
				() => {},
			)
			.finally(() => {
				if (opusProbe === probe) opusProbe = null;
			});
		opusProbe = probe;
	} catch {}
	return opusProbe;
}

function desktopShellTooOld(userAgent: string): boolean {
	if (!userAgent.includes('Electron/')) return false;
	const major = /Chrome\/(\d+)/.exec(userAgent);
	return major === null || Number(major[1]) < FLUXER_VOICE_DESKTOP_MIN_CHROMIUM;
}

function webCodecsSupported(): boolean {
	return (
		['AudioEncoder', 'VideoEncoder', 'VideoDecoder'].every((name) => isFunction(g[name], 'isConfigSupported')) &&
		['AudioDecoder', 'VideoFrame', 'AudioData', 'OffscreenCanvas'].every(has) &&
		isFunction(g.HTMLCanvasElement?.prototype, 'transferControlToOffscreen') &&
		(has('MediaStreamTrackProcessor') || isFunction(g.HTMLVideoElement?.prototype, 'requestVideoFrameCallback'))
	);
}

function wasmSimdSupported(): boolean {
	try {
		return WebAssembly.validate(SIMD128_MODULE);
	} catch {
		return false;
	}
}

function capabilityFailure(): FluxerVoiceJoinGateReason | null {
	if (!has('WebTransport')) return 'NO_WEBTRANSPORT';
	if (!webCodecsSupported()) return 'NO_WEBCODECS';
	if (!wasmSimdSupported()) return 'NO_WASM_SIMD';
	if (!isFunction(g, 'AudioWorkletNode')) return 'NO_AUDIO_WORKLET';
	return null;
}

function gateFailure(withOpus: boolean): FluxerVoiceJoinGateReason | null {
	if (typeof FLUXER_VOICE_CLIENT_ENABLED !== 'undefined' && FLUXER_VOICE_CLIENT_ENABLED === false) {
		return 'CLIENT_DISABLED';
	}
	if (scope.isSecureContext !== true || typeof scope.crypto?.subtle !== 'object') {
		return 'INSECURE_ORIGIN';
	}
	const userAgent = scope.navigator?.userAgent ?? '';
	if (desktopShellTooOld(userAgent)) return 'DESKTOP_SHELL_TOO_OLD';
	const failure = capabilityFailure() ?? (withOpus && !opusSupported ? 'OPUS_UNSUPPORTED' : null);
	return failure !== null && /Android.*Firefox\//.test(userAgent) ? 'FIREFOX_ANDROID' : failure;
}

function gate(): FluxerVoiceJoinGate {
	const reason = gateFailure(true);
	return reason === null ? OK : {ok: false, reason};
}

export function fluxerVoiceJoinGate(): FluxerVoiceJoinGate {
	if (gateFailure(false) === null) startOpusProbe();
	return gate();
}

export async function awaitFluxerVoiceJoinGate(): Promise<FluxerVoiceJoinGate> {
	const probe = gateFailure(false) === null ? startOpusProbe() : null;
	if (probe !== null) {
		await Promise.race([probe, new Promise((resolve) => setTimeout(resolve, OPUS_PROBE_TIMEOUT_MS))]);
		if (opusProbe === probe) opusProbe = null;
	}
	return gate();
}

export function fluxerVoicePreJoinDecision(
	targetVoiceStates: Iterable<FluxerVoiceTargetVoiceState>,
	gate: FluxerVoiceJoinGate,
): FluxerVoicePreJoinDecision {
	if (gate.ok) return {type: 'send', withField: true};
	for (const state of targetVoiceStates) {
		if (state.fluxer_voice === true) return {type: 'refuse', reason: gate.reason};
	}
	return {type: 'send', withField: false};
}

export function fluxerVoiceRefusalReason(
	refusal: FluxerVoiceGatewayRefusal,
	gate: FluxerVoiceJoinGate | null,
): FluxerVoiceJoinGateReason | null {
	if (refusal.fluxer_voice !== true || gate === null || gate.ok) return null;
	return gate.reason;
}

startOpusProbe();
