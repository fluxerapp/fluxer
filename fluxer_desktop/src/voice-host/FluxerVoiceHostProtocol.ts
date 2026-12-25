// SPDX-License-Identifier: AGPL-3.0-or-later

export const FLUXER_VOICE_HOST_SERVICE_NAME = 'Fluxer Voice';

export const FLUXER_VOICE_HOST_OUTPUT_FILE_NAME = 'FluxerVoiceHost.cjs';

export const FLUXER_VOICE_HOST_ENGINE_METHODS = [
	'getCapabilities',
	'command',
	'pushScreenAudioPcm',
	'pushEncodedVideo',
	'onEvent',
	'shutdown',
] as const;

export type FluxerVoiceHostEngineMethod = (typeof FLUXER_VOICE_HOST_ENGINE_METHODS)[number];

const FLUXER_VOICE_PORTAL_SELECTIONS = ['monitor', 'window', 'any'] as const;

export type FluxerVoicePortalSelection = (typeof FLUXER_VOICE_PORTAL_SELECTIONS)[number];

export type FluxerVoiceRestoreTokens = Readonly<Partial<Record<FluxerVoicePortalSelection, string>>>;

export interface FluxerVoiceRestoreTokenUpdate {
	readonly type: 'restoreToken';
	readonly selection: FluxerVoicePortalSelection;
	readonly token: string | null;
}

export type MainToFluxerVoiceHostMessage =
	| {
			readonly type: 'attach';
			readonly parentWindow: string;
			readonly restoreTokens: FluxerVoiceRestoreTokens;
			readonly cachedCapabilities?: unknown;
	  }
	| FluxerVoiceRestoreTokenUpdate
	| {readonly type: 'warm'}
	| {
			readonly type: 'screenAudioPcm';
			readonly sampleRate: number;
			readonly channels: number;
			readonly samples: Float32Array;
	  }
	| {readonly type: 'screenAudioPort'}
	| {readonly type: 'previewSurfaceRefused'; readonly slot: number}
	| {readonly type: 'previewEndpoint'; readonly endpoint: string}
	| {readonly type: 'shutdown'};

export const FLUXER_VOICE_PREVIEW_SURFACE_EXPORTED_KIND = 'screenPreviewSurfaceExported';

export const FLUXER_VOICE_SCREEN_RESTORE_TOKEN_KIND = 'screenRestoreToken';

export type FluxerVoiceHostToMainMessage =
	| {readonly type: 'warmed'; readonly ok: boolean}
	| {readonly type: 'previewSurface'; readonly surface: unknown}
	| {readonly type: 'previewEndpointRequest'}
	| FluxerVoiceRestoreTokenUpdate;

export function readFluxerVoiceHostWarmed(message: unknown): {readonly ok: boolean} | null {
	if (typeof message !== 'object' || message === null || (message as {type?: unknown}).type !== 'warmed') {
		return null;
	}
	const ok = (message as {ok?: unknown}).ok;
	return typeof ok === 'boolean' ? {ok} : null;
}

const FLUXER_VOICE_PARENT_WINDOW_PATTERN = /^(?:[0-9a-f]{8}|[0-9a-f]{16})$/;

const FLUXER_VOICE_PREVIEW_ENDPOINT_PATTERN =
	/^(?:com\.fluxer\.voice\.preview\.[0-9]+\.[0-9a-f]{16}|fluxer-voice-preview-[0-9]+-[0-9a-f]{16}|[1-9][0-9]{0,9})$/;

export function readFluxerVoicePreviewEndpoint(value: unknown): string {
	return typeof value === 'string' && FLUXER_VOICE_PREVIEW_ENDPOINT_PATTERN.test(value) ? value : '';
}

export function readFluxerVoicePreviewSlot(value: unknown): number | null {
	return typeof value === 'number' && Number.isInteger(value) && value > 0 && value <= 0xffff_ffff ? value : null;
}

export function readFluxerVoiceParentWindow(value: unknown): string {
	return typeof value === 'string' && FLUXER_VOICE_PARENT_WINDOW_PATTERN.test(value) ? value : '';
}

const FLUXER_VOICE_PORTAL_SOURCE_PATTERN = /^portal:(monitor|window|any):0$/;

const FLUXER_VOICE_RESTORE_TOKEN_PATTERN = /^[\x21-\x7e]{1,512}$/;

export function readFluxerVoicePortalSelection(sourceId: unknown): FluxerVoicePortalSelection | null {
	if (typeof sourceId !== 'string') {
		return null;
	}
	const match = FLUXER_VOICE_PORTAL_SOURCE_PATTERN.exec(sourceId);
	return match === null ? null : (match[1] as FluxerVoicePortalSelection);
}

function readFluxerVoiceRestoreSelection(value: unknown): FluxerVoicePortalSelection | null {
	return (FLUXER_VOICE_PORTAL_SELECTIONS as ReadonlyArray<unknown>).includes(value)
		? (value as FluxerVoicePortalSelection)
		: null;
}

export function readFluxerVoiceRestoreToken(value: unknown): string | null {
	return typeof value === 'string' && FLUXER_VOICE_RESTORE_TOKEN_PATTERN.test(value) ? value : null;
}

export function readFluxerVoiceRestoreTokens(value: unknown): FluxerVoiceRestoreTokens {
	const tokens: Partial<Record<FluxerVoicePortalSelection, string>> = {};
	if (typeof value !== 'object' || value === null) {
		return tokens;
	}
	for (const selection of FLUXER_VOICE_PORTAL_SELECTIONS) {
		const token = readFluxerVoiceRestoreToken((value as Record<string, unknown>)[selection]);
		if (token !== null) {
			tokens[selection] = token;
		}
	}
	return tokens;
}

export function readFluxerVoiceRestoreTokenUpdate(message: unknown): FluxerVoiceRestoreTokenUpdate | null {
	if (typeof message !== 'object' || message === null) {
		return null;
	}
	const {type, selection, token} = message as Record<string, unknown>;
	const kind = readFluxerVoiceRestoreSelection(selection);
	if (type !== 'restoreToken' || kind === null) {
		return null;
	}
	if (token === null) {
		return {type: 'restoreToken', selection: kind, token: null};
	}
	const valid = readFluxerVoiceRestoreToken(token);
	return valid === null ? null : {type: 'restoreToken', selection: kind, token: valid};
}
