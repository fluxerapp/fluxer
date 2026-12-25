// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, createHmac, randomUUID, timingSafeEqual} from 'node:crypto';
import {parseUntrustedJson} from '@app/api/utils/LosslessJsonParser';

export const FLUXER_VOICE_CONNECT_AUDIENCE = 'fluxer-voice-connect';
const FLUXER_VOICE_CONTROL_AUDIENCE = 'fluxer-voice-control';
export const FLUXER_VOICE_EVENT_AUDIENCE = 'fluxer-voice-event';
export const FLUXER_VOICE_CLOCK_TOLERANCE_SECONDS = 60;
export const FLUXER_VOICE_CONTROL_PATH_PREFIX = '/_fluxer/v1/';

const CONTROL_TOKEN_TTL_SECONDS = 60;

const ALGORITHM = 'HS256';
const TOKEN_TYPE = 'JWT';

interface FluxerVoiceJwtHeader {
	alg: string;
	kid: string;
	typ?: string;
}

type FluxerVoiceJwtError =
	| 'malformed'
	| 'bad_alg'
	| 'wrong_iss'
	| 'bad_signature'
	| 'wrong_aud'
	| 'expired'
	| 'not_yet_valid'
	| 'lifetime_too_long'
	| 'bad_body_hash';

export type FluxerVoiceJwtResult<T> = {ok: true; claims: T} | {ok: false; error: FluxerVoiceJwtError};

interface VerifyHs256Options {
	aud: string;
	issuer: string;
	secrets: ReadonlyArray<string>;
	nowMs: number;
	toleranceSec: number;
}

export function fluxerVoiceJwtHeader(kid: string): FluxerVoiceJwtHeader {
	return {alg: ALGORITHM, kid, typ: TOKEN_TYPE};
}

export function signHs256(header: object, claims: object, secret: string): string {
	const signingInput = `${encodeSegment(header)}.${encodeSegment(claims)}`;
	return `${signingInput}.${mac(secret, signingInput).toString('base64url')}`;
}

export function signFluxerVoiceControlToken(
	keys: {apiKey: string; apiSecret: string},
	path: string,
	body: string,
): string {
	const iat = Math.floor(Date.now() / 1000);
	const claims = {
		aud: FLUXER_VOICE_CONTROL_AUDIENCE,
		exp: iat + CONTROL_TOKEN_TTL_SECONDS,
		iat,
		iss: keys.apiKey,
		jti: randomUUID(),
		method: 'POST',
		path,
		sha256: bodySha256(body),
	};
	return signHs256(fluxerVoiceJwtHeader(keys.apiKey), claims, keys.apiSecret);
}

export function verifyHs256(token: string, options: VerifyHs256Options): FluxerVoiceJwtResult<Record<string, unknown>> {
	const segments = token.split('.');
	if (segments.length !== 3) return failure('malformed');
	const [headerSegment, payloadSegment, signatureSegment] = segments as [string, string, string];
	const header = decodeObject(headerSegment);
	if (header === null || typeof header['alg'] !== 'string' || typeof header['kid'] !== 'string') {
		return failure('malformed');
	}
	if (header['alg'] !== ALGORITHM) return failure('bad_alg');
	if (header['kid'] !== options.issuer) return failure('wrong_iss');
	const signature = decodeCanonical(signatureSegment);
	if (signature === null) return failure('malformed');
	const signingInput = `${headerSegment}.${payloadSegment}`;
	const verified = options.secrets.some((secret) => {
		if (secret === '') return false;
		const expected = mac(secret, signingInput);
		return expected.length === signature.length && timingSafeEqual(expected, signature);
	});
	if (!verified) return failure('bad_signature');
	const claims = decodeObject(payloadSegment);
	if (claims === null || typeof claims['iss'] !== 'string' || typeof claims['aud'] !== 'string') {
		return failure('malformed');
	}
	const exp = claims['exp'];
	const nbf = claims['nbf'] ?? 0;
	if (!isNonNegativeInteger(exp) || !isNonNegativeInteger(nbf)) return failure('malformed');
	if (claims['iss'] !== options.issuer) return failure('wrong_iss');
	if (claims['aud'] !== options.aud) return failure('wrong_aud');
	const nowSeconds = Math.floor(options.nowMs / 1000);
	if (nbf > nowSeconds + options.toleranceSec) return failure('not_yet_valid');
	if (nowSeconds > exp + options.toleranceSec) return failure('expired');
	return {ok: true, claims};
}

export function bodySha256(body: string): string {
	return createHash('sha256').update(body).digest('base64');
}

export function isNonNegativeInteger(value: unknown): value is number {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= 0;
}

function failure(error: FluxerVoiceJwtError): {ok: false; error: FluxerVoiceJwtError} {
	return {ok: false, error};
}

function mac(secret: string, signingInput: string): Buffer {
	return createHmac('sha256', secret).update(signingInput).digest();
}

function encodeSegment(value: object): string {
	return Buffer.from(JSON.stringify(value), 'utf8').toString('base64url');
}

function decodeCanonical(segment: string): Buffer | null {
	const bytes = Buffer.from(segment, 'base64url');
	return bytes.toString('base64url') === segment ? bytes : null;
}

function decodeObject(segment: string): Record<string, unknown> | null {
	const bytes = decodeCanonical(segment);
	if (bytes === null) return null;
	try {
		const value: unknown = parseUntrustedJson(bytes.toString('utf8'));
		return value !== null && typeof value === 'object' && !Array.isArray(value)
			? (value as Record<string, unknown>)
			: null;
	} catch {
		return null;
	}
}
