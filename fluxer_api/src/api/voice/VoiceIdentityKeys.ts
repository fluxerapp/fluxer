// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, createPublicKey, type KeyObject, verify} from 'node:crypto';

export const DAVE_KEY_VERSION = 2;
const VOICE_IDENTITY_KEY_SLOTS_MAX = 16;
export const AUTH_SESSION_ID_HASH_BYTES = 32;
const MLDSA65_PUBLIC_KEY_BYTES = 1_952;
const MLDSA65_SIGNATURE_BYTES = 3_309;
const P256_PUBLIC_KEY_BYTES = 65;
const DAVE_PUBLIC_KEY_BYTES = MLDSA65_PUBLIC_KEY_BYTES + P256_PUBLIC_KEY_BYTES;
const DAVE_SELF_SIGNATURE_BYTES_MAX = MLDSA65_SIGNATURE_BYTES + 72;
const COMPOSITE_SIGNATURE_PREFIX = Buffer.from('CompositeAlgorithmSignatures2025');
const COMPOSITE_SIGNATURE_LABEL = Buffer.from('COMPSIG-MLDSA65-ECDSA-P256-SHA512');
const ECDSA_SIGNATURE_BYTES_MIN = 8;
const P256_ORDER = 0xffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551n;
const P256_HALF_ORDER = P256_ORDER >> 1n;
const MLS_OPAQUE_SHORT_LENGTH_MAX = 63;
const MLS_OPAQUE_LENGTH_MAX = 16_383;
const STATIC_CLIENT_SESSION_ID_LABEL = Buffer.from('fluxer.dave.static-client-session-id');
const DAVE_SELF_SIGNATURE_LABEL = Buffer.from('MLS 1.0 FluxerSelfSignature');
const STATIC_CLIENT_SESSION_ID_PATTERN = /^[0-9a-f]{8}-[0-9a-f]{4}-8[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/;

export interface VoiceIdentityKeySlot {
	readonly keyVersion: number;
	readonly slot: number;
	readonly staticClientSessionId: string;
	readonly lastUsedAt: Date;
}

export type VoiceIdentityKeyPlacement<Slot extends VoiceIdentityKeySlot> =
	| {readonly kind: 'replace'; readonly existing: Slot}
	| {readonly kind: 'insert'; readonly slot: number}
	| {readonly kind: 'evict'; readonly existing: Slot};

export function deriveStaticClientSessionId(authSessionIdHash: Uint8Array): string {
	if (authSessionIdHash.byteLength !== AUTH_SESSION_ID_HASH_BYTES) {
		throw new Error('Auth session id hash must contain exactly 32 bytes');
	}
	const digest = createHash('sha256')
		.update(STATIC_CLIENT_SESSION_ID_LABEL)
		.update(Buffer.from([0]))
		.update(authSessionIdHash)
		.digest();
	const bytes = Buffer.from(digest.subarray(0, 16));
	bytes.writeUInt8((bytes.readUInt8(6) & 0x0f) | 0x80, 6);
	bytes.writeUInt8((bytes.readUInt8(8) & 0x3f) | 0x80, 8);
	const hex = bytes.toString('hex');
	return `${hex.slice(0, 8)}-${hex.slice(8, 12)}-${hex.slice(12, 16)}-${hex.slice(16, 20)}-${hex.slice(20)}`;
}

function isStaticClientSessionId(value: string): boolean {
	return STATIC_CLIENT_SESSION_ID_PATTERN.test(value);
}

interface CompositePublicKey {
	readonly mldsa: KeyObject;
	readonly ecdsa: KeyObject;
}

function importCompositePublicKey(publicKey: Uint8Array): CompositePublicKey | null {
	if (publicKey.byteLength !== DAVE_PUBLIC_KEY_BYTES) return null;
	if (publicKey[MLDSA65_PUBLIC_KEY_BYTES] !== 0x04) return null;
	const bytes = Buffer.from(publicKey);
	try {
		return {
			mldsa: createPublicKey({
				key: bytes.subarray(0, MLDSA65_PUBLIC_KEY_BYTES),
				format: 'raw-public',
				asymmetricKeyType: 'ml-dsa-65',
			}),
			ecdsa: createPublicKey({
				key: bytes.subarray(MLDSA65_PUBLIC_KEY_BYTES),
				format: 'raw-public',
				asymmetricKeyType: 'ec',
				namedCurve: 'P-256',
			}),
		};
	} catch {
		return null;
	}
}

export function validateDavePublicKey(publicKey: Uint8Array): boolean {
	return importCompositePublicKey(publicKey) !== null;
}

function derInteger(signature: Uint8Array, at: number): {value: bigint; next: number} | null {
	if (signature[at] !== 0x02) return null;
	const length = signature[at + 1];
	if (length === undefined || length === 0 || length > 33) return null;
	const start = at + 2;
	const end = start + length;
	if (end > signature.byteLength) return null;
	const first = signature[start]!;
	if (first & 0x80) return null;
	if (first === 0 && (length === 1 || (signature[start + 1]! & 0x80) === 0)) return null;
	const value = BigInt(`0x${Buffer.from(signature.subarray(start, end)).toString('hex')}`);
	return {value, next: end};
}

function isStrictLowSEcdsaSignature(signature: Uint8Array): boolean {
	if (signature.byteLength < ECDSA_SIGNATURE_BYTES_MIN || signature.byteLength > 72) return false;
	if (signature[0] !== 0x30 || signature[1] !== signature.byteLength - 2) return false;
	const r = derInteger(signature, 2);
	if (r === null) return false;
	const s = derInteger(signature, r.next);
	if (s === null || s.next !== signature.byteLength) return false;
	if (r.value === 0n || r.value >= P256_ORDER) return false;
	return s.value !== 0n && s.value <= P256_HALF_ORDER;
}

function compositeMessageRepresentative(message: Uint8Array): Buffer {
	return Buffer.concat([
		COMPOSITE_SIGNATURE_PREFIX,
		COMPOSITE_SIGNATURE_LABEL,
		Buffer.from([0]),
		createHash('sha512').update(message).digest(),
	]);
}

function verifyCompositeSignature(publicKey: Uint8Array, message: Uint8Array, signature: Uint8Array): boolean {
	if (signature.byteLength < MLDSA65_SIGNATURE_BYTES + ECDSA_SIGNATURE_BYTES_MIN) return false;
	if (signature.byteLength > DAVE_SELF_SIGNATURE_BYTES_MAX) return false;
	const key = importCompositePublicKey(publicKey);
	if (key === null) return false;
	const bytes = Buffer.from(signature);
	const mldsaSignature = bytes.subarray(0, MLDSA65_SIGNATURE_BYTES);
	const ecdsaSignature = bytes.subarray(MLDSA65_SIGNATURE_BYTES);
	if (!isStrictLowSEcdsaSignature(ecdsaSignature)) return false;
	const representative = compositeMessageRepresentative(message);
	try {
		return (
			verify(null, representative, {key: key.mldsa, context: COMPOSITE_SIGNATURE_LABEL}, mldsaSignature) &&
			verify('sha256', representative, {key: key.ecdsa, dsaEncoding: 'der'}, ecdsaSignature)
		);
	} catch {
		return false;
	}
}

export function daveKeyId(publicKey: Uint8Array): string {
	return createHash('sha256').update(publicKey).digest('base64url');
}

function encodeMlsOpaque(value: Uint8Array): Buffer {
	if (value.byteLength > MLS_OPAQUE_LENGTH_MAX) {
		throw new Error('MLS opaque value is too long');
	}
	if (value.byteLength <= MLS_OPAQUE_SHORT_LENGTH_MAX) {
		return Buffer.concat([Buffer.from([value.byteLength]), value]);
	}
	const length = Buffer.alloc(2);
	length.writeUInt16BE(0x4000 | value.byteLength);
	return Buffer.concat([length, value]);
}

function daveSelfSignatureMessage(staticClientSessionId: string, publicKey: Uint8Array): Buffer {
	return Buffer.concat([Buffer.from(`${staticClientSessionId}:`), publicKey]);
}

function daveSelfSignatureContent(staticClientSessionId: string, publicKey: Uint8Array): Buffer {
	return Buffer.concat([
		encodeMlsOpaque(DAVE_SELF_SIGNATURE_LABEL),
		encodeMlsOpaque(daveSelfSignatureMessage(staticClientSessionId, publicKey)),
	]);
}

export function verifySelfSignature(
	staticClientSessionId: string,
	publicKey: Uint8Array,
	signature: Uint8Array,
): boolean {
	if (!isStaticClientSessionId(staticClientSessionId)) return false;
	return verifyCompositeSignature(publicKey, daveSelfSignatureContent(staticClientSessionId, publicKey), signature);
}

function selectSlot(
	existing: ReadonlyArray<Pick<VoiceIdentityKeySlot, 'keyVersion' | 'slot'>>,
	keyVersion: number,
	staticClientSessionId: string,
): number | null {
	const start =
		createHash('sha256').update(staticClientSessionId).digest().readUInt32BE(0) % VOICE_IDENTITY_KEY_SLOTS_MAX;
	const occupied = new Set(existing.filter((key) => key.keyVersion === keyVersion).map((key) => key.slot));
	for (let offset = 0; offset < VOICE_IDENTITY_KEY_SLOTS_MAX; offset++) {
		const slot = (start + offset) % VOICE_IDENTITY_KEY_SLOTS_MAX;
		if (!occupied.has(slot)) return slot;
	}
	return null;
}

export function placeVoiceIdentityKey<Slot extends VoiceIdentityKeySlot>(
	existing: ReadonlyArray<Slot>,
	keyVersion: number,
	staticClientSessionId: string,
): VoiceIdentityKeyPlacement<Slot> {
	const sameVersion = existing.filter((key) => key.keyVersion === keyVersion);
	const current = sameVersion.find((key) => key.staticClientSessionId === staticClientSessionId);
	if (current) return {kind: 'replace', existing: current};
	const slot = selectSlot(sameVersion, keyVersion, staticClientSessionId);
	if (slot !== null) return {kind: 'insert', slot};
	const leastRecentlyUsed = sameVersion.reduce((oldest, key) =>
		key.lastUsedAt.getTime() < oldest.lastUsedAt.getTime() ? key : oldest,
	);
	return {kind: 'evict', existing: leastRecentlyUsed};
}
