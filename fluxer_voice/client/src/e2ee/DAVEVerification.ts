// SPDX-License-Identifier: AGPL-3.0-or-later

import {scryptAsync} from '@noble/hashes/scrypt.js';

class InvalidDAVEDisplayableCodeDimensionsError extends Error {
	constructor() {
		super('DAVE displayable-code dimensions are invalid');
		this.name = 'InvalidDAVEDisplayableCodeDimensionsError';
	}
}

const FINGERPRINT_FORMAT_VERSION = 1;
const FINGERPRINT_VERSION_BYTES = 2;
const FINGERPRINT_USER_ID_BYTES = 8;
const PAIRWISE_FINGERPRINT_BYTES = 64;
const PAIRWISE_SCRYPT_SALT = Uint8Array.of(
	0x24,
	0xca,
	0xb1,
	0x7a,
	0x7a,
	0xf8,
	0xec,
	0x2b,
	0x82,
	0xb4,
	0x12,
	0xb9,
	0x2d,
	0xab,
	0x19,
	0x2e,
);
const DISPLAY_CODE_GROUP_DIGITS = 5;
const GROUP_SAFETY_CODE_DIGITS = 30;
const PAIRWISE_VERIFICATION_CODE_DIGITS = 45;
const UINT64_LIMIT = 1n << 64n;

export interface GeneratePairwiseFingerprintRequest {
	readonly localPublicKey: Uint8Array;
	readonly localUserId: string;
	readonly remotePublicKey: Uint8Array;
	readonly remoteUserId: string;
}

interface DisplayableCodeFormat {
	readonly data: Uint8Array;
	readonly totalDigits: number;
	readonly groupDigits: number;
}

function compareBytes(left: Uint8Array, right: Uint8Array): number {
	const commonLength = Math.min(left.byteLength, right.byteLength);
	for (let index = 0; index < commonLength; index += 1) {
		if (left[index] !== right[index]) {
			return left[index] - right[index];
		}
	}
	return left.byteLength - right.byteLength;
}

function requireUint64Identity(userId: string): bigint {
	if (!/^(0|[1-9][0-9]*)$/.test(userId)) {
		throw new Error('DAVE fingerprint user identity must be an unsigned decimal integer');
	}
	const value = BigInt(userId);
	if (value >= UINT64_LIMIT) {
		throw new Error('DAVE fingerprint user identity exceeds uint64');
	}
	return value;
}

function generateKeyFingerprint(publicKey: Uint8Array, userId: string): Uint8Array {
	if (publicKey.byteLength === 0) {
		throw new Error('DAVE fingerprint public key is empty');
	}
	const fingerprint = new Uint8Array(FINGERPRINT_VERSION_BYTES + publicKey.byteLength + FINGERPRINT_USER_ID_BYTES);
	const view = new DataView(fingerprint.buffer);
	view.setUint16(0, FINGERPRINT_FORMAT_VERSION);
	fingerprint.set(publicKey, FINGERPRINT_VERSION_BYTES);
	view.setBigUint64(FINGERPRINT_VERSION_BYTES + publicKey.byteLength, requireUint64Identity(userId));
	return fingerprint;
}

export async function generatePairwiseFingerprint({
	localPublicKey,
	localUserId,
	remotePublicKey,
	remoteUserId,
}: GeneratePairwiseFingerprintRequest): Promise<Uint8Array> {
	const fingerprints = [
		generateKeyFingerprint(localPublicKey, localUserId),
		generateKeyFingerprint(remotePublicKey, remoteUserId),
	].sort(compareBytes);
	const input = new Uint8Array(fingerprints[0].byteLength + fingerprints[1].byteLength);
	input.set(fingerprints[0]);
	input.set(fingerprints[1], fingerprints[0].byteLength);
	const fingerprint = await scryptAsync(input, PAIRWISE_SCRYPT_SALT, {
		N: 16_384,
		r: 8,
		p: 2,
		dkLen: PAIRWISE_FINGERPRINT_BYTES,
	});
	return new Uint8Array(fingerprint);
}

function formatDisplayableCode({data, totalDigits, groupDigits}: DisplayableCodeFormat): string {
	if (data.byteLength < totalDigits) {
		throw new Error('DAVE displayable-code input is too short');
	}
	if (totalDigits <= 0) {
		throw new InvalidDAVEDisplayableCodeDimensionsError();
	}
	if (totalDigits % groupDigits !== 0) {
		throw new InvalidDAVEDisplayableCodeDimensionsError();
	}
	if (groupDigits <= 0) {
		throw new InvalidDAVEDisplayableCodeDimensionsError();
	}
	if (groupDigits >= 8) {
		throw new InvalidDAVEDisplayableCodeDimensionsError();
	}
	const modulus = 10n ** BigInt(groupDigits);
	const groups: Array<string> = [];
	for (let offset = 0; offset < totalDigits; offset += groupDigits) {
		let value = 0n;
		for (let index = 0; index < groupDigits; index += 1) {
			value = (value << 8n) | BigInt(data[offset + index]);
		}
		groups.push((value % modulus).toString().padStart(groupDigits, '0'));
	}
	return groups.join(' ');
}

export function formatGroupSafetyCode(epochAuthenticator: Uint8Array): string {
	return formatDisplayableCode({
		data: epochAuthenticator,
		totalDigits: GROUP_SAFETY_CODE_DIGITS,
		groupDigits: DISPLAY_CODE_GROUP_DIGITS,
	});
}

export function formatPairwiseVerificationCode(fingerprint: Uint8Array): string {
	return formatDisplayableCode({
		data: fingerprint,
		totalDigits: PAIRWISE_VERIFICATION_CODE_DIGITS,
		groupDigits: DISPLAY_CODE_GROUP_DIGITS,
	});
}
