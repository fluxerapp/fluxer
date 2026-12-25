// SPDX-License-Identifier: AGPL-3.0-or-later

export const DAVE_SIGNING_PRIVATE_KEY_BYTES = 83;
export const DAVE_MLDSA_SEED_BYTES = 32;
export const DAVE_P256_SCALAR_BYTES = 32;
export const DAVE_EC_PRIVATE_KEY_PREFIX = Uint8Array.of(0x30, 0x31, 0x02, 0x01, 0x01, 0x04, 0x20);
export const DAVE_EC_PRIVATE_KEY_SUFFIX = Uint8Array.of(
	0xa0,
	0x0a,
	0x06,
	0x08,
	0x2a,
	0x86,
	0x48,
	0xce,
	0x3d,
	0x03,
	0x01,
	0x07,
);
const DAVE_P256_SCALAR_OFFSET = DAVE_MLDSA_SEED_BYTES + DAVE_EC_PRIVATE_KEY_PREFIX.byteLength;
const DAVE_EC_PRIVATE_KEY_SUFFIX_OFFSET = DAVE_P256_SCALAR_OFFSET + DAVE_P256_SCALAR_BYTES;

export type DAVEDeviceSigningKeySource = (staticClientSessionId: string) => Promise<Uint8Array>;

export type DAVERandomFill = (bytes: Uint8Array<ArrayBuffer>) => void;

function base64UrlBytes(value: string): Uint8Array {
	const standard = value.replaceAll('-', '+').replaceAll('_', '/');
	const binary = atob(standard.padEnd(Math.ceil(standard.length / 4) * 4, '='));
	const bytes = new Uint8Array(binary.length);
	for (let index = 0; index < binary.length; index += 1) {
		bytes[index] = binary.charCodeAt(index);
	}
	return bytes;
}

function bytesEqualAt(bytes: Uint8Array, offset: number, expected: Uint8Array): boolean {
	for (let index = 0; index < expected.byteLength; index += 1) {
		if (bytes[offset + index] !== expected[index]) {
			return false;
		}
	}
	return true;
}

export function isDAVESigningPrivateKey(privateKey: Uint8Array): boolean {
	if (privateKey.byteLength !== DAVE_SIGNING_PRIVATE_KEY_BYTES) {
		return false;
	}
	if (!bytesEqualAt(privateKey, DAVE_MLDSA_SEED_BYTES, DAVE_EC_PRIVATE_KEY_PREFIX)) {
		return false;
	}
	return bytesEqualAt(privateKey, DAVE_EC_PRIVATE_KEY_SUFFIX_OFFSET, DAVE_EC_PRIVATE_KEY_SUFFIX);
}

async function generateP256Scalar(subtle: SubtleCrypto): Promise<Uint8Array> {
	const pair = await subtle.generateKey({name: 'ECDSA', namedCurve: 'P-256'}, true, ['sign', 'verify']);
	const jwk = await subtle.exportKey('jwk', pair.privateKey);
	if (typeof jwk.d !== 'string') {
		throw new Error('The generated DAVE signing key has no private scalar');
	}
	const scalar = base64UrlBytes(jwk.d);
	if (scalar.byteLength !== DAVE_P256_SCALAR_BYTES) {
		scalar.fill(0);
		throw new Error('The generated DAVE signing key has the wrong length');
	}
	return scalar;
}

export async function generateDAVESigningPrivateKey(
	subtle: SubtleCrypto = crypto.subtle,
	fillRandom: DAVERandomFill = (bytes) => crypto.getRandomValues(bytes),
): Promise<Uint8Array> {
	const scalar = await generateP256Scalar(subtle);
	const privateKey = new Uint8Array(DAVE_SIGNING_PRIVATE_KEY_BYTES);
	try {
		fillRandom(privateKey.subarray(0, DAVE_MLDSA_SEED_BYTES));
		privateKey.set(DAVE_EC_PRIVATE_KEY_PREFIX, DAVE_MLDSA_SEED_BYTES);
		privateKey.set(scalar, DAVE_P256_SCALAR_OFFSET);
		privateKey.set(DAVE_EC_PRIVATE_KEY_SUFFIX, DAVE_EC_PRIVATE_KEY_SUFFIX_OFFSET);
	} finally {
		scalar.fill(0);
	}
	return privateKey;
}
