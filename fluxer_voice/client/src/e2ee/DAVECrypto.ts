// SPDX-License-Identifier: AGPL-3.0-or-later

export const DAVE_MLDSA65_PUBLIC_KEY_BYTES = 1_952;
export const DAVE_PUBLIC_KEY_BYTES = DAVE_MLDSA65_PUBLIC_KEY_BYTES + 65;

export function isDAVECompositePublicKey(publicKey: Uint8Array): boolean {
	return publicKey.byteLength === DAVE_PUBLIC_KEY_BYTES && publicKey[DAVE_MLDSA65_PUBLIC_KEY_BYTES] === 0x04;
}

function byteAt(bytes: Uint8Array, index: number): number {
	const value = bytes[index];
	if (value == null) {
		return 0;
	}
	return value;
}

export function constantTimeBytesEqual(left: Uint8Array, right: Uint8Array): boolean {
	let difference = 1;
	if (left.byteLength === right.byteLength) {
		difference = 0;
	}
	const length = Math.max(left.byteLength, right.byteLength);
	for (let index = 0; index < length; index += 1) {
		const leftByte = byteAt(left, index);
		const rightByte = byteAt(right, index);
		difference |= leftByte ^ rightByte;
	}
	return difference === 0;
}
