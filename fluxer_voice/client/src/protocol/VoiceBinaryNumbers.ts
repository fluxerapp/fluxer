// SPDX-License-Identifier: AGPL-3.0-or-later

export function readUint16Be(bytes: Uint8Array, offset: number): number {
	return ((bytes[offset] << 8) | bytes[offset + 1]) & 0xffff;
}
