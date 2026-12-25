// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type CodecBackendCapability,
	HardwareConfidence,
	type MediaEngineHardwareEncoderCapabilities,
	type MediaEngineVideoCodecSelection,
} from './MediaBridgeProtocolTypes';

function capabilityRows(
	capabilities: MediaEngineHardwareEncoderCapabilities | null,
): ReadonlyArray<CodecBackendCapability> {
	if (capabilities == null) {
		return [];
	}
	if (capabilities.rows == null) {
		return [];
	}
	return capabilities.rows;
}

function isCapabilityAvailable(capabilities: MediaEngineHardwareEncoderCapabilities | null): boolean {
	if (capabilities == null) {
		return false;
	}
	return capabilities.available;
}

export function findConfirmedCodecBackendRow(
	capabilities: MediaEngineHardwareEncoderCapabilities | null,
	codec: MediaEngineVideoCodecSelection,
): CodecBackendCapability | null {
	if (!isCapabilityAvailable(capabilities)) {
		return null;
	}
	for (const row of capabilityRows(capabilities)) {
		if (row.codec !== codec) {
			continue;
		}
		if (row.hardware === HardwareConfidence.CONFIRMED) {
			return row;
		}
	}
	return null;
}
