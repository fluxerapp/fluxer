// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import {voiceVideoCodecId} from '../protocol/VoiceCodecConfig';
import {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import type {VideoRtpCodec} from './core/ClientCoreBinding';
import type {MediaPumpWarningOperation} from './MediaPumpProtocol';

export const VIDEO_CODEC_QUEUE_MAX = 3;
export const VIDEO_RTP_TICKS_PER_MS = 90;

export interface ClosableMediaResource {
	readonly state: CodecState;
	close(): void;
}

export type MediaPumpWarn = (operation: MediaPumpWarningOperation, error: unknown) => void;

export function closeMediaResource(
	resource: ClosableMediaResource,
	operation: MediaPumpWarningOperation,
	warn: MediaPumpWarn,
): void {
	if (resource.state === 'closed') {
		return;
	}
	try {
		resource.close();
	} catch (error) {
		warn(operation, error);
	}
}

export function videoRtpCodec(codec: VoiceVideoCodecInternalName): VideoRtpCodec {
	return voiceVideoCodecId(codec) as VideoRtpCodec;
}

export function videoCodecForRtpCodec(codec: number): VoiceVideoCodecInternalName | null {
	for (const name of Object.values(VoiceVideoCodecInternalName)) {
		if (videoRtpCodec(name) === codec) {
			return name;
		}
	}
	return null;
}

export function chunkBytes(chunk: EncodedAudioChunk | EncodedVideoChunk): Uint8Array<ArrayBuffer> {
	const bytes = new Uint8Array(chunk.byteLength);
	chunk.copyTo(bytes);
	return bytes;
}

export function participantKeyId(key: ParticipantKey): string {
	return `${key.userId}:${key.sessionId}`;
}

export function requirePublicationGeneration(generation: number): void {
	if (!Number.isSafeInteger(generation) || generation <= 0) {
		throw new RangeError('Media publication generation must be a positive safe integer');
	}
}
