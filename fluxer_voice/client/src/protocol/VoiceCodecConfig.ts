// SPDX-License-Identifier: AGPL-3.0-or-later

import {VoiceMediaKind} from '../internal/MediaBridgeProtocolTypes';
import {
	VOICE_CODEC_ADVERTISEMENT_MAX,
	type VOICE_OPUS_CODEC_PARAMETERS,
	VOICE_VIDEO_CODEC_ORDER,
	VOICE_VIDEO_CODEC_PROTOCOL_TABLE,
	type VoiceVideoCodecInternalName,
	type VoiceVideoCodecProtocolName,
} from './VoiceCodecContract.generated';

interface CodecParametersBase {
	readonly name: string;
	readonly priority: number;
	readonly payload_type: number;
	readonly encode: boolean;
	readonly decode: boolean;
}

export interface AudioCodecParameters extends CodecParametersBase {
	readonly name: typeof VOICE_OPUS_CODEC_PARAMETERS.name;
	readonly type: typeof VoiceMediaKind.AUDIO;
}

export interface VideoCodecParameters extends CodecParametersBase {
	readonly name: VoiceVideoCodecProtocolName;
	readonly type: typeof VoiceMediaKind.VIDEO;
	readonly rtx_payload_type: number;
}

export type CodecParameters = AudioCodecParameters | VideoCodecParameters;

export interface BuildVoiceVideoCodecParametersRequest {
	readonly codec: VoiceVideoCodecInternalName;
	readonly encode: boolean;
	readonly decode: boolean;
}

class InvalidRustValidatedVoiceCodecAdvertisementCountError extends Error {
	constructor() {
		super('Rust-validated voice codec advertisement count is invalid');
		this.name = 'InvalidRustValidatedVoiceCodecAdvertisementCountError';
	}
}

class MutableRustValidatedVoiceCodecAdvertisementsError extends Error {
	constructor() {
		super('Rust-validated voice codec advertisements must be frozen');
		this.name = 'MutableRustValidatedVoiceCodecAdvertisementsError';
	}
}

class MutableRustValidatedVoiceCodecAdvertisementEntryError extends Error {
	constructor() {
		super('Rust-validated voice codec advertisement entries must be frozen');
		this.name = 'MutableRustValidatedVoiceCodecAdvertisementEntryError';
	}
}

class UnvalidatedRustVoiceCodecAdvertisementsError extends Error {
	constructor() {
		super('Voice codec advertisements must pass Rust validation before signalling');
		this.name = 'UnvalidatedRustVoiceCodecAdvertisementsError';
	}
}

class VoiceCodecAdvertisementValidationOwner {
	readonly #rustValidated = new WeakSet<object>();

	public markRustValidated(codecs: ReadonlyArray<CodecParameters>): void {
		if (codecs.length === 0) {
			throw new InvalidRustValidatedVoiceCodecAdvertisementCountError();
		}
		if (codecs.length > VOICE_CODEC_ADVERTISEMENT_MAX) {
			throw new InvalidRustValidatedVoiceCodecAdvertisementCountError();
		}
		if (!Object.isFrozen(codecs)) {
			throw new MutableRustValidatedVoiceCodecAdvertisementsError();
		}
		for (const codec of codecs) {
			if (!Object.isFrozen(codec)) {
				throw new MutableRustValidatedVoiceCodecAdvertisementEntryError();
			}
		}
		this.#rustValidated.add(codecs);
	}

	public assertRustValidated(codecs: ReadonlyArray<CodecParameters>): void {
		if (!this.#rustValidated.has(codecs)) {
			throw new UnvalidatedRustVoiceCodecAdvertisementsError();
		}
	}
}

export const VoiceCodecAdvertisementValidation = Object.freeze(new VoiceCodecAdvertisementValidationOwner());

export function voiceVideoCodecFromName(name: string): VoiceVideoCodecInternalName | null {
	for (const codec of VOICE_VIDEO_CODEC_ORDER) {
		if (VOICE_VIDEO_CODEC_PROTOCOL_TABLE[codec].protocolName === name) return codec;
	}
	return null;
}

export function voiceVideoCodecFromInternalName(name: string): VoiceVideoCodecInternalName | null {
	for (const codec of VOICE_VIDEO_CODEC_ORDER) {
		if (codec === name) return codec;
	}
	return null;
}

export function voiceVideoCodecId(codec: VoiceVideoCodecInternalName): number {
	return VOICE_VIDEO_CODEC_PROTOCOL_TABLE[codec].codecId;
}

export function buildVoiceVideoCodecParameters({
	codec,
	encode,
	decode,
}: BuildVoiceVideoCodecParametersRequest): VideoCodecParameters {
	const parameters = VOICE_VIDEO_CODEC_PROTOCOL_TABLE[codec];
	return {
		name: parameters.protocolName,
		type: VoiceMediaKind.VIDEO,
		priority: parameters.priority,
		payload_type: parameters.payloadType,
		rtx_payload_type: parameters.rtxPayloadType,
		encode,
		decode,
	};
}
