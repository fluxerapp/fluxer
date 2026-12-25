// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {VOICE_QOS_DIGEST_BYTES, VOICE_QOS_DIGEST_DOMAIN} from '@fluxer/constants/src/VoiceQosConstants';
import {
	canonicalVoiceQosJson,
	projectVoiceQosClaim,
	type VoiceQosBoundedField,
	type VoiceQosClaim,
	type VoiceQosClaimContent,
	type VoiceQosClaimVideo,
	type VoiceQosExplain,
	type VoiceQosResolution,
	type VoiceQosRoomSeedInput,
} from '@fluxer/limits/src/VoiceQos';

export interface VoiceQosCapBounds {
	s: VoiceQosClaimVideo;
	k: VoiceQosClaimVideo;
}

const CAP_BOUND_FIELDS: ReadonlyArray<[keyof VoiceQosClaimVideo, string]> = [
	['b', 'max_bitrate_bps'],
	['f', 'max_framerate'],
	['p', 'max_pixels'],
	['e', 'max_long_edge'],
	['l', 'max_layers'],
];

function capBound(explain: Pick<VoiceQosExplain, 'fields'>, source: 'screen' | 'camera'): VoiceQosClaimVideo {
	const bound: VoiceQosClaimVideo = {};
	for (const [code, suffix] of CAP_BOUND_FIELDS) {
		const caps = explain.fields[`${source}_${suffix}` as VoiceQosBoundedField].caps.filter(
			(cap) => cap.mode === 'enforce' && cap.exempted !== true,
		);
		if (caps.length > 0) bound[code] = Math.min(...caps.map((cap) => cap.value));
	}
	return bound;
}

export function voiceQosCapBounds(explain: Pick<VoiceQosExplain, 'fields'>): VoiceQosCapBounds {
	return {s: capBound(explain, 'screen'), k: capBound(explain, 'camera')};
}

function voiceQosClaimDigest(content: VoiceQosClaimContent): string {
	return createHash('sha256')
		.update(VOICE_QOS_DIGEST_DOMAIN, 'latin1')
		.update(canonicalVoiceQosJson(content), 'latin1')
		.digest()
		.subarray(0, VOICE_QOS_DIGEST_BYTES)
		.toString('base64url');
}

export function buildVoiceQosClaim(
	resolution: VoiceQosResolution,
	ver: [number, number],
	roomSeed?: VoiceQosRoomSeedInput,
): VoiceQosClaim {
	return projectVoiceQosClaim(resolution, ver, voiceQosClaimDigest, roomSeed);
}
