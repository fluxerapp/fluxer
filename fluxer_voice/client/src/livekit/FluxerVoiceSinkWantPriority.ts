// SPDX-License-Identifier: AGPL-3.0-or-later

import {VOICE_SINK_WANTS_MAX_FPS_MAX} from '../protocol/VoiceOpcode.generated';
import type {VoiceMediaSinkWantLayer} from '../signalling/VoiceGatewaySocketContracts';

export const SINK_WANT_QUALITY_FULL = 100;
export const SINK_WANT_REFERENCE_CAMERA_PIXELS = 1280 * 720;
export const SINK_WANT_GALLERY_MAX_FPS = 30;

export const SinkWantTier = Object.freeze({
	FOCUSED: 0,
	WATCHED: 1,
	CAMERA: 2,
} as const);

export type SinkWantTier = (typeof SinkWantTier)[keyof typeof SinkWantTier];

export interface SinkWantCandidate {
	readonly tier: SinkWantTier;
	readonly pixelCount: number | null;
	readonly order: number;
	readonly layers: ReadonlyArray<VoiceMediaSinkWantLayer>;
}

export interface EarlyCameraCandidate {
	readonly id: string;
	readonly focused: boolean;
	readonly spokeAt: number | null;
	readonly onScreen: boolean;
	readonly order: number;
}

function compareSinkWantCandidates(left: SinkWantCandidate, right: SinkWantCandidate): number {
	return left.tier - right.tier || (right.pixelCount ?? 0) - (left.pixelCount ?? 0) || left.order - right.order;
}

export function orderSinkWants(candidates: ReadonlyArray<SinkWantCandidate>): Array<VoiceMediaSinkWantLayer> {
	return [...candidates].sort(compareSinkWantCandidates).flatMap((candidate) => candidate.layers);
}

function earlyRank(candidate: EarlyCameraCandidate): number {
	if (candidate.focused) {
		return 0;
	}
	if (candidate.spokeAt != null) {
		return 1;
	}
	return candidate.onScreen ? 2 : 3;
}

export function selectEarlyCameras(candidates: ReadonlyArray<EarlyCameraCandidate>, limit: number): Set<string> {
	const ranked = [...candidates].sort(
		(left, right) =>
			earlyRank(left) - earlyRank(right) || (right.spokeAt ?? 0) - (left.spokeAt ?? 0) || left.order - right.order,
	);
	return new Set(ranked.slice(0, Math.max(0, limit)).map((candidate) => candidate.id));
}

export function cameraQualityForPixels(rungs: ReadonlyArray<number>, pixelCount: number): number {
	for (const rung of rungs) {
		const scale = rung / SINK_WANT_QUALITY_FULL;
		if (SINK_WANT_REFERENCE_CAMERA_PIXELS * scale * scale >= pixelCount) {
			return Math.min(rung, SINK_WANT_QUALITY_FULL);
		}
	}
	return SINK_WANT_QUALITY_FULL;
}

export function sinkWantMaxFps(focused: boolean, displayFps: number): number {
	if (focused) {
		return Math.min(VOICE_SINK_WANTS_MAX_FPS_MAX, Math.max(1, Math.round(displayFps)));
	}
	return SINK_WANT_GALLERY_MAX_FPS;
}
