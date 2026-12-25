// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VideoTrack} from '../media/core/ClientCoreBinding';
import type {VoiceMoveFailure, VoiceMoveReason} from '../protocol/VoiceMigrate';

export const FLUXER_VOICE_MOVE_RECORDS_MAX = 16;

export const FluxerVoiceMoveKind = Object.freeze({
	MOVE: 'move',
	RESCUE: 'rescue',
	REDIRECT: 'redirect',
} as const);

export type FluxerVoiceMoveKind = (typeof FluxerVoiceMoveKind)[keyof typeof FluxerVoiceMoveKind];

export const FluxerVoiceMoveOutcome = Object.freeze({
	CUT: 'cut',
	FAILED: 'failed',
	RESCUED: 'rescued',
	REDIRECTED: 'redirected',
} as const);

export type FluxerVoiceMoveOutcome = (typeof FluxerVoiceMoveOutcome)[keyof typeof FluxerVoiceMoveOutcome];

export interface FluxerVoiceOwner {
	readonly endpoint: string;
	readonly serverId: string | null;
	readonly regionId: string | null;
}

export interface FluxerVoiceMoveTrackEvent {
	readonly ssrc: number;
	readonly atMs: number;
}

export interface FluxerVoiceMoveUplinkEvent {
	readonly track: VideoTrack;
	readonly atMs: number;
}

export interface FluxerVoiceMoveRecord {
	readonly moveId: string;
	readonly kind: FluxerVoiceMoveKind;
	readonly reason: VoiceMoveReason | null;
	readonly fromServerId: string | null;
	readonly toServerId: string;
	readonly fromRegionId: string | null;
	readonly toRegionId: string;
	readonly startedAt: number;
	readonly durationMs: number;
	readonly outcome: FluxerVoiceMoveOutcome;
	readonly failure: VoiceMoveFailure | null;
	readonly gapAudioMs: number | null;
	readonly gapVideoMs: number | null;
	readonly overlapMs: number | null;
	readonly rttMs: number | null;
	readonly payloadMismatches: number;
	readonly keyframeTracks: number;
	readonly tracksAsked: ReadonlyArray<number>;
	readonly tracksSwitched: ReadonlyArray<FluxerVoiceMoveTrackEvent>;
	readonly tracksDelivered: ReadonlyArray<FluxerVoiceMoveTrackEvent>;
	readonly uplinkSwitched: ReadonlyArray<FluxerVoiceMoveUplinkEvent>;
}
