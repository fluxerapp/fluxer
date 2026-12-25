// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceOpsBreakerReason} from '@fluxer/constants/src/VoiceOpsConstants';

const VOICE_OPS_BREAKER_WINDOW = 20;
const VOICE_OPS_BREAKER_FELL_BACK_PERCENT = 5;
const VOICE_OPS_BREAKER_TARGET_FAILURE_PERCENT = 10;

export interface VoiceOpsRoomStepResult {
	room: string;
	target: string;
	seamless: number;
	fellBack: number;
	freshGroup: boolean;
	targetFailed: boolean;
}

export interface VoiceOpsBreakerTrip {
	reason: VoiceOpsBreakerReason;
	percent: number;
	target?: string;
}

export function voiceOpsBreakerVerdict(window: ReadonlyArray<VoiceOpsRoomStepResult>): VoiceOpsBreakerTrip | null {
	const recent = window.slice(-VOICE_OPS_BREAKER_WINDOW);
	if (recent.some((result) => result.freshGroup)) return {reason: 'fresh_group', percent: 100};
	const seamless = recent.reduce((sum, result) => sum + result.seamless, 0);
	const fellBack = recent.reduce((sum, result) => sum + result.fellBack, 0);
	const attempted = seamless + fellBack;
	if (attempted > 0 && fellBack * 100 > attempted * VOICE_OPS_BREAKER_FELL_BACK_PERCENT) {
		return {reason: 'fell_back', percent: Math.round((fellBack * 100) / attempted)};
	}
	const perTarget = new Map<string, {attempts: number; failures: number}>();
	for (const result of recent) {
		const entry = perTarget.get(result.target) ?? {attempts: 0, failures: 0};
		entry.attempts += 1;
		if (result.targetFailed) entry.failures += 1;
		perTarget.set(result.target, entry);
	}
	for (const [target, {attempts, failures}] of [...perTarget].sort(([left], [right]) => (left < right ? -1 : 1))) {
		if (failures * 100 > attempts * VOICE_OPS_BREAKER_TARGET_FAILURE_PERCENT) {
			return {reason: 'target_failures', percent: Math.round((failures * 100) / attempts), target};
		}
	}
	return null;
}

const LOAD_LADDER_LEVELS = ['pace', 'shed', 'thin'] as const;

export function voiceOpsNodeBusyPermille(summary: {
	sessions_by_tier: Record<string, number>;
	sources_by_level: Record<string, number>;
}): number {
	const sessions = Object.values(summary.sessions_by_tier).reduce((sum, count) => sum + count, 0);
	if (sessions === 0) return 0;
	const busy = LOAD_LADDER_LEVELS.reduce((sum, level) => sum + (summary.sources_by_level[level] ?? 0), 0);
	return Math.ceil((busy * 1000) / sessions);
}
