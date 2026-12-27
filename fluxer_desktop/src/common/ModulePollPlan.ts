// SPDX-License-Identifier: AGPL-3.0-or-later

const MODULE_POLL_INTERVAL_MS = 90 * 1000;
const MODULE_POLL_HIDDEN_INTERVAL_MS = 20 * 60 * 1000;
const MODULE_POLL_JITTER_RATIO = 0.15;

export interface ModulePollPlan {
	readonly intervalMs: number;
	readonly hiddenIntervalMs: number;
	readonly jitterRatio: number;
}

export function resolveModulePollPlan(devIntervalMs: number | null): ModulePollPlan {
	if (devIntervalMs != null) {
		return {intervalMs: devIntervalMs, hiddenIntervalMs: devIntervalMs, jitterRatio: 0};
	}
	return {
		intervalMs: MODULE_POLL_INTERVAL_MS,
		hiddenIntervalMs: MODULE_POLL_HIDDEN_INTERVAL_MS,
		jitterRatio: MODULE_POLL_JITTER_RATIO,
	};
}

export function nextModulePollDelay(plan: ModulePollPlan, hidden: boolean): number {
	const intervalMs = hidden ? plan.hiddenIntervalMs : plan.intervalMs;
	if (plan.jitterRatio <= 0) {
		return intervalMs;
	}
	const spread = intervalMs * plan.jitterRatio;
	return Math.max(1, Math.round(intervalMs - spread + Math.random() * spread * 2));
}
