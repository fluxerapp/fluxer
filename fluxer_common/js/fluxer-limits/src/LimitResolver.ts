// SPDX-License-Identifier: AGPL-3.0-or-later

import {LIMIT_KEYS, type LimitKey} from '@fluxer/constants/src/LimitConfigMetadata';
import {DEFAULT_RESTRICTED_LIMITS} from '@fluxer/limits/src/LimitDefaults';
import {applyRuleToResolvedLimits, ruleMatches, sortRulesBySpecificity} from '@fluxer/limits/src/LimitRuleRuntime';
import type {
	LimitConfigSnapshot,
	LimitEvaluationOptions,
	LimitEvaluationResult,
	LimitKeyTrace,
	LimitMatchContext,
	LimitRule,
	LimitRuleMatchKind,
	LimitTracedEvaluationResult,
} from '@fluxer/limits/src/LimitTypes';

export function resolveLimits(
	snapshot: LimitConfigSnapshot,
	ctx: LimitMatchContext,
	options?: LimitEvaluationOptions,
): LimitEvaluationResult {
	const evaluationContext = options?.evaluationContext ?? 'user';
	const resolvedLimits = {...(options?.baseLimits ?? DEFAULT_RESTRICTED_LIMITS)};
	for (const rule of sortRulesBySpecificity(snapshot.rules)) {
		if (ruleMatches(rule.filters, ctx)) {
			applyRuleToResolvedLimits(resolvedLimits, rule, evaluationContext);
		}
	}
	return {limits: resolvedLimits};
}

export function resolveLimit(
	snapshot: LimitConfigSnapshot,
	ctx: LimitMatchContext,
	key: LimitKey,
	options?: LimitEvaluationOptions,
): number {
	return resolveLimits(snapshot, ctx, options).limits[key];
}

function matchKindOf(rule: LimitRule): LimitRuleMatchKind {
	const hasTraits = (rule.filters?.traits?.length ?? 0) > 0;
	const hasGuildFeatures = (rule.filters?.guildFeatures?.length ?? 0) > 0;
	if (hasTraits && hasGuildFeatures) return 'trait_and_guild_feature';
	if (hasTraits) return 'trait';
	if (hasGuildFeatures) return 'guild_feature';
	return 'unfiltered';
}

export function resolveLimitsTraced(
	snapshot: LimitConfigSnapshot,
	ctx: LimitMatchContext,
	options?: LimitEvaluationOptions,
): LimitTracedEvaluationResult {
	const evaluationContext = options?.evaluationContext ?? 'user';
	const base = options?.baseLimits ?? DEFAULT_RESTRICTED_LIMITS;
	const resolvedLimits = {...base};
	const trace = {} as Record<LimitKey, LimitKeyTrace>;
	for (const key of LIMIT_KEYS) {
		trace[key] = {
			value: base[key],
			baseline: base[key],
			ruleId: null,
			matchedOn: 'default',
			traits: [],
			guildFeatures: [],
		};
	}
	for (const rule of sortRulesBySpecificity(snapshot.rules)) {
		if (!ruleMatches(rule.filters, ctx)) continue;
		const matchedOn = matchKindOf(rule);
		applyRuleToResolvedLimits(resolvedLimits, rule, evaluationContext, (key, previous, next) => {
			const entry = trace[key];
			entry.value = next;
			if (matchedOn === 'unfiltered') entry.baseline = next;
			if (matchedOn !== 'unfiltered' && next <= previous) return;
			entry.ruleId = rule.id;
			entry.matchedOn = matchedOn;
			entry.traits = [...(rule.filters?.traits ?? [])];
			entry.guildFeatures = [...(rule.filters?.guildFeatures ?? [])];
		});
	}
	return {limits: resolvedLimits, trace};
}
