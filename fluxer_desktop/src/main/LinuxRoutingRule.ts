// SPDX-License-Identifier: AGPL-3.0-or-later

import type {NativeAudioSinkKind, VirtmicLinkOptions, VirtmicNode} from '@electron/common/Types';
import {capLinuxAudioRuleExcludes, capLinuxAudioRulePatterns} from '@fluxer/desktop_ipc/src/LinuxAudioRulePatternCap';

export interface LinuxRoutingRule extends VirtmicLinkOptions {
	include?: Array<VirtmicNode>;
	exclude?: Array<VirtmicNode>;
	onlySpeakers?: boolean;
	onlyDefaultSpeakers?: boolean;
}

function appendUniquePattern(out: Array<VirtmicNode>, pattern: VirtmicNode): void {
	if (Object.keys(pattern).length === 0) return;
	const key = JSON.stringify(pattern);
	if (!out.some((existing) => JSON.stringify(existing) === key)) {
		out.push(pattern);
	}
}

function normalizeRendererLinuxRoutingRule(
	rule: LinuxRoutingRule,
	fluxerExcludes: ReadonlyArray<VirtmicNode>,
): LinuxRoutingRule {
	const include = rule.include?.map((pattern) => ({...pattern})) ?? [];
	if (include.length === 0 && rule.onlySpeakers === false) {
		appendUniquePattern(include, {'media.class': 'Stream/Output/Audio'});
	}
	const exclude: Array<VirtmicNode> = [];
	for (const pattern of rule.exclude ?? []) {
		appendUniquePattern(exclude, {...pattern});
	}
	for (const pattern of fluxerExcludes) {
		appendUniquePattern(exclude, pattern);
	}
	if (rule.ignoreInputMedia ?? true) {
		appendUniquePattern(exclude, {'media.class': 'Stream/Input/Audio'});
	}
	if (rule.ignoreVirtual) {
		appendUniquePattern(exclude, {'node.virtual': 'true'});
	}
	return {
		...rule,
		include,
		exclude,
	};
}

export function normalizeLinuxRoutingRule(
	rule: LinuxRoutingRule,
	fluxerExcludes: ReadonlyArray<VirtmicNode>,
	sink: NativeAudioSinkKind,
): LinuxRoutingRule {
	if (sink === 'renderer') return normalizeRendererLinuxRoutingRule(rule, fluxerExcludes);
	const include = capLinuxAudioRulePatterns(rule.include ?? []);
	if (include.length === 0 && rule.onlySpeakers === false) {
		include.push({'media.class': 'Stream/Output/Audio'});
	}
	const ownExcludes: Array<VirtmicNode> = [];
	if (rule.ignoreInputMedia ?? true) ownExcludes.push({'media.class': 'Stream/Input/Audio'});
	if (rule.ignoreVirtual) ownExcludes.push({'node.virtual': 'true'});
	ownExcludes.push(...fluxerExcludes);
	return {
		...rule,
		include,
		exclude: capLinuxAudioRuleExcludes(rule.exclude ?? [], ownExcludes),
	};
}
