// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {RefreshSubscription, RefreshSubscriptionUnavailableError} from '@app/api/utils/RefreshSubscription';
import {parseVoiceQosRefreshMessage} from '@app/api/voice/qos/VoiceQosEpoch';
import {countVoiceQosRulesLoadError} from '@app/api/voice/qos/VoiceQosMetrics';
import type {VoiceQosStoredRule} from '@app/api/voice/qos/VoiceQosRuleModel';
import type {VoiceQosRuleSource} from '@app/api/voice/qos/VoiceQosRuleRepository';
import {VOICE_QOS_REFRESH_CHANNEL, VOICE_QOS_RULE_BUCKETS} from '@fluxer/constants/src/VoiceQosConstants';
import {type VoiceQosSessionContext, voiceQosRuleActiveAt, voiceQosRuleMatches} from '@fluxer/limits/src/VoiceQos';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const DEFAULT_PERIODIC_RELOAD_MS = 5 * 60 * 1000;
const CASSANDRA_INVALID_REQUEST = 0x2200;

interface VoiceQosEpochSource {
	current(): Promise<number>;
}

interface VoiceQosPolicyInputs {
	reload(): Promise<void>;
}

export interface VoiceQosRuleIndexOptions {
	source: VoiceQosRuleSource;
	epochs: VoiceQosEpochSource;
	inputs?: VoiceQosPolicyInputs;
	kv: IKVProvider | null;
	periodicReloadMs?: number;
}

export function isMissingVoiceQosRulesTable(error: unknown): boolean {
	if (!(error instanceof Error)) return false;
	const code = (error as Error & {code?: unknown}).code;
	return code === CASSANDRA_INVALID_REQUEST && /unconfigured table/i.test(error.message);
}

function subjectKey(rule: VoiceQosStoredRule): string {
	if (rule.subject.kind === 'everyone') return `everyone:${rule.scope.kind}:${rule.scope.id ?? ''}`;
	return `${rule.subject.kind}:${rule.subject.id ?? ''}`;
}

function sessionKeys(session: VoiceQosSessionContext): Array<string> {
	const keys = [
		`user:${session.user_id}`,
		`channel:${session.channel_id}`,
		'everyone:global:',
		`everyone:channel:${session.channel_id}`,
	];
	if (session.guild_id !== null) keys.push(`guild:${session.guild_id}`, `everyone:guild:${session.guild_id}`);
	return keys;
}

export class VoiceQosRuleIndex {
	private bySubject = new Map<string, Array<VoiceQosStoredRule>>();
	private byId = new Map<string, VoiceQosStoredRule>();
	private loadedEpoch = 0;
	private loadedOnce = false;
	private missingTableLogged = false;
	private runningLoad: Promise<boolean> | null = null;
	private queuedLoad: Promise<boolean> | null = null;
	private readonly refreshSubscription: RefreshSubscription;

	constructor(private readonly options: VoiceQosRuleIndexOptions) {
		this.refreshSubscription = new RefreshSubscription({
			name: 'VoiceQosRuleIndex',
			channels: [VOICE_QOS_REFRESH_CHANNEL],
			refresh: async () => {
				await this.reload();
			},
			shouldRefresh: (_channel, message) => {
				const parsed = parseVoiceQosRefreshMessage(message);
				return parsed === null || parsed.epoch > this.loadedEpoch;
			},
			periodicIntervalMs: () => this.options.periodicReloadMs ?? DEFAULT_PERIODIC_RELOAD_MS,
		});
	}

	get epoch(): number {
		return this.loadedEpoch;
	}

	get isLoaded(): boolean {
		return this.loadedOnce;
	}

	async initialize(): Promise<void> {
		try {
			await this.refreshSubscription.start(this.options.kv);
		} catch (error) {
			if (!(error instanceof RefreshSubscriptionUnavailableError)) throw error;
			Logger.error({error}, 'Voice quality rule subscription unavailable, reloading the rules on a timer only');
			await this.refreshSubscription.start(null);
		}
	}

	async shutdown(): Promise<void> {
		await this.refreshSubscription.stop();
	}

	reload(): Promise<boolean> {
		if (this.queuedLoad) return this.queuedLoad;
		const running = this.runningLoad;
		if (running === null) return this.startLoad();
		const next = () => {
			this.queuedLoad = null;
			return this.startLoad();
		};
		const queued = running.then(next, next);
		this.queuedLoad = queued;
		return queued;
	}

	async awaitEpoch(target: number): Promise<boolean> {
		if (this.loadedEpoch >= target) return true;
		await this.reload();
		return this.loadedEpoch >= target;
	}

	rulesFor(session: VoiceQosSessionContext, now: number): Array<VoiceQosStoredRule> {
		const matched: Array<VoiceQosStoredRule> = [];
		const seen = new Set<string>();
		for (const key of sessionKeys(session)) {
			for (const rule of this.bySubject.get(key) ?? []) {
				if (seen.has(rule.rule_id)) continue;
				seen.add(rule.rule_id);
				if (voiceQosRuleActiveAt(rule, now) && voiceQosRuleMatches(rule, session)) matched.push(rule);
			}
		}
		return matched;
	}

	get(ruleId: string, now: number): VoiceQosStoredRule | null {
		const rule = this.byId.get(ruleId);
		return rule !== undefined && voiceQosRuleActiveAt(rule, now) ? rule : null;
	}

	activeRules(now: number): Array<VoiceQosStoredRule> {
		return [...this.byId.values()].filter((rule) => voiceQosRuleActiveAt(rule, now));
	}

	private startLoad(): Promise<boolean> {
		const task = this.load().finally(() => {
			if (this.runningLoad === task) this.runningLoad = null;
		});
		this.runningLoad = task;
		return task;
	}

	private async load(): Promise<boolean> {
		let epoch: number;
		try {
			epoch = await this.options.epochs.current();
		} catch (error) {
			return this.keepLastIndex(error);
		}
		const [rules, inputs] = await Promise.allSettled([this.readRules(), this.options.inputs?.reload()]);
		if (inputs.status === 'rejected') return this.keepLastIndex(inputs.reason);
		if (rules.status === 'rejected') return this.keepLastIndex(rules.reason);
		this.replace(rules.value, epoch);
		return true;
	}

	private async readRules(): Promise<Array<VoiceQosStoredRule>> {
		try {
			const buckets = await Promise.all(
				Array.from({length: VOICE_QOS_RULE_BUCKETS}, (_unused, bucket) => this.options.source.listBucket(bucket)),
			);
			return buckets.flat();
		} catch (error) {
			if (!isMissingVoiceQosRulesTable(error)) throw error;
			if (!this.missingTableLogged) {
				this.missingTableLogged = true;
				Logger.warn({}, 'The voice quality rules table does not exist yet, so no voice quality rules apply');
			}
			return [];
		}
	}

	private keepLastIndex(error: unknown): boolean {
		countVoiceQosRulesLoadError();
		Logger.error({error}, 'Failed to load voice quality rules or policy inputs, keeping the last loaded epoch');
		return false;
	}

	private replace(rules: ReadonlyArray<VoiceQosStoredRule>, epoch: number): void {
		const bySubject = new Map<string, Array<VoiceQosStoredRule>>();
		const byId = new Map<string, VoiceQosStoredRule>();
		for (const rule of rules) {
			byId.set(rule.rule_id, rule);
			const key = subjectKey(rule);
			const list = bySubject.get(key);
			if (list) list.push(rule);
			else bySubject.set(key, [rule]);
		}
		this.bySubject = bySubject;
		this.byId = byId;
		this.loadedEpoch = Math.max(this.loadedEpoch, epoch);
		this.loadedOnce = true;
	}
}
