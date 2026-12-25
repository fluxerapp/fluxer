// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import type {VoiceQosNodePolicy, VoiceQosNodeRef, VoiceQosVersion} from '@app/api/voice/qos/VoiceQosControlClient';
import type {VoiceQosDirection} from '@app/api/voice/qos/VoiceQosHooks';
import {canonicalVoiceQosJson} from '@fluxer/limits/src/VoiceQos';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const KEY_PREFIX = 'fluxer_voice_qos_node_policy';
const MODE_RANK: Record<string, number> = {off: 0, observe: 1, hint: 2, enforce: 3};

export type VoiceQosNodePolicyPatch = {
	[K in Exclude<keyof VoiceQosNodePolicy, 'nv'>]?: VoiceQosNodePolicy[K] | null;
};

export function voiceQosNodePolicyKey(serverId: string): string {
	return `${KEY_PREFIX}:${serverId}`;
}

export function voiceQosPolicyDigest(domain: string, policy: Record<string, unknown>): string {
	return createHash('sha256')
		.update(domain, 'latin1')
		.update(canonicalVoiceQosJson(policy), 'latin1')
		.digest()
		.subarray(0, 16)
		.toString('base64url');
}

function isVersion(value: unknown): value is VoiceQosVersion {
	return (
		Array.isArray(value) &&
		value.length === 2 &&
		value.every((part) => typeof part === 'number' && Number.isSafeInteger(part) && part >= 0)
	);
}

const VOICE_NODE_OPERATOR_FIELDS = [
	'admin_state',
	'admin_state_reason',
	'admin_state_by',
	'admin_state_at',
	'admin_nv',
	'migrate_mode',
	'labels',
] as const;

const OPERATOR_FIELD_SET: ReadonlySet<string> = new Set(VOICE_NODE_OPERATOR_FIELDS);

function parseRecord(raw: string | null): Record<string, unknown> | null {
	if (raw === null) return null;
	return parseJsonRecord(raw);
}

function qosPart(record: Record<string, unknown> | null): VoiceQosNodePolicy | null {
	if (record === null || !isVersion(record.nv)) return null;
	return Object.fromEntries(
		Object.entries(record).filter(([field]) => !OPERATOR_FIELD_SET.has(field)),
	) as unknown as VoiceQosNodePolicy;
}

export function voiceNodeOperatorPart(raw: string | null): Record<string, unknown> {
	const record = parseRecord(raw);
	if (record === null) return {};
	return Object.fromEntries(Object.entries(record).filter(([field]) => OPERATOR_FIELD_SET.has(field)));
}

function modeRank(mode: string | undefined): number {
	return mode === undefined ? MODE_RANK.enforce! : (MODE_RANK[mode] ?? MODE_RANK.enforce!);
}

export function voiceQosNodePolicyDirection(
	before: VoiceQosNodePolicy | null,
	after: VoiceQosNodePolicy,
): VoiceQosDirection {
	const frozeNow = after.freeze === true && before?.freeze !== true;
	const thawed = after.freeze !== true && before?.freeze === true;
	const rankBefore = modeRank(before?.mode);
	const rankAfter = modeRank(after.mode);
	const lowers = frozeNow || rankAfter < rankBefore;
	const raises = thawed || rankAfter > rankBefore;
	if (lowers && !raises) return 'lower';
	if (raises && !lowers) return 'raise';
	return 'unknown';
}

export class VoiceQosNodePolicyStore {
	constructor(private readonly kvClient: IKVProvider) {}

	async get(node: VoiceQosNodeRef): Promise<VoiceQosNodePolicy | null> {
		return qosPart(parseRecord(await this.kvClient.get(voiceQosNodePolicyKey(node.serverId))));
	}

	async patch(
		node: VoiceQosNodeRef,
		patch: VoiceQosNodePolicyPatch,
		nv: VoiceQosVersion,
	): Promise<{before: VoiceQosNodePolicy | null; after: VoiceQosNodePolicy}> {
		const key = voiceQosNodePolicyKey(node.serverId);
		for (;;) {
			const raw = await this.kvClient.get(key);
			const record = parseRecord(raw);
			const before = qosPart(record);
			const merged: Record<string, unknown> = {...(before ?? {})};
			for (const [field, value] of Object.entries(patch)) {
				if (OPERATOR_FIELD_SET.has(field)) continue;
				if (value === null) delete merged[field];
				else if (value !== undefined) merged[field] = value;
			}
			const after = {...merged, nv} as VoiceQosNodePolicy;
			const stored = JSON.stringify({...after, ...voiceNodeOperatorPart(raw)});
			if (await this.write(key, raw, stored)) return {before, after};
		}
	}

	async readRaw(node: VoiceQosNodeRef): Promise<string | null> {
		return this.kvClient.get(voiceQosNodePolicyKey(node.serverId));
	}

	async patchOperator(
		node: VoiceQosNodeRef,
		update: (current: Record<string, unknown>) => Record<string, unknown> | null,
	): Promise<{before: Record<string, unknown>; after: Record<string, unknown>} | null> {
		const key = voiceQosNodePolicyKey(node.serverId);
		for (;;) {
			const raw = await this.kvClient.get(key);
			const before = voiceNodeOperatorPart(raw);
			const next = update(before);
			if (next === null) return null;
			const operator = Object.fromEntries(
				Object.entries(next).filter(([field, value]) => OPERATOR_FIELD_SET.has(field) && value !== undefined),
			);
			const record = parseRecord(raw) ?? {};
			const qos = Object.fromEntries(Object.entries(record).filter(([field]) => !OPERATOR_FIELD_SET.has(field)));
			if (await this.write(key, raw, JSON.stringify({...qos, ...operator}))) return {before, after: operator};
		}
	}

	private async write(key: string, raw: string | null, value: string): Promise<boolean> {
		if (raw === null) return this.kvClient.setnx(key, value);
		return this.kvClient.compareAndSwap(key, raw, value, NODE_POLICY_TTL_SECONDS);
	}
}

const NODE_POLICY_TTL_SECONDS = 10 * 365 * 24 * 60 * 60;
