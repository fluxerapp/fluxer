// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import type {FluxerVoiceBootView, FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import type {VoiceOpsNodeClient} from '@app/api/voice/ops/VoiceOpsNodeClient';
import type {VoiceQosNodeRef} from '@app/api/voice/qos/VoiceQosControlClient';
import {
	type VoiceQosNodePolicyStore,
	voiceNodeOperatorPart,
	voiceQosNodePolicyKey,
} from '@app/api/voice/qos/VoiceQosNodePolicyStore';
import {
	VOICE_MIGRATE_CAPABILITY,
	VOICE_OPS_ADMIN_STATE_DEFAULT,
	VOICE_OPS_ADMIN_STATES,
	VOICE_OPS_MIGRATE_MODE_DEFAULT,
	VOICE_OPS_MIGRATE_MODES,
	type VoiceOpsAdminState,
	type VoiceOpsMigrateMode,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const BOOT_PREFIX = 'voice:ops:node_boot';
const SEEN_BOOT_PREFIX = 'voice:ops:node_boot_seen';
const RESTART_PREFIX = 'voice:ops:node_restart';
const BOOT_TTL_SECONDS = 7 * 24 * 60 * 60;

export interface VoiceOpsNodeRestart {
	after: number;
	at: number;
}

interface NodeRestart extends VoiceOpsNodeRestart {
	bootId: string;
	previous: string;
}

function parseRestart(raw: string | null): NodeRestart | null {
	const record = raw === null ? null : parseJsonRecord(raw);
	if (record === null) return null;
	const {boot_id: bootId, previous, after, at} = record;
	if (typeof bootId !== 'string' || typeof previous !== 'string' || typeof at !== 'number') return null;
	return {bootId, previous, after: typeof after === 'number' ? after : at, at};
}

function observedRestart(
	known: NodeRestart | null,
	view: FluxerVoiceBootView,
	seen: string | null,
): NodeRestart | null {
	const after = view.previousSentAtMs ?? 0;
	if (known === null) {
		if (seen === null || seen === view.bootId) return null;
		return {bootId: view.bootId, previous: seen, after, at: view.firstReceivedAtMs};
	}
	if (known.bootId === view.bootId) {
		return {...known, after: Math.max(known.after, after), at: Math.min(known.at, view.firstReceivedAtMs)};
	}
	if (view.bootId === known.previous || view.lastSentAtMs < known.at) return known;
	return {
		bootId: view.bootId,
		previous: known.bootId,
		after: Math.max(known.after, after),
		at: view.firstReceivedAtMs,
	};
}

function sameRestart(left: NodeRestart | null, right: NodeRestart | null): boolean {
	return (
		left?.bootId === right?.bootId &&
		left?.previous === right?.previous &&
		left?.after === right?.after &&
		left?.at === right?.at
	);
}

export interface VoiceOpsOperatorState {
	adminState: VoiceOpsAdminState;
	reason: string | null;
	by: string | null;
	at: number | null;
	nv: number;
	migrateMode: VoiceOpsMigrateMode;
	labels: Array<string>;
}

function voiceOpsOperatorStateOf(fields: Record<string, unknown>): VoiceOpsOperatorState {
	const adminState = (VOICE_OPS_ADMIN_STATES as ReadonlyArray<unknown>).includes(fields.admin_state)
		? (fields.admin_state as VoiceOpsAdminState)
		: VOICE_OPS_ADMIN_STATE_DEFAULT;
	const migrateMode = (VOICE_OPS_MIGRATE_MODES as ReadonlyArray<unknown>).includes(fields.migrate_mode)
		? (fields.migrate_mode as VoiceOpsMigrateMode)
		: VOICE_OPS_MIGRATE_MODE_DEFAULT;
	return {
		adminState,
		reason: typeof fields.admin_state_reason === 'string' ? fields.admin_state_reason : null,
		by: typeof fields.admin_state_by === 'string' ? fields.admin_state_by : null,
		at: typeof fields.admin_state_at === 'number' ? fields.admin_state_at : null,
		nv: typeof fields.admin_nv === 'number' && Number.isSafeInteger(fields.admin_nv) ? fields.admin_nv : 0,
		migrateMode,
		labels: Array.isArray(fields.labels)
			? fields.labels.filter((label): label is string => typeof label === 'string')
			: [],
	};
}

const ALLOWED_TRANSITIONS: Record<VoiceOpsAdminState, ReadonlyArray<VoiceOpsAdminState>> = {
	active: ['cordoned', 'draining'],
	cordoned: ['active', 'draining'],
	draining: ['drained', 'active', 'cordoned'],
	drained: ['maintenance', 'active', 'cordoned', 'draining'],
	maintenance: ['active', 'cordoned'],
};

export function voiceOpsStateTransitionAllowed(from: VoiceOpsAdminState, to: VoiceOpsAdminState): boolean {
	return from === to || ALLOWED_TRANSITIONS[from].includes(to);
}

export class VoiceOpsStateTransitionError extends Error {
	constructor(
		readonly from: VoiceOpsAdminState,
		readonly to: VoiceOpsAdminState,
	) {
		super(`A voice server cannot go from ${from} to ${to}`);
		this.name = 'VoiceOpsStateTransitionError';
	}
}

export interface VoiceOpsOperatorChange {
	adminState?: VoiceOpsAdminState;
	migrateMode?: VoiceOpsMigrateMode;
	labels?: Array<string>;
	reason: string | null;
	by: string;
}

export class VoiceOpsNodeStates {
	private cache = new Map<string, VoiceOpsOperatorState>();

	constructor(
		private readonly store: Pick<VoiceQosNodePolicyStore, 'readRaw' | 'patchOperator'>,
		private readonly kvClient: Pick<IKVProvider, 'mget' | 'get' | 'setex' | 'setnx' | 'compareAndSwap'>,
		private readonly nodes: Pick<VoiceOpsNodeClient, 'nodeState'>,
		private readonly nodeLoad: Pick<FluxerVoiceNodeLoad, 'migrate' | 'boot' | 'capability'>,
		private readonly now: () => number = Date.now,
	) {}

	cached(serverId: string): VoiceOpsOperatorState {
		return this.cache.get(serverId) ?? voiceOpsOperatorStateOf({});
	}

	async read(node: VoiceQosNodeRef): Promise<VoiceOpsOperatorState> {
		const state = voiceOpsOperatorStateOf(voiceNodeOperatorPart(await this.store.readRaw(node)));
		this.cache.set(node.serverId, state);
		return state;
	}

	async refresh(nodes: ReadonlyArray<VoiceQosNodeRef>): Promise<void> {
		if (nodes.length === 0) {
			this.cache = new Map();
			return;
		}
		const raws = await this.kvClient.mget(...nodes.map((node) => voiceQosNodePolicyKey(node.serverId)));
		const next = new Map<string, VoiceOpsOperatorState>();
		nodes.forEach((node, index) => {
			next.set(node.serverId, voiceOpsOperatorStateOf(voiceNodeOperatorPart(raws[index] ?? null)));
		});
		this.cache = next;
	}

	async refreshUnknown(nodes: ReadonlyArray<VoiceQosNodeRef>): Promise<void> {
		if (nodes.every((node) => this.cache.has(node.serverId))) return;
		await this.refresh(nodes);
	}

	async change(
		node: VoiceQosNodeRef,
		change: VoiceOpsOperatorChange,
	): Promise<{before: VoiceOpsOperatorState; after: VoiceOpsOperatorState}> {
		let before = voiceOpsOperatorStateOf({});
		const written = await this.store.patchOperator(node, (fields) => {
			before = voiceOpsOperatorStateOf(fields);
			const target = change.adminState ?? before.adminState;
			if (!voiceOpsStateTransitionAllowed(before.adminState, target)) {
				throw new VoiceOpsStateTransitionError(before.adminState, target);
			}
			const stateChanged = target !== before.adminState;
			return {
				...fields,
				admin_state: target,
				admin_state_reason: stateChanged ? change.reason : (before.reason ?? undefined),
				admin_state_by: stateChanged ? change.by : (before.by ?? undefined),
				admin_state_at: stateChanged ? this.now() : (before.at ?? undefined),
				admin_nv: before.nv + 1,
				migrate_mode: change.migrateMode ?? before.migrateMode,
				labels: change.labels ?? before.labels,
			};
		});
		const after = voiceOpsOperatorStateOf(written?.after ?? {});
		this.cache.set(node.serverId, after);
		await this.push(node, after);
		return {before, after};
	}

	async reconcile(
		nodes: ReadonlyArray<VoiceQosNodeRef>,
		restarted: (node: VoiceQosNodeRef) => Promise<void>,
		booted: (node: VoiceQosNodeRef, bootId: string) => Promise<void>,
	): Promise<number> {
		let pushed = 0;
		for (const node of nodes) {
			const reported = this.nodeLoad.migrate(node);
			if (reported === null) continue;
			await booted(node, reported.boot_id);
			if (this.nodeLoad.capability(node, VOICE_MIGRATE_CAPABILITY) !== 'supported') continue;
			const seenKey = `${SEEN_BOOT_PREFIX}:${node.serverId}`;
			const seenBoot = await this.kvClient.get(seenKey);
			if (seenBoot !== reported.boot_id) {
				if (seenBoot !== null) {
					await this.observe(node, seenBoot);
					await restarted(node);
				}
				await this.kvClient.setex(seenKey, BOOT_TTL_SECONDS, reported.boot_id);
			}
			const state = await this.read(node);
			const bootKey = `${BOOT_PREFIX}:${node.serverId}`;
			const knownBoot = await this.kvClient.get(bootKey);
			const drifted =
				knownBoot !== reported.boot_id ||
				reported.admin_state !== state.adminState ||
				reported.migrate_mode !== state.migrateMode;
			if (!drifted) continue;
			if (await this.push(node, state)) {
				await this.kvClient.setex(bootKey, BOOT_TTL_SECONDS, reported.boot_id);
				pushed += 1;
			}
		}
		return pushed;
	}

	async restart(node: VoiceQosNodeRef): Promise<VoiceOpsNodeRestart | null> {
		return this.observe(node, await this.kvClient.get(`${SEEN_BOOT_PREFIX}:${node.serverId}`));
	}

	private async observe(node: VoiceQosNodeRef, seen: string | null): Promise<VoiceOpsNodeRestart | null> {
		const key = `${RESTART_PREFIX}:${node.serverId}`;
		const raw = await this.kvClient.get(key);
		const known = parseRestart(raw);
		const view = this.nodeLoad.boot(node);
		const next = view === null ? known : observedRestart(known, view, seen);
		if (next === null || sameRestart(known, next)) return next;
		const encoded = JSON.stringify({boot_id: next.bootId, previous: next.previous, after: next.after, at: next.at});
		const written =
			raw === null
				? await this.kvClient.setnx(key, encoded, BOOT_TTL_SECONDS)
				: await this.kvClient.compareAndSwap(key, raw, encoded, BOOT_TTL_SECONDS);
		return written ? next : parseRestart(await this.kvClient.get(key));
	}

	private async push(node: VoiceQosNodeRef, state: VoiceOpsOperatorState): Promise<boolean> {
		const result = await this.nodes.nodeState(node, {
			nv: [state.nv, 0],
			admin_state: state.adminState,
			migrate_mode: state.migrateMode,
		});
		if (result.status === 'ok') return true;
		if (result.status !== 'error' || result.errorCode !== 'unsupported') {
			Logger.warn({serverId: node.serverId, result: result.status}, 'fluxer_voice operator state push failed');
		}
		return false;
	}
}
