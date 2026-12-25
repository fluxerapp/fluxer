// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceAffinityTarget} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {compareText} from '@app/api/utils/StringComparison';
import type {VoiceRoomTopologyStore} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import {STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import {z} from 'zod';

const STAGE_TREE_PREFIX = 'voice:fv:stage_tree';
const STAGE_TREE_ROOMS_KEY = 'voice:fv:stage_tree_rooms';
const STAGE_TREE_LOAD_PREFIX = 'voice:fv:stage_tree_load';
const VOICE_STAGE_TREE_TTL_SECONDS = 24 * 60 * 60;

const VOICE_STAGE_TREE_NODE_STATES = ['attaching', 'active', 'draining'] as const;
export const VOICE_STAGE_ARRIVALS_MAX = 32;
export const VOICE_STAGE_RATE_SAMPLES_MAX = 32;

const VOICE_STAGE_DRAIN_STEPS = [
	'attaching_root',
	'rerooting',
	'speakers',
	'reparenting',
	'listeners',
	'detaching',
	'releasing',
] as const;
export type VoiceStageDrainStep = (typeof VOICE_STAGE_DRAIN_STEPS)[number];

const ServerIdSchema = z.string().min(1).max(128);
const CountSchema = z.number().int().min(0);
const EpochSchema = z.number().int().min(1);

const VoiceStageArrivalSchema = z.object({at: CountSchema, count: CountSchema});
export type VoiceStageArrival = z.infer<typeof VoiceStageArrivalSchema>;

const VoiceStageTreeNodeSchema = z.object({
	parent: ServerIdSchema.nullable(),
	region: z.string().min(1).max(128),
	depth: CountSchema,
	listeners: CountSchema,
	local_speakers: CountSchema.default(0),
	pending: CountSchema,
	pending_at: CountSchema,
	arrivals: z.array(VoiceStageArrivalSchema).max(VOICE_STAGE_ARRIVALS_MAX).default([]),
	linked_at: CountSchema.default(0),
	budget: z.object({sessions: CountSchema, egress_bps: CountSchema}),
	state: z.enum(VOICE_STAGE_TREE_NODE_STATES),
	idle_since: CountSchema.nullable(),
	since: CountSchema,
});
export type VoiceStageTreeNode = z.infer<typeof VoiceStageTreeNodeSchema>;

const VoiceStageReparentSchema = z.object({
	child: ServerIdSchema,
	parent: ServerIdSchema,
	tree_epoch: EpochSchema,
	since: CountSchema,
});
export type VoiceStageReparent = z.infer<typeof VoiceStageReparentSchema>;

const VoiceStageDrainSchema = z.object({
	kind: z.enum(['node', 'root']),
	step: z.enum(VOICE_STAGE_DRAIN_STEPS),
	since: CountSchema,
	touched_at: CountSchema,
	new_root: ServerIdSchema.nullable(),
	new_root_at: CountSchema.nullable(),
	reparents: z.array(VoiceStageReparentSchema),
	prior_state: z.enum(['attaching', 'active']).optional(),
});
export type VoiceStageDrain = z.infer<typeof VoiceStageDrainSchema>;

const VoiceStageListenerRateSchema = z.object({bps: CountSchema, prior_bps: CountSchema, since: CountSchema});
export type VoiceStageListenerRate = z.infer<typeof VoiceStageListenerRateSchema>;

const VoiceStageRateSampleSchema = z.object({at: CountSchema, bps: CountSchema});
export type VoiceStageRateSample = z.infer<typeof VoiceStageRateSampleSchema>;

const VoiceStageLoadSchema = z.object({
	audio_bps: CountSchema,
	speakers: CountSchema,
	samples: z.array(VoiceStageRateSampleSchema).max(VOICE_STAGE_RATE_SAMPLES_MAX),
});
export type VoiceStageLoad = z.infer<typeof VoiceStageLoadSchema>;

const VOICE_STAGE_LOAD_UNKNOWN: VoiceStageLoad = {
	audio_bps: STAGE_LIMITS.DEFAULT_BITRATE,
	speakers: 0,
	samples: [],
};

const VoiceStageTreeSchema = z.object({
	root: ServerIdSchema,
	root_epoch: EpochSchema,
	tree_epoch: EpochSchema,
	stream_bps: CountSchema,
	measured_bps: CountSchema.default(0),
	listener_rate: VoiceStageListenerRateSchema.default({bps: 0, prior_bps: 0, since: 0}),
	nodes: z.record(ServerIdSchema, VoiceStageTreeNodeSchema),
	drains: z.record(ServerIdSchema, VoiceStageDrainSchema),
	repairs: z.array(VoiceStageReparentSchema),
});
export type VoiceStageTree = z.infer<typeof VoiceStageTreeSchema> & {load: VoiceStageLoad};

export interface StoredVoiceStageTree {
	record: VoiceStageTree;
	raw: string;
}

export class VoiceStageTreeConflict extends Error {
	constructor(room: string) {
		super(`stage tree of ${room} changed underneath`);
		this.name = 'VoiceStageTreeConflict';
	}
}

function voiceStageTreeKey(room: string): string {
	return `${STAGE_TREE_PREFIX}:${room}`;
}

function voiceStageLoadKey(room: string): string {
	return `${STAGE_TREE_LOAD_PREFIX}:${room}`;
}

function serializeVoiceStageLoad(load: VoiceStageLoad): string {
	return JSON.stringify({
		audio_bps: load.audio_bps,
		speakers: load.speakers,
		samples: load.samples.map((sample) => ({at: sample.at, bps: sample.bps})),
	});
}

function parseVoiceStageLoad(raw: string | null): VoiceStageLoad {
	if (raw === null) return VOICE_STAGE_LOAD_UNKNOWN;
	const record = parseJsonRecord(raw);
	if (record === null) return VOICE_STAGE_LOAD_UNKNOWN;
	const parsed = VoiceStageLoadSchema.safeParse(record);
	return parsed.success ? parsed.data : VOICE_STAGE_LOAD_UNKNOWN;
}

function serializeReparent(entry: VoiceStageReparent) {
	return {child: entry.child, parent: entry.parent, tree_epoch: entry.tree_epoch, since: entry.since};
}

function sortedEntries<T>(record: Record<string, T>): Array<[string, T]> {
	return Object.keys(record)
		.sort()
		.map((key) => [key, record[key]!]);
}

export function serializeVoiceStageTree(record: VoiceStageTree): string {
	return JSON.stringify({
		root: record.root,
		root_epoch: record.root_epoch,
		tree_epoch: record.tree_epoch,
		stream_bps: record.stream_bps,
		measured_bps: record.measured_bps,
		listener_rate: {
			bps: record.listener_rate.bps,
			prior_bps: record.listener_rate.prior_bps,
			since: record.listener_rate.since,
		},
		nodes: Object.fromEntries(
			sortedEntries(record.nodes).map(([id, node]) => [
				id,
				{
					parent: node.parent,
					region: node.region,
					depth: node.depth,
					listeners: node.listeners,
					local_speakers: node.local_speakers,
					pending: node.pending,
					pending_at: node.pending_at,
					arrivals: node.arrivals.map((arrival) => ({at: arrival.at, count: arrival.count})),
					linked_at: node.linked_at,
					budget: {sessions: node.budget.sessions, egress_bps: node.budget.egress_bps},
					state: node.state,
					idle_since: node.idle_since,
					since: node.since,
				},
			]),
		),
		drains: Object.fromEntries(
			sortedEntries(record.drains).map(([id, drain]) => [
				id,
				{
					kind: drain.kind,
					step: drain.step,
					since: drain.since,
					touched_at: drain.touched_at,
					new_root: drain.new_root,
					new_root_at: drain.new_root_at,
					reparents: drain.reparents.map(serializeReparent),
					prior_state: drain.prior_state,
				},
			]),
		),
		repairs: [...record.repairs].sort((left, right) => compareText(left.child, right.child)).map(serializeReparent),
	});
}

function parseVoiceStageTree(raw: string, load: VoiceStageLoad): VoiceStageTree | null {
	const record = parseJsonRecord(raw);
	if (record === null) return null;
	const parsed = VoiceStageTreeSchema.safeParse(record);
	if (!parsed.success) return null;
	const tree = {...parsed.data, load};
	return voiceStageTreeWellFormed(tree) ? tree : null;
}

function voiceStageTreeWellFormed(record: VoiceStageTree): boolean {
	const root = record.nodes[record.root];
	if (root === undefined || root.parent !== null || root.depth !== 0) return false;
	for (const [id, node] of Object.entries(record.nodes)) {
		if (id === record.root) continue;
		if (node.parent === null || node.parent === id) return false;
		const parent = record.nodes[node.parent];
		if (parent === undefined || node.depth !== parent.depth + 1) return false;
	}
	if (!Object.keys(record.drains).every((id) => record.nodes[id] !== undefined)) return false;
	const repaired = new Set<string>();
	for (const entry of record.repairs) {
		if (repaired.has(entry.child) || record.nodes[entry.child]?.parent !== entry.parent) return false;
		repaired.add(entry.child);
	}
	return true;
}

export function voiceStageTreeChildren(record: VoiceStageTree, serverId: string): Array<string> {
	return Object.keys(record.nodes)
		.filter((id) => record.nodes[id]!.parent === serverId)
		.sort();
}

export function voiceStageTreeSubtree(record: VoiceStageTree, serverId: string): Set<string> {
	const subtree = new Set([serverId]);
	const queue = [serverId];
	while (queue.length > 0) {
		const current = queue.shift()!;
		for (const child of voiceStageTreeChildren(record, current)) {
			if (subtree.has(child)) continue;
			subtree.add(child);
			queue.push(child);
		}
	}
	return subtree;
}

export function withVoiceStageTreeDepths(record: VoiceStageTree): VoiceStageTree {
	const nodes: Record<string, VoiceStageTreeNode> = {};
	const queue: Array<[string, number]> = [[record.root, 0]];
	const seen = new Set<string>();
	while (queue.length > 0) {
		const [id, depth] = queue.shift()!;
		if (seen.has(id)) continue;
		seen.add(id);
		const node = record.nodes[id];
		if (node === undefined) continue;
		nodes[id] = {...node, depth, parent: id === record.root ? null : node.parent};
		for (const child of voiceStageTreeChildren(record, id)) queue.push([child, depth + 1]);
	}
	const drains = Object.fromEntries(Object.entries(record.drains).filter(([id]) => nodes[id] !== undefined));
	const repairs = record.repairs.filter((entry) => nodes[entry.child]?.parent === entry.parent);
	return {...record, nodes, drains, repairs};
}

function validStep(current: VoiceStageTree | null, next: VoiceStageTree): boolean {
	if (!voiceStageTreeWellFormed(next)) return false;
	if (current === null) return next.tree_epoch >= 1 && next.root_epoch >= 1;
	if (next.tree_epoch !== current.tree_epoch + 1) return false;
	return next.root_epoch === current.root_epoch || next.root_epoch === current.root_epoch + 1;
}

export class FluxerVoiceStageTreeStore {
	constructor(
		private readonly kvClient: Pick<
			IKVProvider,
			'get' | 'setnx' | 'setex' | 'del' | 'compareAndSwap' | 'releaseLock' | 'expire' | 'sadd' | 'srem' | 'smembers'
		>,
		private readonly affinity: Pick<VoiceRoomTopologyStore, 'align' | 'affinityServer'>,
	) {}

	async read(room: string): Promise<StoredVoiceStageTree | null> {
		const [raw, load] = await Promise.all([
			this.kvClient.get(voiceStageTreeKey(room)),
			this.kvClient.get(voiceStageLoadKey(room)),
		]);
		if (raw === null) return null;
		const record = parseVoiceStageTree(raw, parseVoiceStageLoad(load));
		return record === null ? null : {record, raw};
	}

	async rooms(): Promise<Array<string>> {
		return this.kvClient.smembers(STAGE_TREE_ROOMS_KEY);
	}

	async forget(room: string): Promise<void> {
		await this.kvClient.srem(STAGE_TREE_ROOMS_KEY, room);
	}

	affinityServer(room: string): Promise<string | null> {
		return this.affinity.affinityServer(room);
	}

	async commit(
		room: string,
		current: StoredVoiceStageTree | null,
		next: VoiceStageTree,
		root: FluxerVoiceAffinityTarget,
	): Promise<StoredVoiceStageTree> {
		if (!validStep(current?.record ?? null, next) || root.serverId !== next.root) {
			throw new Error(`invalid stage tree step for ${room}`);
		}
		const raw = serializeVoiceStageTree(next);
		const key = voiceStageTreeKey(room);
		const written =
			current === null
				? await this.kvClient.setnx(key, raw, VOICE_STAGE_TREE_TTL_SECONDS)
				: await this.kvClient.compareAndSwap(key, current.raw, raw, VOICE_STAGE_TREE_TTL_SECONDS);
		if (!written) throw new VoiceStageTreeConflict(room);
		await this.kvClient.setex(
			voiceStageLoadKey(room),
			VOICE_STAGE_TREE_TTL_SECONDS,
			serializeVoiceStageLoad(next.load),
		);
		await this.kvClient.sadd(STAGE_TREE_ROOMS_KEY, room);
		await this.affinity.align(room, root);
		return {record: next, raw};
	}

	async refresh(room: string, root: FluxerVoiceAffinityTarget, load: VoiceStageLoad): Promise<void> {
		await this.kvClient.expire(voiceStageTreeKey(room), VOICE_STAGE_TREE_TTL_SECONDS);
		await this.kvClient.setex(voiceStageLoadKey(room), VOICE_STAGE_TREE_TTL_SECONDS, serializeVoiceStageLoad(load));
		await this.affinity.align(room, root);
	}

	async remove(room: string, current: StoredVoiceStageTree): Promise<boolean> {
		const removed = await this.kvClient.releaseLock(voiceStageTreeKey(room), current.raw);
		if (removed) {
			await this.kvClient.del(voiceStageLoadKey(room));
			await this.forget(room);
		}
		return removed;
	}
}
