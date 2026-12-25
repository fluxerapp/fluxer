// SPDX-License-Identifier: AGPL-3.0-or-later

import {VOICE_OPS_JOB_LEASE_TTL_SECONDS, type VoiceOpsJob} from '@app/api/voice/ops/VoiceOpsJobModel';
import type {VoiceOpsPinTarget} from '@app/api/voice/ops/VoiceOpsScoring';
import type {VoiceOpsSelector} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const FOLLOW_PREFIX = 'voice:ops:follow';
const VOICE_OPS_FOLLOW_TTL_SECONDS = 3 * VOICE_OPS_JOB_LEASE_TTL_SECONDS;

type VoiceOpsFollowKind = 'guild' | 'channel' | 'dm_call' | 'user' | 'room';

export interface VoiceOpsFollowSubject {
	kind: VoiceOpsFollowKind;
	id: string;
}

export interface VoiceOpsFollowSet {
	avoid: Array<string>;
	targets: Array<VoiceOpsPinTarget>;
}

interface FollowEntry {
	avoid: Array<string>;
	targets: Array<VoiceOpsPinTarget>;
	dm: boolean;
	until: number;
}

interface FollowedRoom {
	source: string;
	targets: ReadonlyArray<{serverId: string}>;
}

const SELECTOR_KINDS: ReadonlyArray<[keyof VoiceOpsSelector, VoiceOpsFollowKind]> = [
	['guilds', 'guild'],
	['channels', 'channel'],
	['dm_calls', 'dm_call'],
	['users', 'user'],
	['rooms', 'room'],
];

export const VOICE_OPS_NO_FOLLOW: VoiceOpsFollowSet = {avoid: [], targets: []};

function voiceOpsFollowKey(subject: VoiceOpsFollowSubject): string {
	return `${FOLLOW_PREFIX}:${subject.kind}:${subject.id}`;
}

function voiceOpsFollowSubjects(selector: VoiceOpsSelector | null): Array<VoiceOpsFollowSubject> {
	if (selector === null) return [];
	const subjects: Array<VoiceOpsFollowSubject> = [];
	for (const [field, kind] of SELECTOR_KINDS) {
		const ids = selector[field];
		if (!Array.isArray(ids)) continue;
		for (const id of new Set(ids as ReadonlyArray<string>)) subjects.push({kind, id});
	}
	return subjects;
}

export function voiceOpsCallFollowSubjects(call: {
	room: string;
	guildId: string | null;
	channelId: string | null;
	userId: string | null;
}): Array<VoiceOpsFollowSubject> {
	const subjects: Array<VoiceOpsFollowSubject> = [{kind: 'room', id: call.room}];
	if (call.guildId !== null) subjects.push({kind: 'guild', id: call.guildId});
	if (call.channelId !== null) subjects.push({kind: call.guildId === null ? 'dm_call' : 'channel', id: call.channelId});
	if (call.userId !== null) subjects.push({kind: 'user', id: call.userId});
	return subjects;
}

function jobTargets(job: VoiceOpsJob, planned: ReadonlySet<string>): Array<VoiceOpsPinTarget> {
	const target = job.spec.target;
	if (target !== null && 'nodes' in target) return [{nodes: [...target.nodes]}];
	if (target !== null && 'pool' in target) return [{pool: target.pool}];
	if (target !== null && 'region' in target) return [{region: target.region}];
	return planned.size === 0 ? [] : [{nodes: [...planned].sort()}];
}

function followEntry(job: VoiceOpsJob, rooms: Iterable<FollowedRoom>, until: number): FollowEntry {
	const sources = new Set<string>(job.spec.selector?.nodes ?? []);
	const planned = new Set<string>();
	for (const room of rooms) {
		sources.add(room.source);
		for (const target of room.targets) planned.add(target.serverId);
	}
	const targets = jobTargets(job, planned);
	const named = new Set([...planned, ...targets.flatMap((target) => target.nodes ?? [])]);
	return {
		avoid: [...sources].filter((serverId) => !named.has(serverId)).sort(),
		targets,
		dm: job.spec.options.includeDm,
		until,
	};
}

function parseEntry(raw: string): FollowEntry | null {
	try {
		const parsed = JSON.parse(raw) as Partial<FollowEntry>;
		if (!Array.isArray(parsed.avoid) || !Array.isArray(parsed.targets)) return null;
		if (typeof parsed.until !== 'number' || typeof parsed.dm !== 'boolean') return null;
		return {
			avoid: parsed.avoid.filter((serverId): serverId is string => typeof serverId === 'string'),
			targets: parsed.targets.filter(
				(target): target is VoiceOpsPinTarget => typeof target === 'object' && target !== null,
			),
			dm: parsed.dm,
			until: parsed.until,
		};
	} catch {
		return null;
	}
}

export class VoiceOpsFollow {
	constructor(
		private readonly kv: Pick<IKVProvider, 'hset' | 'hgetall' | 'hdel' | 'hdelIfEquals' | 'expire'>,
		private readonly now: () => number = Date.now,
	) {}

	async start(job: VoiceOpsJob, rooms: Iterable<FollowedRoom>): Promise<void> {
		if (!job.spec.options.follow) return;
		const subjects = voiceOpsFollowSubjects(job.spec.selector);
		if (subjects.length === 0) return;
		const entry = JSON.stringify(followEntry(job, rooms, this.now() + VOICE_OPS_FOLLOW_TTL_SECONDS * 1000));
		for (const subject of subjects) {
			const key = voiceOpsFollowKey(subject);
			await this.kv.hset(key, job.jobId, entry);
			await this.kv.expire(key, VOICE_OPS_FOLLOW_TTL_SECONDS);
		}
	}

	async clear(job: VoiceOpsJob): Promise<void> {
		if (!job.spec.options.follow) return;
		for (const subject of voiceOpsFollowSubjects(job.spec.selector)) {
			await this.kv.hdel(voiceOpsFollowKey(subject), job.jobId);
		}
	}

	async read(subjects: ReadonlyArray<VoiceOpsFollowSubject>, dmCall: boolean): Promise<VoiceOpsFollowSet> {
		const nowMs = this.now();
		const avoid = new Set<string>();
		const targets: Array<VoiceOpsPinTarget> = [];
		const read = await Promise.all(
			subjects.map(async (subject) => {
				const key = voiceOpsFollowKey(subject);
				return {subject, key, fields: await this.kv.hgetall(key)};
			}),
		);
		const lapsed: Array<Promise<boolean>> = [];
		for (const {subject, key, fields} of read) {
			for (const [jobId, raw] of Object.entries(fields)) {
				const entry = parseEntry(raw);
				if (entry === null || entry.until <= nowMs) {
					lapsed.push(this.kv.hdelIfEquals(key, jobId, raw));
					continue;
				}
				if (dmCall && subject.kind === 'user' && !entry.dm) continue;
				for (const serverId of entry.avoid) avoid.add(serverId);
				targets.push(...entry.targets);
			}
		}
		await Promise.all(lapsed);
		return {avoid: [...avoid].sort(), targets};
	}
}
