// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildID, createUserID, type GuildID} from '@app/api/BrandedTypes';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import {createDefaultLimitConfig} from '@app/api/constants/LimitConfig';
import type {GuildRow} from '@app/api/database/types/GuildTypes';
import {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import {
	endExpiredPlannedJoinWaves,
	GUILD_INVITE_PAUSE_SCHEDULE_KEY,
	GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY,
	type GuildInvitePauseDeps,
	type InvitePauseRequest,
	liftExpiredGuildInvitePauses,
	pauseGuildInvites,
} from '@app/api/guild/services/GuildInvitePauseApplier';
import {Guild} from '@app/api/models/Guild';
import type {GuildSoundboardSound} from '@app/api/models/GuildSoundboardSound';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import type {LimitConfigSnapshot} from '@fluxer/limits/src/LimitTypes';
import {MockKVProvider} from '@pkgs/kv_client/src/testing/MockKVProvider';
import {beforeEach, describe, expect, it} from 'vitest';

const GUILD_ID = '1472623911696138261';
const NOW = 1_760_000_000_000;
const HOUR_MS = 3_600_000;
const BASE_FEATURES = [GuildFeatures.BANNER];

const PAUSED_GUILD_ID = createGuildID(BigInt(GUILD_ID));

function pauseRequest(overrides: Partial<InvitePauseRequest> = {}): InvitePauseRequest {
	return {on: true, until_ms: NOW + 2 * HOUR_MS, ...overrides};
}

function guildRow(
	features: Iterable<string>,
	pausedUntil: Date | null = null,
	wavesUntil: Date | null = null,
): GuildRow {
	return {
		guild_id: createGuildID(BigInt(GUILD_ID)),
		owner_id: createUserID(1472623911696138262n),
		name: 'Paused',
		vanity_url_code: null,
		icon_hash: null,
		banner_hash: null,
		banner_width: null,
		banner_height: null,
		splash_hash: null,
		splash_width: null,
		splash_height: null,
		splash_card_alignment: null,
		embed_splash_hash: null,
		embed_splash_width: null,
		embed_splash_height: null,
		features: new Set(features),
		verification_level: 0,
		mfa_level: 0,
		nsfw_level: 0,
		explicit_content_filter: 0,
		default_message_notifications: 0,
		system_channel_id: null,
		system_channel_flags: 0,
		rules_channel_id: null,
		afk_channel_id: null,
		afk_timeout: 0,
		disabled_operations: 0,
		member_count: 12,
		audit_logs_indexed_at: null,
		members_indexed_at: null,
		message_history_cutoff: null,
		invites_paused_until: pausedUntil,
		planned_join_waves_until: wavesUntil,
		version: 1,
	};
}

class FakeGuilds {
	row: GuildRow | null = null;
	writes = 0;
	sounds: Array<GuildSoundboardSound> = [];

	async listSoundboardSounds(_guildId: GuildID): Promise<Array<GuildSoundboardSound>> {
		return this.sounds;
	}

	current(): Guild {
		return new Guild(this.row!);
	}

	async findUnique(_guildId: GuildID): Promise<Guild | null> {
		return this.row ? new Guild(this.row) : null;
	}

	async upsertPartial(_guildId: GuildID, patch: Partial<GuildRow>): Promise<Guild> {
		this.writes++;
		this.row = {...this.row!, ...patch, version: this.row!.version + 1};
		return new Guild(this.row);
	}
}

interface Harness {
	guilds: FakeGuilds;
	schedule: MockKVProvider;
	dispatched: Array<unknown>;
	audits: Array<{userId: bigint; action: number; changes: unknown}>;
	clock: {now: number};
	limits: LimitConfigSnapshot;
	deps: GuildInvitePauseDeps;
}

function harness(): Harness {
	const guilds = new FakeGuilds();
	const schedule = new MockKVProvider();
	const h: Harness = {
		guilds,
		schedule,
		dispatched: [],
		audits: [],
		clock: {now: NOW},
		limits: createDefaultLimitConfig(),
		deps: null as never,
	};
	const auditService = new GuildAuditLogService(null as never, null as never, null as never, null as never);
	h.deps = {
		guilds,
		limits: {getConfigSnapshot: () => h.limits},
		locks: {acquireLock: async () => 'token', releaseLock: async () => true},
		schedule,
		gateway: {
			dispatchGuild: async (params) => {
				h.dispatched.push(params.data);
			},
		},
		auditLog: {
			computeChanges: (previous, next) => auditService.computeChanges(previous, next),
			record: async (params) => {
				h.audits.push({userId: params.userId, action: params.action, changes: params.changes});
			},
		},
		now: () => h.clock.now,
	};
	return h;
}

async function scheduled(h: Harness): Promise<Array<string>> {
	return h.schedule.zrangebyscore(GUILD_INVITE_PAUSE_SCHEDULE_KEY, '-inf', '+inf');
}

describe('guild invite pause', () => {
	let h: Harness;

	beforeEach(async () => {
		h = harness();
	});

	it('leaves a pause the guild set itself alone and reports it as already paused', async () => {
		h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.INVITES_DISABLED]);
		const outcome = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		expect(outcome).toEqual({status: 'noop', detail: 'already_paused', until_ms: null});
		expect(h.guilds.writes).toBe(0);
		expect(await scheduled(h)).toEqual([]);
		const lifted = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest({on: false}));
		expect(lifted.status).toBe('noop');
		expect(h.guilds.current().features.has(GuildFeatures.INVITES_DISABLED)).toBe(true);
	});

	it('pauses invites, records it as the system user and schedules the lift', async () => {
		h.guilds.row = guildRow(BASE_FEATURES);
		const outcome = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		expect(outcome).toMatchObject({status: 'applied', detail: `until_ms=${NOW + 2 * HOUR_MS}`});
		const guild = h.guilds.current();
		expect([...guild.features].sort()).toEqual(
			[...BASE_FEATURES, GuildFeatures.INVITES_DISABLED, GuildFeatures.RAID_DETECTED].sort(),
		);
		expect(guild.invitesPausedUntil?.getTime()).toBe(NOW + 2 * HOUR_MS);
		expect(h.dispatched).toHaveLength(1);
		expect(h.audits).toEqual([
			{
				userId: SYSTEM_USER_ID,
				action: AuditLogActionType.GUILD_UPDATE,
				changes: [
					{
						key: 'features',
						old_value: [...BASE_FEATURES],
						new_value: [...BASE_FEATURES, GuildFeatures.INVITES_DISABLED, GuildFeatures.RAID_DETECTED].sort(),
					},
				],
			},
		]);
		expect(await scheduled(h)).toEqual([GUILD_ID]);
	});

	it('extends its own pause but never shortens it', async () => {
		h.guilds.row = guildRow(BASE_FEATURES);
		await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		const extended = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest({until_ms: NOW + 3 * HOUR_MS}));
		expect(extended.status).toBe('applied');
		expect(h.guilds.current().invitesPausedUntil?.getTime()).toBe(NOW + 3 * HOUR_MS);
		expect(
			await h.schedule.zrangebyscore(GUILD_INVITE_PAUSE_SCHEDULE_KEY, NOW + 3 * HOUR_MS, NOW + 3 * HOUR_MS),
		).toEqual([GUILD_ID]);
		const shorter = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest({until_ms: NOW + HOUR_MS}));
		expect(shorter).toMatchObject({status: 'noop', detail: `until_ms=${NOW + 3 * HOUR_MS}`});
		expect(h.guilds.current().invitesPausedUntil?.getTime()).toBe(NOW + 3 * HOUR_MS);
	});

	it('lifts only its own pause and removes both features', async () => {
		h.guilds.row = guildRow(BASE_FEATURES);
		await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		const outcome = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest({on: false}));
		expect(outcome).toMatchObject({status: 'applied'});
		const guild = h.guilds.current();
		expect([...guild.features]).toEqual(BASE_FEATURES);
		expect(guild.invitesPausedUntil).toBeNull();
		expect(await scheduled(h)).toEqual([]);
		const again = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest({on: false}));
		expect(again.status).toBe('noop');
	});

	it('ignores a late lift for an earlier window once the pause was extended', async () => {
		h.guilds.row = guildRow(BASE_FEATURES);
		await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest({until_ms: NOW + 3 * HOUR_MS}));
		const late = await pauseGuildInvites(
			h.deps,
			PAUSED_GUILD_ID,
			pauseRequest({on: false, until_ms: NOW + 2 * HOUR_MS}),
		);
		expect(late).toMatchObject({status: 'noop', detail: `until_ms=${NOW + 3 * HOUR_MS}`});
		expect(h.guilds.current().features.has(GuildFeatures.INVITES_DISABLED)).toBe(true);
		expect(h.guilds.current().invitesPausedUntil?.getTime()).toBe(NOW + 3 * HOUR_MS);
		const current = await pauseGuildInvites(
			h.deps,
			PAUSED_GUILD_ID,
			pauseRequest({on: false, until_ms: NOW + 3 * HOUR_MS}),
		);
		expect(current.status).toBe('applied');
		expect(h.guilds.current().invitesPausedUntil).toBeNull();
	});

	it('keeps the lift scheduled when the gateway fails after the write and a redelivery changes nothing', async () => {
		h.guilds.row = guildRow(BASE_FEATURES);
		const dispatch = h.deps.gateway.dispatchGuild;
		let failures = 1;
		h.deps.gateway = {
			dispatchGuild: async (params) => {
				if (failures-- > 0) throw new Error('gateway timeout');
				await dispatch(params);
			},
		};
		const first = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		expect(first).toMatchObject({status: 'applied'});
		expect(h.audits).toHaveLength(1);
		const redelivered = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		expect(redelivered).toMatchObject({status: 'noop', detail: `until_ms=${NOW + 2 * HOUR_MS}`});
		expect(h.guilds.writes).toBe(1);
		expect(await scheduled(h)).toEqual([GUILD_ID]);
		h.clock.now = NOW + 2 * HOUR_MS;
		expect(await liftExpiredGuildInvitePauses(h.deps, 100)).toBe(1);
		expect([...h.guilds.current().features]).toEqual(BASE_FEATURES);
	});

	it('restores a lost schedule entry when the same pause is redelivered', async () => {
		h.guilds.row = guildRow(
			[...BASE_FEATURES, GuildFeatures.INVITES_DISABLED, GuildFeatures.RAID_DETECTED],
			new Date(NOW + 2 * HOUR_MS),
		);
		const outcome = await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		expect(outcome.status).toBe('noop');
		expect(h.guilds.writes).toBe(0);
		expect(await scheduled(h)).toEqual([GUILD_ID]);
	});

	it('writes nothing when scheduling fails so the retry applies the pause', async () => {
		h.guilds.row = guildRow(BASE_FEATURES);
		const zadd = h.schedule.zadd.bind(h.schedule);
		let failures = 1;
		h.deps.schedule = {
			zadd: async (...args: Parameters<typeof zadd>) => {
				if (failures-- > 0) throw new Error('kv unavailable');
				return zadd(...args);
			},
			zrem: h.schedule.zrem.bind(h.schedule),
			zrangebyscore: h.schedule.zrangebyscore.bind(h.schedule),
		};
		await expect(pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest())).rejects.toThrow('kv unavailable');
		expect(h.guilds.writes).toBe(0);
		expect((await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest())).status).toBe('applied');
		expect(await scheduled(h)).toEqual([GUILD_ID]);
	});

	it('removes a notice staff set before the pause when the pause ends', async () => {
		h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.RAID_DETECTED]);
		expect((await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest())).status).toBe('applied');
		h.clock.now = NOW + 2 * HOUR_MS;
		expect(await liftExpiredGuildInvitePauses(h.deps, 100)).toBe(1);
		expect([...h.guilds.current().features]).toEqual(BASE_FEATURES);
	});

	it('reports a missing guild as ineligible', async () => {
		expect((await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest())).status).toBe('ineligible');
	});

	it('never pauses a guild that expects planned join waves', async () => {
		h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.PLANNED_JOIN_WAVES]);
		expect((await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest())).status).toBe('ineligible');
		expect(h.guilds.writes).toBe(0);
		expect(await scheduled(h)).toEqual([]);
	});

	it('lifts an expired pause on the sweep without any action', async () => {
		h.guilds.row = guildRow(BASE_FEATURES);
		await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest());
		expect(await liftExpiredGuildInvitePauses(h.deps, 100)).toBe(0);
		expect(h.guilds.current().features.has(GuildFeatures.INVITES_DISABLED)).toBe(true);
		h.clock.now = NOW + 2 * HOUR_MS;
		expect(await liftExpiredGuildInvitePauses(h.deps, 100)).toBe(1);
		const guild = h.guilds.current();
		expect([...guild.features]).toEqual(BASE_FEATURES);
		expect(guild.invitesPausedUntil).toBeNull();
		expect(await scheduled(h)).toEqual([]);
	});

	it('drops a sweep entry once the pause is no longer ours and reschedules an extended one', async () => {
		h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.INVITES_DISABLED]);
		await h.schedule.zadd(GUILD_INVITE_PAUSE_SCHEDULE_KEY, NOW - 1, GUILD_ID);
		expect(await liftExpiredGuildInvitePauses(h.deps, 100)).toBe(0);
		expect(await scheduled(h)).toEqual([]);
		expect(h.guilds.current().features.has(GuildFeatures.INVITES_DISABLED)).toBe(true);
		h.guilds.row = guildRow(
			[...BASE_FEATURES, GuildFeatures.INVITES_DISABLED, GuildFeatures.RAID_DETECTED],
			new Date(NOW + HOUR_MS),
		);
		await h.schedule.zadd(GUILD_INVITE_PAUSE_SCHEDULE_KEY, NOW - 1, GUILD_ID);
		expect(await liftExpiredGuildInvitePauses(h.deps, 100)).toBe(0);
		expect(await h.schedule.zrangebyscore(GUILD_INVITE_PAUSE_SCHEDULE_KEY, NOW + HOUR_MS, NOW + HOUR_MS)).toEqual([
			GUILD_ID,
		]);
		expect(h.guilds.writes).toBe(0);
	});

	describe('planned join waves end date', () => {
		async function wavesScheduled(): Promise<Array<string>> {
			return h.schedule.zrangebyscore(GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY, '-inf', '+inf');
		}

		it('never ends planned join waves that have no end date', async () => {
			h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.PLANNED_JOIN_WAVES]);
			h.clock.now = NOW + 10_000 * HOUR_MS;
			expect(await endExpiredPlannedJoinWaves(h.deps, 100)).toBe(0);
			expect(h.guilds.current().features.has(GuildFeatures.PLANNED_JOIN_WAVES)).toBe(true);
			expect(h.guilds.writes).toBe(0);
		});

		it('ends planned join waves on the sweep once the end date passes and not before', async () => {
			h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.PLANNED_JOIN_WAVES], null, new Date(NOW + 2 * HOUR_MS));
			await h.schedule.zadd(GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY, NOW + 2 * HOUR_MS, GUILD_ID);
			h.clock.now = NOW + 2 * HOUR_MS - 1;
			expect(await endExpiredPlannedJoinWaves(h.deps, 100)).toBe(0);
			expect(h.guilds.current().features.has(GuildFeatures.PLANNED_JOIN_WAVES)).toBe(true);
			expect(h.guilds.writes).toBe(0);
			h.clock.now = NOW + 2 * HOUR_MS;
			expect(await endExpiredPlannedJoinWaves(h.deps, 100)).toBe(1);
			const guild = h.guilds.current();
			expect([...guild.features]).toEqual(BASE_FEATURES);
			expect(guild.plannedJoinWavesUntil).toBeNull();
			expect(await wavesScheduled()).toEqual([]);
			expect(h.dispatched).toHaveLength(1);
			expect(h.audits).toEqual([
				{
					userId: SYSTEM_USER_ID,
					action: AuditLogActionType.GUILD_UPDATE,
					changes: [
						{
							key: 'features',
							old_value: [...BASE_FEATURES, GuildFeatures.PLANNED_JOIN_WAVES].sort(),
							new_value: [...BASE_FEATURES],
						},
					],
				},
			]);
			expect(
				(await pauseGuildInvites(h.deps, PAUSED_GUILD_ID, pauseRequest({until_ms: h.clock.now + HOUR_MS}))).status,
			).toBe('applied');
		});

		it('reschedules an entry whose end date moved later', async () => {
			h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.PLANNED_JOIN_WAVES], null, new Date(NOW + 3 * HOUR_MS));
			await h.schedule.zadd(GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY, NOW + HOUR_MS, GUILD_ID);
			h.clock.now = NOW + HOUR_MS;
			expect(await endExpiredPlannedJoinWaves(h.deps, 100)).toBe(0);
			expect(
				await h.schedule.zrangebyscore(GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY, NOW + 3 * HOUR_MS, NOW + 3 * HOUR_MS),
			).toEqual([GUILD_ID]);
			expect(h.guilds.current().features.has(GuildFeatures.PLANNED_JOIN_WAVES)).toBe(true);
			expect(h.guilds.writes).toBe(0);
		});

		it('drops an entry once the end date was cleared', async () => {
			h.guilds.row = guildRow([...BASE_FEATURES, GuildFeatures.PLANNED_JOIN_WAVES]);
			await h.schedule.zadd(GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY, NOW - 1, GUILD_ID);
			expect(await endExpiredPlannedJoinWaves(h.deps, 100)).toBe(0);
			expect(await wavesScheduled()).toEqual([]);
			expect(h.guilds.current().features.has(GuildFeatures.PLANNED_JOIN_WAVES)).toBe(true);
			expect(h.guilds.writes).toBe(0);
		});
	});
});
