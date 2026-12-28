// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import type {GuildID, SoundboardSoundID} from '@app/api/BrandedTypes';
import {withGuildUpdateLock} from '@app/api/guild/GuildUpdateLock';
import {dispatchSoundboardSlotsChange, resendGuildSoundboardSounds} from '@app/api/guild/SoundboardSlots';
import {resolveGuildSoundboardSlots} from '@app/api/guild/services/content/ExpressionHelpers';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {Guild} from '@app/api/models/Guild';
import {isSoundboardEnabled} from '@app/api/voice/soundboard/SoundboardSwitch';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {sortRulesBySpecificity} from '@fluxer/limits/src/LimitRuleRuntime';
import type {LimitConfigSnapshot, LimitRule} from '@fluxer/limits/src/LimitTypes';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';
import {z} from 'zod';

const SWEEP_TASK = 'sweepSoundboardSlots';
const SWEEP_PAGE_LOCK_KEY = 'sweep:soundboard_slots:page';
const SWEEP_PAGE_LOCK_TTL_SECONDS = ms('15 minutes') / 1000;
const SWEEP_PAGE_BUSY_RETRY_MS = ms('30 seconds');
const PAGE_SIZE = 200;
const RESEND_DELAY_MS = ms('30 seconds');
const SLOT_KEYS = ['max_guild_soundboard_sounds', 'max_guild_soundboard_sounds_more'] as const;

const SlotRuleSchema = z.object({
	id: z.string(),
	filters: z.object({traits: z.array(z.string()), guildFeatures: z.array(z.string())}),
	limits: z.object({
		max_guild_soundboard_sounds: z.number().optional(),
		max_guild_soundboard_sounds_more: z.number().optional(),
	}),
});
const SlotsJobSchema = z.object({
	before: z.array(SlotRuleSchema),
	after: z.string().regex(/^\d+$/).optional(),
});
const ResendJobSchema = z.object({
	resend: z.literal(true),
	after: z.string().regex(/^\d+$/).optional(),
});
const JobSchema = z.union([ResendJobSchema, SlotsJobSchema]);

type SweepJob = z.infer<typeof SlotsJobSchema>;
type ResendJob = z.infer<typeof ResendJobSchema>;
type SlotRule = z.infer<typeof SlotRuleSchema>;

function soundboardSlotRules(snapshot: LimitConfigSnapshot): Array<SlotRule> {
	return sortRulesBySpecificity(snapshot.rules).flatMap((rule) => {
		const limits: SlotRule['limits'] = {};
		for (const key of SLOT_KEYS) {
			const value = rule.limits[key];
			if (typeof value === 'number' && Number.isFinite(value) && value >= 0) limits[key] = value;
		}
		if (Object.keys(limits).length === 0) return [];
		const filters = {
			traits: [...(rule.filters?.traits ?? [])].sort(),
			guildFeatures: [...(rule.filters?.guildFeatures ?? [])].sort(),
		};
		return [{id: rule.id, filters, limits}];
	});
}

function slotRulesKey(rules: ReadonlyArray<SlotRule>): string {
	return JSON.stringify(rules.map(({filters, limits}) => [filters, limits[SLOT_KEYS[0]], limits[SLOT_KEYS[1]]]));
}

function slotRulesSource(rules: ReadonlyArray<SlotRule>): Pick<LimitConfigService, 'getConfigSnapshot'> {
	const snapshot: LimitConfigSnapshot = {traitDefinitions: [], rules: rules as Array<LimitRule>};
	return {getConfigSnapshot: () => snapshot};
}

async function addSweepJob(
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
	job: SweepJob | ResendJob,
	runAt?: Date,
): Promise<void> {
	await workerService.addJob(SWEEP_TASK, job, runAt ? {runAt} : undefined);
}

export async function queueSoundboardSlotsSweep(
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
	previous: LimitConfigSnapshot,
	next: LimitConfigSnapshot,
): Promise<void> {
	const before = soundboardSlotRules(previous);
	if (slotRulesKey(before) === slotRulesKey(soundboardSlotRules(next))) return;
	if (!(await isSoundboardEnabled())) return;
	try {
		await addSweepJob(workerService, {before});
	} catch (error) {
		Logger.error({error}, 'Failed to queue the soundboard slot sweep after a limit change');
	}
}

async function sweepGuild(params: {
	guild: Guild;
	before: Pick<LimitConfigService, 'getConfigSnapshot'>;
	live: Pick<LimitConfigService, 'getConfigSnapshot'>;
}): Promise<boolean> {
	const {guild, before, live} = params;
	if (resolveGuildSoundboardSlots(before, guild.features) === resolveGuildSoundboardSlots(live, guild.features)) {
		return false;
	}
	const {guildRepository, gatewayService, cacheService} = getWorkerDependencies();
	return withGuildUpdateLock(cacheService, guild.id, async () => {
		const current = await guildRepository.findUnique(guild.id);
		if (!current) return false;
		return dispatchSoundboardSlotsChange(
			{guilds: guildRepository, gateway: gatewayService},
			{
				guildId: current.id,
				beforeSlots: resolveGuildSoundboardSlots(before, current.features),
				afterSlots: resolveGuildSoundboardSlots(live, current.features),
			},
		);
	});
}

async function sweepPage(job: SweepJob, pageSize: number): Promise<void> {
	const {guildRepository, limitConfigService, workerService} = getWorkerDependencies();
	await limitConfigService.refreshCache();
	const before = slotRulesSource(job.before);
	const page = await guildRepository.listAllGuildsPaginated(
		pageSize,
		job.after !== undefined ? (BigInt(job.after) as GuildID) : undefined,
	);
	let resent = 0;
	for (const guild of page) {
		try {
			if (await sweepGuild({guild, before, live: limitConfigService})) resent += 1;
		} catch (error) {
			Logger.error(
				{error, guildId: guild.id.toString()},
				'Failed to resend soundboard availability after a limit change',
			);
		}
	}
	Logger.info({guilds: page.length, resent}, 'Swept soundboard availability for a page of guilds');
	const last = page[page.length - 1];
	if (page.length < pageSize || !last) return;
	await addSweepJob(workerService, {before: job.before, after: last.id.toString()});
}

export async function queueSoundboardResend(
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
): Promise<void> {
	try {
		await addSweepJob(workerService, {resend: true}, new Date(Date.now() + RESEND_DELAY_MS));
	} catch (error) {
		Logger.error({error}, 'Failed to queue the soundboard resend after the soundboard guilds changed');
	}
}

async function resendPage(job: ResendJob, pageSize: number): Promise<void> {
	const {guildRepository, gatewayService, cacheService, limitConfigService, workerService} = getWorkerDependencies();
	await limitConfigService.refreshCache();
	const rows = await guildRepository.listSoundboardSoundGuildsPaginated(
		pageSize,
		job.after !== undefined ? (BigInt(job.after) as SoundboardSoundID) : undefined,
	);
	const guildIds = [...new Map(rows.map((row) => [row.guild_id.toString(), row.guild_id])).values()];
	let resent = 0;
	for (const guildId of guildIds) {
		try {
			const sent = await withGuildUpdateLock(cacheService, guildId, async () => {
				const guild = await guildRepository.findUnique(guildId);
				if (!guild) return false;
				return resendGuildSoundboardSounds(
					{guilds: guildRepository, gateway: gatewayService},
					{guildId, slots: resolveGuildSoundboardSlots(limitConfigService, guild.features)},
				);
			});
			if (sent) resent += 1;
		} catch (error) {
			Logger.error(
				{error, guildId: guildId.toString()},
				'Failed to resend soundboard sounds after the soundboard guilds changed',
			);
		}
	}
	Logger.info({guilds: guildIds.length, resent}, 'Resent soundboard sounds for a page of guilds');
	const last = rows[rows.length - 1];
	if (rows.length < pageSize || !last) return;
	await addSweepJob(workerService, {resend: true, after: last.sound_id.toString()});
}

async function sweepSoundboardSlotsPage(payload: unknown, pageSize: number): Promise<void> {
	const job = JobSchema.parse(payload);
	if (!(await isSoundboardEnabled())) {
		Logger.info(job, 'Dropped a soundboard sweep job while the soundboard is off');
		return;
	}
	const {kvClient, workerService} = getWorkerDependencies();
	const lock = randomUUID();
	if (!(await kvClient.acquireLock(SWEEP_PAGE_LOCK_KEY, lock, SWEEP_PAGE_LOCK_TTL_SECONDS))) {
		await addSweepJob(workerService, job, new Date(Date.now() + SWEEP_PAGE_BUSY_RETRY_MS));
		return;
	}
	try {
		if ('resend' in job) await resendPage(job, pageSize);
		else await sweepPage(job, pageSize);
	} finally {
		await kvClient.releaseLock(SWEEP_PAGE_LOCK_KEY, lock);
	}
}

const sweepSoundboardSlots: WorkerTaskHandler = (payload) => sweepSoundboardSlotsPage(payload, PAGE_SIZE);

export default sweepSoundboardSlots;
