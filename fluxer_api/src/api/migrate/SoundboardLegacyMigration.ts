// SPDX-License-Identifier: AGPL-3.0-or-later

import {parseArgs} from 'node:util';
import {createGuildID, createSoundboardSoundID, type GuildID, type UserID} from '@app/api/BrandedTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import {type MigrationOutput, MigrationUsageError, positiveInteger} from '@app/api/migrate/MigrationCli';
import type {LegacySound, LegacySoundSelection} from '@app/api/models/LegacySound';
import {defaultUserGuildSettingsRow} from '@app/api/models/UserGuildSettings';
import {
	type LegacyScanPage,
	type LegacySoundRepository,
	legacySoundSourceKey,
	legacySoundStorageKey,
} from '@app/api/user/legacy_sound/LegacySoundRepository';
import type {UserSettingsRepository} from '@app/api/user/repositories/UserSettingsRepository';

const SOUNDBOARD_LEGACY_DEFAULT_PAGE_SIZE = 500;
const GUILD_SCOPE_PREFIX = 'guild:';

export const SOUNDBOARD_LEGACY_USAGE = `usage: MigrateEntrypoint soundboard-legacy [--cleanup] [--dry-run] [--page-size <n>]

  Turns the old entrance sounds into legacy sounds. Copies each clip to
  soundboard-sounds/{sound_id} and maps the old selections to join_sound.
  --cleanup    delete the old entrance-sounds/ objects once every copy is verified,
               refuses and deletes nothing when any copy is missing or differs
  --dry-run    report what would change without writing
  --page-size  rows per page when reading the old tables, ${SOUNDBOARD_LEGACY_DEFAULT_PAGE_SIZE} by default`;

export interface SoundboardLegacyMigrationOptions {
	cleanup: boolean;
	dryRun: boolean;
	pageSize: number;
}

export interface SoundboardLegacyMigrationDeps {
	legacySounds: LegacySoundRepository;
	settings: Pick<UserSettingsRepository, 'findGuildSettings' | 'upsertGuildSettings'>;
	guilds: Pick<GuildRepository, 'getMember'>;
	storage: Pick<IStorageService, 'getObjectMetadata' | 'copyObject' | 'deleteObject'>;
	bucket: string;
	soundboardEnabled: () => Promise<boolean>;
}

interface SoundboardLegacyMismatch {
	userId: string;
	soundId: string;
	reason: 'missing_source' | 'size_mismatch' | 'missing_copy';
}

export interface SoundboardLegacyCleanupReport {
	cleanup: true;
	dryRun: boolean;
	verified: boolean;
	sounds: {
		total: number;
		verified: number;
		mismatched: number;
	};
	deletedSources: number;
	mismatches: Array<SoundboardLegacyMismatch>;
}

export interface SoundboardLegacyMigrationReport {
	dryRun: boolean;
	verified: boolean;
	sounds: {
		total: number;
		copied: number;
		alreadyCopied: number;
		mismatched: number;
	};
	selections: {
		total: number;
		guildJoinSounds: number;
		defaultJoinSounds: number;
		keptExisting: number;
		droppedDms: number;
		droppedNotMember: number;
		droppedUnknownSound: number;
		droppedInvalidScope: number;
		supersededGlobal: number;
	};
	mismatches: Array<SoundboardLegacyMismatch>;
}

export function parseSoundboardLegacyArgs(args: ReadonlyArray<string>): SoundboardLegacyMigrationOptions {
	let values: {cleanup?: boolean; 'dry-run'?: boolean; 'page-size'?: string};
	try {
		values = parseArgs({
			args: [...args],
			strict: true,
			allowPositionals: false,
			options: {
				cleanup: {type: 'boolean'},
				'dry-run': {type: 'boolean'},
				'page-size': {type: 'string'},
			},
		}).values;
	} catch (error) {
		throw new MigrationUsageError(error instanceof Error ? error.message : String(error));
	}
	return {
		cleanup: values.cleanup ?? false,
		dryRun: values['dry-run'] ?? false,
		pageSize: positiveInteger('page-size', values['page-size'], SOUNDBOARD_LEGACY_DEFAULT_PAGE_SIZE),
	};
}

async function* scanAll<T>(
	scan: (pageSize: number, pageState: string | null) => Promise<LegacyScanPage<T>>,
	pageSize: number,
): AsyncGenerator<T> {
	let pageState: string | null = null;
	do {
		const page = await scan(pageSize, pageState);
		yield* page.items;
		pageState = page.pageState;
	} while (pageState !== null);
}

function emptyReport(dryRun: boolean): SoundboardLegacyMigrationReport {
	return {
		dryRun,
		verified: false,
		sounds: {total: 0, copied: 0, alreadyCopied: 0, mismatched: 0},
		selections: {
			total: 0,
			guildJoinSounds: 0,
			defaultJoinSounds: 0,
			keptExisting: 0,
			droppedDms: 0,
			droppedNotMember: 0,
			droppedUnknownSound: 0,
			droppedInvalidScope: 0,
			supersededGlobal: 0,
		},
		mismatches: [],
	};
}

async function copySound(
	sound: LegacySound,
	options: SoundboardLegacyMigrationOptions,
	deps: SoundboardLegacyMigrationDeps,
	report: SoundboardLegacyMigrationReport,
): Promise<void> {
	const mismatch = (reason: SoundboardLegacyMismatch['reason']) => {
		report.sounds.mismatched += 1;
		report.mismatches.push({userId: sound.userId.toString(), soundId: sound.soundId.toString(), reason});
	};
	const sourceKey = legacySoundSourceKey(sound);
	const destinationKey = legacySoundStorageKey(sound);
	const [source, destination] = await Promise.all([
		deps.storage.getObjectMetadata(deps.bucket, sourceKey),
		deps.storage.getObjectMetadata(deps.bucket, destinationKey),
	]);
	const expectedBytes = source?.contentLength ?? sound.sizeBytes;
	if (destination && destination.contentLength === expectedBytes) {
		report.sounds.alreadyCopied += 1;
		return;
	}
	if (!source) {
		mismatch('missing_source');
		return;
	}
	if (options.dryRun) {
		report.sounds.copied += 1;
		return;
	}
	await deps.storage.copyObject({
		sourceBucket: deps.bucket,
		sourceKey,
		destinationBucket: deps.bucket,
		destinationKey,
		newContentType: sound.contentType,
	});
	const copied = await deps.storage.getObjectMetadata(deps.bucket, destinationKey);
	if (copied?.contentLength !== source.contentLength) {
		mismatch('size_mismatch');
		return;
	}
	report.sounds.copied += 1;
}

async function writeJoinSound(
	userId: UserID,
	guildId: GuildID | null,
	selection: LegacySoundSelection,
	options: SoundboardLegacyMigrationOptions,
	deps: SoundboardLegacyMigrationDeps,
): Promise<boolean> {
	const current = await deps.settings.findGuildSettings(userId, guildId);
	if (current?.joinSoundId != null) return false;
	if (options.dryRun) return true;
	await deps.settings.upsertGuildSettings({
		...(current?.toRow() ?? defaultUserGuildSettingsRow(userId, guildId ?? createGuildID(0n))),
		join_sound_id: createSoundboardSoundID(BigInt(selection.soundId)),
		join_sound_guild_id: createGuildID(0n),
	});
	return true;
}

async function mapUserSelections(
	userId: UserID,
	selections: ReadonlyArray<LegacySoundSelection>,
	options: SoundboardLegacyMigrationOptions,
	deps: SoundboardLegacyMigrationDeps,
	report: SoundboardLegacyMigrationReport,
): Promise<void> {
	const counts = report.selections;
	const soundExists = async (selection: LegacySoundSelection) =>
		(await deps.legacySounds.getSound(userId, selection.soundId)) !== null;
	const defaults: Array<LegacySoundSelection> = [];
	for (const selection of selections) {
		if (selection.scopeId === 'dms') {
			counts.droppedDms += 1;
			continue;
		}
		if (selection.scopeId === 'guilds' || selection.scopeId === 'global') {
			defaults.push(selection);
			continue;
		}
		const rawGuildId = selection.scopeId.startsWith(GUILD_SCOPE_PREFIX)
			? selection.scopeId.slice(GUILD_SCOPE_PREFIX.length)
			: '';
		if (!/^[1-9]\d*$/.test(rawGuildId)) {
			counts.droppedInvalidScope += 1;
			continue;
		}
		if (!(await soundExists(selection))) {
			counts.droppedUnknownSound += 1;
			continue;
		}
		const guildId = createGuildID(BigInt(rawGuildId));
		if (!(await deps.guilds.getMember(guildId, userId))) {
			counts.droppedNotMember += 1;
			continue;
		}
		if (await writeJoinSound(userId, guildId, selection, options, deps)) counts.guildJoinSounds += 1;
		else counts.keptExisting += 1;
	}
	defaults.sort((a, b) => (a.scopeId === 'guilds' ? 0 : 1) - (b.scopeId === 'guilds' ? 0 : 1));
	let chosen: LegacySoundSelection | null = null;
	for (const selection of defaults) {
		if (chosen) {
			counts.supersededGlobal += 1;
		} else if (await soundExists(selection)) {
			chosen = selection;
		} else {
			counts.droppedUnknownSound += 1;
		}
	}
	if (!chosen) return;
	if (await writeJoinSound(userId, null, chosen, options, deps)) counts.defaultJoinSounds += 1;
	else counts.keptExisting += 1;
}

async function assertWritable(
	options: SoundboardLegacyMigrationOptions,
	deps: Pick<SoundboardLegacyMigrationDeps, 'soundboardEnabled'>,
): Promise<void> {
	if (options.dryRun || (await deps.soundboardEnabled())) return;
	throw new MigrationUsageError(
		'soundboard-legacy changes nothing while the soundboard switch is off, turn fluxer_voice enabled and soundboard_enabled on first or run it with --dry-run',
	);
}

export async function runSoundboardLegacyMigration(
	options: SoundboardLegacyMigrationOptions,
	output: MigrationOutput,
	deps: SoundboardLegacyMigrationDeps,
): Promise<SoundboardLegacyMigrationReport> {
	await assertWritable(options, deps);
	const report = emptyReport(options.dryRun);
	output.info(`${options.dryRun ? 'checking' : 'copying'} entrance sound clips`);
	for await (const sound of scanAll((size, state) => deps.legacySounds.scanSounds(size, state), options.pageSize)) {
		report.sounds.total += 1;
		await copySound(sound, options, deps, report);
	}
	output.info('mapping entrance sound selections to join_sound');
	const byUser = new Map<UserID, Array<LegacySoundSelection>>();
	for await (const selection of scanAll(
		(size, state) => deps.legacySounds.scanSelections(size, state),
		options.pageSize,
	)) {
		report.selections.total += 1;
		const list = byUser.get(selection.userId) ?? [];
		list.push(selection);
		byUser.set(selection.userId, list);
	}
	for (const [userId, selections] of byUser) {
		await mapUserSelections(userId, selections, options, deps, report);
	}
	report.verified = report.mismatches.length === 0;
	return report;
}

export async function runSoundboardLegacyCleanup(
	options: SoundboardLegacyMigrationOptions,
	output: MigrationOutput,
	deps: SoundboardLegacyMigrationDeps,
): Promise<SoundboardLegacyCleanupReport> {
	await assertWritable(options, deps);
	const report: SoundboardLegacyCleanupReport = {
		cleanup: true,
		dryRun: options.dryRun,
		verified: false,
		sounds: {total: 0, verified: 0, mismatched: 0},
		deletedSources: 0,
		mismatches: [],
	};
	output.info('verifying soundboard copies of the old clips');
	const sourceKeys = new Set<string>();
	for await (const sound of scanAll((size, state) => deps.legacySounds.scanSounds(size, state), options.pageSize)) {
		report.sounds.total += 1;
		const sourceKey = legacySoundSourceKey(sound);
		const [source, copy] = await Promise.all([
			deps.storage.getObjectMetadata(deps.bucket, sourceKey),
			deps.storage.getObjectMetadata(deps.bucket, legacySoundStorageKey(sound)),
		]);
		const expectedBytes = source?.contentLength ?? sound.sizeBytes;
		if (copy?.contentLength !== expectedBytes) {
			report.sounds.mismatched += 1;
			report.mismatches.push({
				userId: sound.userId.toString(),
				soundId: sound.soundId.toString(),
				reason: copy ? 'size_mismatch' : 'missing_copy',
			});
			continue;
		}
		report.sounds.verified += 1;
		if (source) sourceKeys.add(sourceKey);
	}
	report.verified = report.mismatches.length === 0;
	if (!report.verified) {
		output.info('refusing to delete the old clips: some copies are missing or differ');
		return report;
	}
	if (options.dryRun) {
		report.deletedSources = sourceKeys.size;
		return report;
	}
	output.info('deleting the old clips');
	for (const key of sourceKeys) {
		await deps.storage.deleteObject(deps.bucket, key);
		report.deletedSources += 1;
	}
	return report;
}
