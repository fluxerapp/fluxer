// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	FILES_TO_S3_USAGE,
	parseFilesystemS3Args,
	runFilesystemS3Migration,
	runS3Empty,
} from '@app/api/migrate/FilesystemS3Migration';
import {
	MIGRATE_EXIT,
	type MigrateExitCode,
	type MigrationOutput,
	MigrationUsageError,
} from '@app/api/migrate/MigrationCli';
import {
	parseS3FilesystemArgs,
	runS3FilesystemMigration,
	STORAGE_MIGRATION_USAGE,
} from '@app/api/migrate/S3FilesystemMigration';
import {
	parseSoundboardLegacyArgs,
	runSoundboardLegacyCleanup,
	runSoundboardLegacyMigration,
	SOUNDBOARD_LEGACY_USAGE,
} from '@app/api/migrate/SoundboardLegacyMigration';
import {
	KV_MIGRATION_USAGE,
	parseValkeyPostgresArgs,
	runValkeyPostgresMigration,
} from '@app/api/migrate/ValkeyPostgresMigration';
import {isSoundboardOn} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';

const USAGE = `usage: MigrateEntrypoint <kv|storage|storage-to-s3|storage-empty-s3|soundboard-legacy> [flags]

${KV_MIGRATION_USAGE}

${STORAGE_MIGRATION_USAGE}

${FILES_TO_S3_USAGE}

${SOUNDBOARD_LEGACY_USAGE}`;

async function initialize(): Promise<void> {
	const [{initializeConfig}, {initializeLogger}, {Config}, {Logger}] = await Promise.all([
		import('@app/api/Config'),
		import('@app/api/Logger'),
		import('@app/Config'),
		import('@app/Logger'),
	]);
	initializeConfig(Config);
	initializeLogger(Logger);
}

const output: MigrationOutput = {
	info: (message) => process.stderr.write(`${message}\n`),
	report: (report) => process.stdout.write(`${JSON.stringify(report)}\n`),
};

async function runSoundboardLegacyCommand(options: ReturnType<typeof parseSoundboardLegacyArgs>) {
	const [
		{Config},
		{openMigrationDatabase},
		{createStorageService, shutdownStorageChangeFeed},
		{GuildRepository},
		{LegacySoundRepository},
		{UserSettingsRepository},
		{InstanceConfigRepository},
	] = await Promise.all([
		import('@app/api/Config'),
		import('@app/api/migrate/MigrationDatabase'),
		import('@app/api/infrastructure/StorageServiceFactory'),
		import('@app/api/guild/repositories/GuildRepository'),
		import('@app/api/user/legacy_sound/LegacySoundRepository'),
		import('@app/api/user/repositories/UserSettingsRepository'),
		import('@app/api/instance/InstanceConfigRepository'),
	]);
	const close = await openMigrationDatabase();
	const instanceConfig = new InstanceConfigRepository();
	try {
		const run = options.cleanup ? runSoundboardLegacyCleanup : runSoundboardLegacyMigration;
		return await run(options, output, {
			legacySounds: new LegacySoundRepository(),
			settings: new UserSettingsRepository(),
			guilds: new GuildRepository(),
			storage: createStorageService(),
			bucket: Config.s3.buckets.cdn,
			soundboardEnabled: async () => isSoundboardOn(await instanceConfig.getFluxerVoiceConfig()),
		});
	} finally {
		await instanceConfig.shutdown();
		await shutdownStorageChangeFeed();
		await close();
	}
}

async function main(argv: ReadonlyArray<string>): Promise<MigrateExitCode> {
	const [command, ...rest] = argv;
	try {
		switch (command) {
			case 'kv': {
				const options = parseValkeyPostgresArgs(rest);
				await initialize();
				const report = await runValkeyPostgresMigration(options, output);
				output.report(report);
				return report.verified ? MIGRATE_EXIT.ok : MIGRATE_EXIT.mismatch;
			}
			case 'storage': {
				const options = parseS3FilesystemArgs(rest, process.env);
				await initialize();
				const report = await runS3FilesystemMigration(options, output);
				output.report(report);
				return report.verified ? MIGRATE_EXIT.ok : MIGRATE_EXIT.mismatch;
			}
			case 'storage-to-s3': {
				const options = parseFilesystemS3Args(rest, process.env);
				await initialize();
				const report = await runFilesystemS3Migration(options, output);
				output.report(report);
				return report.verified ? MIGRATE_EXIT.ok : MIGRATE_EXIT.mismatch;
			}
			case 'storage-empty-s3': {
				if (rest.length > 0) throw new MigrationUsageError('storage-empty-s3 takes no flags');
				await initialize();
				output.report(await runS3Empty(output));
				return MIGRATE_EXIT.ok;
			}
			case 'soundboard-legacy': {
				const options = parseSoundboardLegacyArgs(rest);
				await initialize();
				const report = await runSoundboardLegacyCommand(options);
				output.report(report);
				return report.verified ? MIGRATE_EXIT.ok : MIGRATE_EXIT.mismatch;
			}
			default:
				process.stderr.write(`${USAGE}\n`);
				return MIGRATE_EXIT.usage;
		}
	} catch (error) {
		if (error instanceof MigrationUsageError) {
			process.stderr.write(`${error.message}\n\n${USAGE}\n`);
			return MIGRATE_EXIT.usage;
		}
		process.stderr.write(`${error instanceof Error ? error.message : String(error)}\n`);
		return MIGRATE_EXIT.failed;
	}
}

process.exitCode = await main(process.argv.slice(2));
