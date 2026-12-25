// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {setDatabaseQueryExecutor} from '@app/api/database/CassandraQueryExecution';
import {
	startCassandraWriteCapture,
	stopCassandraWriteCapture,
} from '@app/api/database/capture/CassandraWriteCaptureLifecycle';
import {ensurePostgresKvSchema, PostgresKvQueryExecutor} from '@app/api/database/PostgresKvQueryExecutor';
import {Logger} from '@app/api/Logger';
import {BACKGROUND_READ_TIMEOUT_MS, initCassandra, shutdownCassandra} from '@pkgs/cassandra/src/Client';
import {getDefaultPostgresClient, initPostgres, shutdownPostgres} from '@pkgs/postgres/src/Client';

export async function openMigrationDatabase(): Promise<() => Promise<void>> {
	if (Config.database.backend === 'postgres') {
		await initPostgres(Config.postgres, (diagnostic) => Logger.error(diagnostic, 'Postgres connection error'));
		const postgres = getDefaultPostgresClient();
		await ensurePostgresKvSchema(postgres);
		setDatabaseQueryExecutor(new PostgresKvQueryExecutor(postgres));
		return shutdownPostgres;
	}
	await initCassandra({
		hosts: Config.cassandra.hosts.split(',').filter(Boolean),
		port: Config.cassandra.port,
		keyspace: Config.cassandra.keyspace,
		localDc: Config.cassandra.localDc,
		consistency: Config.cassandra.consistency,
		serialConsistency: Config.cassandra.serialConsistency,
		username: Config.cassandra.username || undefined,
		password: Config.cassandra.password || undefined,
		readTimeoutMs: BACKGROUND_READ_TIMEOUT_MS,
	});
	await startCassandraWriteCapture(Config.cassandraWriteCapture, 'worker');
	return async () => {
		await stopCassandraWriteCapture();
		await shutdownCassandra();
	};
}
