// SPDX-License-Identifier: AGPL-3.0-or-later

import {logBatch, logQuery} from '@app/api/database/CassandraDevLogger';
import {getIsDev, getKvMeta} from '@app/api/database/CassandraMetaRegistry';
import type {
	CassandraParams,
	KvAdvance,
	KvQueryMeta,
	PreparedQuery,
	QueryTemplate,
} from '@app/api/database/CassandraTypes';
import {
	assertNoUndefinedParams,
	getStatementMeta,
	isConditionalQuery,
	normalizeExecuteArgs,
	normalizeInParams,
} from '@app/api/database/CassandraTypes';
import type {CapturedStatement, WriteCaptureHook} from '@app/api/database/capture/CassandraWriteCapture';
import {LocalDate} from '@app/api/database/LocalDate';
import {Logger} from '@app/api/Logger';
import {chunkArray} from '@app/api/utils/ArrayUtils';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import {getClient, getLoadedCassandraDriver, getSerialConsistency} from '@pkgs/cassandra/src/Client';
import type cassandra from 'cassandra-driver';

const DEFAULT_MAX_PARTITION_KEYS_PER_QUERY = 100;

function isBusyConnectionError(err: unknown): boolean {
	return err instanceof Error && err.name === 'BusyConnectionError';
}

function isDriverOverloadError(err: unknown): boolean {
	if (isBusyConnectionError(err)) {
		return true;
	}
	if (err instanceof Error && err.name === 'NoHostAvailableError' && 'innerErrors' in err && err.innerErrors) {
		return Object.values(err.innerErrors as Record<string, unknown>).some(isBusyConnectionError);
	}
	return false;
}

function loadedDriver(): typeof cassandra {
	const driver = getLoadedCassandraDriver();
	if (!driver) {
		throw new Error('Cassandra driver is not loaded');
	}
	return driver;
}

function driverParams(params: object, meta?: KvQueryMeta): Record<string, unknown> {
	const out: Record<string, unknown> = {};
	for (const [key, value] of Object.entries(params)) {
		out[key] = value instanceof LocalDate ? value.toString() : value;
	}
	if (meta?.nowColumn) {
		out[meta.nowColumn] = loadedDriver().types.TimeUuid.now();
	}
	return out;
}

export function mapCassandraDriverError(err: unknown): unknown {
	return isDriverOverloadError(err) ? new ServiceUnavailableError() : err;
}

export interface CassandraQueryExecutorForTesting {
	executeQuery<T = Record<string, unknown>, P extends CassandraParams = CassandraParams>(
		query: PreparedQuery<P>,
	): Promise<Array<T>>;
	executePagedQuery?<T = Record<string, unknown>, P extends CassandraParams = CassandraParams>(
		query: PreparedQuery<P>,
		options: {
			pageSize: number;
			pageState?: string | null;
		},
	): Promise<PagedQueryResult<T>>;
	executeBatch(queries: Array<{query: string; params: object; meta?: KvQueryMeta}>, atomic?: boolean): Promise<void>;
	advanceRows?(writes: ReadonlyArray<KvAdvance>): Promise<Array<boolean>>;
	reset?(): void;
	shutdown?(): Promise<void>;
}

let injectedExecutorForTesting: CassandraQueryExecutorForTesting | null = null;
let configuredExecutor: CassandraQueryExecutorForTesting | null = null;
let writeCapture: WriteCaptureHook | null = null;

export function setCassandraWriteCapture(capture: WriteCaptureHook | null): void {
	writeCapture = capture;
}

function activeExecutor(): CassandraQueryExecutorForTesting | null {
	return injectedExecutorForTesting ?? configuredExecutor;
}

export function setDatabaseQueryExecutor(executor: CassandraQueryExecutorForTesting | null): void {
	configuredExecutor = executor;
}

export function hasDatabaseQueryExecutor(): boolean {
	return activeExecutor() !== null;
}

export function setCassandraQueryExecutorForTesting(executor: CassandraQueryExecutorForTesting | null): void {
	injectedExecutorForTesting = executor;
}

export function resetCassandraQueryExecutorForTesting(): void {
	injectedExecutorForTesting?.reset?.();
}

export async function shutdownCassandraQueryExecutorForTesting(): Promise<void> {
	await injectedExecutorForTesting?.shutdown?.();
	injectedExecutorForTesting = null;
}

export interface PagedQueryResult<T> {
	rows: Array<T>;
	pageState: string | null;
}

interface CassandraReadOptions {
	consistency: 'serial' | 'localQuorum';
}

function driverConsistencyOption(consistency: CassandraReadOptions['consistency'] | undefined): {consistency?: number} {
	if (!consistency) return {};
	const name = consistency === 'serial' ? getSerialConsistency() : consistency;
	const value = getLoadedCassandraDriver()?.types.consistencies[name];
	return value === undefined ? {} : {consistency: value};
}

function appliedOf(rows: ReadonlyArray<Record<string, unknown>>): boolean | undefined {
	const applied = rows[0]?.['[applied]'];
	return typeof applied === 'boolean' && rows.every((row) => row['[applied]'] === applied) ? applied : undefined;
}

function executeCaptured(
	capture: WriteCaptureHook,
	statement: CapturedStatement,
	conditional: boolean,
	options: cassandra.QueryOptions,
): Promise<cassandra.types.ResultSet> {
	const client = getClient();
	if (conditional) {
		return capture.conditional(
			statement,
			() => client.execute(statement.cql, statement.params, options),
			(result) => appliedOf(result.rows ?? []),
		);
	}
	return capture.plain([statement], false, (timestamp) =>
		client.execute(statement.cql, statement.params, {...options, timestamp}),
	);
}

async function collectSelectRows<T>(queryType: string, result: cassandra.types.ResultSet): Promise<Array<T>> {
	if (queryType !== 'SELECT' || !result.pageState) {
		return (result.rows ?? []) as Array<T>;
	}
	const rows: Array<T> = [];
	for await (const row of result) {
		rows.push(row as T);
	}
	return rows;
}

export async function executeQuery<T = Record<string, unknown>, P extends CassandraParams = CassandraParams>(
	queryOrPrepared: string | PreparedQuery<P>,
	params?: P,
	readOptions?: CassandraReadOptions,
): Promise<Array<T>> {
	const {cql, params: boundRaw} = normalizeExecuteArgs(queryOrPrepared, params);
	const meta = getStatementMeta(cql);
	const bound = normalizeInParams(meta, boundRaw);
	if (meta.unsafe) {
		throw new Error('Cannot prepare a statement that looks like `SELECT *`');
	}
	if (readOptions && meta.type !== 'SELECT') {
		throw new Error('Read consistency options require a SELECT query');
	}
	assertNoUndefinedParams(bound as Record<string, unknown>);
	const kvMeta = typeof queryOrPrepared === 'string' ? undefined : queryOrPrepared.kvMeta;
	const executor = activeExecutor();
	if (executor) {
		return executor.executeQuery<T, P>({cql, params: bound as P, kvMeta});
	}
	const isDev = getIsDev();
	const startTime = isDev ? performance.now() : 0;
	try {
		const driverBound = driverParams(bound, kvMeta);
		const options = {
			prepare: true,
			...(meta.type === 'SELECT' && readOptions?.consistency !== 'serial' ? {isIdempotent: true} : {}),
			...driverConsistencyOption(readOptions?.consistency),
		};
		let result: cassandra.types.ResultSet;
		if (writeCapture === null || meta.type === 'SELECT') {
			result = await getClient().execute(cql, driverBound, options);
		} else {
			const statementMeta = kvMeta ?? getKvMeta(cql);
			result = await executeCaptured(
				writeCapture,
				{cql, type: meta.type, params: driverBound, meta: statementMeta},
				isConditionalQuery({cql, params: bound, kvMeta: statementMeta}),
				options,
			);
		}
		const rows = await collectSelectRows<T>(meta.type, result);
		if (isDev) {
			const durationMs = performance.now() - startTime;
			logQuery(meta.type, cql, bound as Record<string, unknown>, durationMs, rows.length);
		}
		return rows;
	} catch (err: unknown) {
		const paramSummary: Record<string, unknown> = {};
		for (const [k, v] of Object.entries(bound as Record<string, unknown>)) {
			if (typeof v === 'string') paramSummary[k] = {type: 'string', len: v.length};
			else if (typeof v === 'bigint') paramSummary[k] = {type: 'bigint'};
			else if (typeof v === 'number') paramSummary[k] = {type: 'number'};
			else if (typeof v === 'boolean') paramSummary[k] = {type: 'boolean'};
			else if (v instanceof Buffer) paramSummary[k] = {type: 'buffer', len: v.length};
			else if (v instanceof Set) paramSummary[k] = {type: 'set', size: (v as Set<unknown>).size};
			else if (v instanceof Map) paramSummary[k] = {type: 'map', size: (v as Map<unknown, unknown>).size};
			else if (v instanceof Date) paramSummary[k] = {type: 'date'};
			else if (Array.isArray(v)) paramSummary[k] = {type: 'array', len: v.length};
			else if (v === null) paramSummary[k] = {type: 'null'};
			else paramSummary[k] = {type: typeof v};
		}
		const errorMessage = err instanceof Error ? err.message : String(err);
		Logger.warn({error: errorMessage, query: cql, params: paramSummary}, 'Cassandra query failed');
		throw mapCassandraDriverError(err);
	}
}

export async function executeConditional(query: PreparedQuery): Promise<boolean> {
	if (!isConditionalQuery(query)) {
		throw new Error('executeConditional requires a conditional query');
	}
	const rows = await executeQuery(query);
	const applied = rows[0]?.['[applied]'];
	const isBatch = query.kvMeta?.action === 'batch';
	if (
		typeof applied !== 'boolean' ||
		(!isBatch && rows.length !== 1) ||
		rows.some((row) => row['[applied]'] !== applied)
	) {
		throw new Error('Conditional write returned an invalid database result');
	}
	return applied;
}

export async function fetchOne<T = Record<string, unknown>, P extends CassandraParams = CassandraParams>(
	queryOrPrepared: PreparedQuery<P> | string,
	params?: P,
): Promise<T | null> {
	const [row] = await executeQuery<T, P>(queryOrPrepared, params);
	return row ?? null;
}

export async function fetchMany<T = Record<string, unknown>, P extends CassandraParams = CassandraParams>(
	queryOrPrepared: PreparedQuery<P> | string,
	params?: P,
	readOptions?: CassandraReadOptions,
): Promise<Array<T>> {
	return executeQuery<T, P>(queryOrPrepared, params, readOptions);
}

export async function fetchPage<T = Record<string, unknown>, P extends CassandraParams = CassandraParams>(
	queryOrPrepared: PreparedQuery<P> | string,
	params: P | undefined,
	options: {
		pageSize: number;
		pageState?: string | null;
		readTimeout?: number | undefined;
	},
): Promise<PagedQueryResult<T>> {
	const {cql, params: boundRaw} = normalizeExecuteArgs(queryOrPrepared, params);
	const meta = getStatementMeta(cql);
	const bound = normalizeInParams(meta, boundRaw);
	if (meta.unsafe) {
		throw new Error('Cannot prepare a statement that looks like `SELECT *`');
	}
	assertNoUndefinedParams(bound as Record<string, unknown>);
	const executor = activeExecutor();
	if (executor) {
		const preparedQuery = {
			cql,
			params: bound as P,
			kvMeta: typeof queryOrPrepared === 'string' ? undefined : queryOrPrepared.kvMeta,
		};
		if (executor.executePagedQuery) {
			return executor.executePagedQuery<T, P>(preparedQuery, options);
		}
		const rows = await executor.executeQuery<T, P>(preparedQuery);
		return {
			rows: rows.slice(0, options.pageSize),
			pageState: null,
		};
	}
	const result = await getClient().execute(cql, driverParams(bound), {
		prepare: true,
		...(meta.type === 'SELECT' && options.readTimeout === undefined ? {isIdempotent: true} : {}),
		fetchSize: options.pageSize,
		pageState: options.pageState ?? undefined,
		readTimeout: options.readTimeout,
	});
	return {
		rows: (result.rows as Array<T>) ?? [],
		pageState: result.pageState ?? null,
	};
}

export async function fetchManyInChunks<
	T = Record<string, unknown>,
	V = unknown,
	P extends CassandraParams = CassandraParams,
>(
	query: QueryTemplate<P> | PreparedQuery<P> | string,
	values: Array<V>,
	paramsFactory: (chunk: Array<V>) => P,
	chunkSize = DEFAULT_MAX_PARTITION_KEYS_PER_QUERY,
): Promise<Array<T>> {
	if (values.length === 0) return [];
	const chunks = chunkArray(values, chunkSize);
	const results = await Promise.all(
		chunks.map(async (chunk) => {
			const params = paramsFactory(chunk);
			if (typeof query === 'string') {
				return executeQuery<T, P>(query, params);
			}
			if ((query as PreparedQuery<P>).params !== undefined) {
				return executeQuery<T, P>(query as PreparedQuery<P>);
			}
			return executeQuery<T, P>((query as QueryTemplate<P>).bind(params));
		}),
	);
	return results.flat();
}

export async function advanceRows(
	writes: ReadonlyArray<KvAdvance>,
	readThenWrite: () => Promise<Array<boolean>>,
): Promise<Array<boolean>> {
	if (writes.length === 0) return [];
	const executor = activeExecutor();
	return executor?.advanceRows ? executor.advanceRows(writes) : readThenWrite();
}

export async function advanceRow(write: KvAdvance, readThenWrite: () => Promise<boolean>): Promise<boolean> {
	const [written] = await advanceRows([write], async () => [await readThenWrite()]);
	return written === true;
}

export async function upsertOne<P extends CassandraParams = CassandraParams>(
	queryOrPrepared: PreparedQuery<P> | string,
	params?: P,
): Promise<void> {
	assertUnconditional(normalizeExecuteArgs(queryOrPrepared, params));
	await executeQuery(queryOrPrepared, params);
}

export async function deleteOneOrMany<P extends CassandraParams = CassandraParams>(
	queryOrPrepared: PreparedQuery<P> | string,
	params?: P,
): Promise<void> {
	assertUnconditional(normalizeExecuteArgs(queryOrPrepared, params));
	await executeQuery(queryOrPrepared, params);
}

function assertUnconditional(query: PreparedQuery): void {
	if (isConditionalQuery(query)) {
		throw new Error('Conditional writes must use executeConditional to preserve their result');
	}
}

interface BatchQuery {
	query: string;
	params: object;
	meta?: KvQueryMeta;
}

function assertBatchable(queries: ReadonlyArray<BatchQuery>): void {
	for (const {query, params, meta} of queries) {
		assertUnconditional({cql: query, params: params as CassandraParams, kvMeta: meta});
		if (getStatementMeta(query).unsafe) {
			throw new Error('Cannot prepare a statement that looks like `SELECT *`');
		}
	}
	for (const {params} of queries) {
		assertNoUndefinedParams(params as Record<string, unknown>);
	}
}

class PartialWriteError extends Error {
	constructor(cause: unknown) {
		super('Some writes may have applied before one failed', {cause});
		this.name = 'PartialWriteError';
	}
}

export async function executeEach(queries: ReadonlyArray<PreparedQuery>, concurrency: number): Promise<void> {
	if (queries.length === 0) return;
	const batchQueries = queries.map((q) => ({query: q.cql, params: q.params, meta: q.kvMeta}));
	assertBatchable(batchQueries);
	const executor = activeExecutor();
	if (executor) {
		await executor.executeBatch(batchQueries, false);
		return;
	}
	const statements = batchQueries.map(({query, params, meta}) => ({
		query,
		params: driverParams(normalizeInParams(getStatementMeta(query), params as CassandraParams), meta),
	}));
	const send = async (timestamp?: number) => {
		const client = getClient();
		try {
			await mapWithConcurrency(statements, concurrency, ({query, params}) =>
				client.execute(query, params, {prepare: true, ...(timestamp !== undefined && {timestamp})}),
			);
		} catch (err: unknown) {
			if (statements.length === 1) throw err;
			throw new PartialWriteError(err);
		}
	};
	try {
		if (writeCapture === null) {
			await send();
		} else {
			await writeCapture.plain(
				statements.map(({query, params}, index) => ({
					cql: query,
					type: getStatementMeta(query).type,
					params,
					meta: batchQueries[index]?.meta ?? getKvMeta(query),
				})),
				false,
				send,
			);
		}
	} catch (err: unknown) {
		throw mapCassandraDriverError(err instanceof PartialWriteError ? err.cause : err);
	}
}

async function executeBatch(
	queries: Array<BatchQuery>,
	atomic = true,
	consistency?: CassandraReadOptions['consistency'],
): Promise<void> {
	if (queries.length === 0) return;
	assertBatchable(queries);
	const executor = activeExecutor();
	if (executor) {
		await executor.executeBatch(queries, atomic);
		return;
	}
	const options = {
		prepare: true,
		logged: atomic,
		counter: false,
		...driverConsistencyOption(consistency),
	};
	const isDev = getIsDev();
	const startTime = isDev ? performance.now() : 0;
	const statements = queries.map(({query, params, meta}) => ({
		query,
		params: driverParams(normalizeInParams(getStatementMeta(query), params as CassandraParams), meta),
	}));
	try {
		if (writeCapture === null) {
			await getClient().batch(statements, options);
		} else {
			await writeCapture.plain(
				statements.map(({query, params}, index) => ({
					cql: query,
					type: getStatementMeta(query).type,
					params,
					meta: queries[index]?.meta ?? getKvMeta(query),
				})),
				atomic,
				(timestamp) => getClient().batch(statements, {...options, timestamp}),
			);
		}
	} catch (err: unknown) {
		throw mapCassandraDriverError(err);
	}
	if (isDev) {
		const durationMs = performance.now() - startTime;
		logBatch(queries, durationMs);
	}
}

export class BatchBuilder {
	private queries: Array<BatchQuery> = [];

	add(query: string, params: object, meta?: KvQueryMeta): this {
		this.queries.push({query, params, meta});
		return this;
	}

	addPrepared(q: PreparedQuery): this {
		this.queries.push({query: q.cql, params: q.params, meta: q.kvMeta});
		return this;
	}

	async execute(atomic = true, consistency?: CassandraReadOptions['consistency']): Promise<void> {
		if (this.queries.length === 0) return;
		await executeBatch(this.queries, atomic, consistency);
	}

	async executeChunked(chunkSize: number, atomic = false): Promise<void> {
		if (this.queries.length === 0) return;
		for (let i = 0; i < this.queries.length; i += chunkSize) {
			await executeBatch(this.queries.slice(i, i + chunkSize), atomic);
		}
	}
}

const MAX_BATCH_STATEMENTS = 60;

export async function executeGroupedBatches(
	groups: ReadonlyArray<ReadonlyArray<PreparedQuery>>,
	maxStatements = MAX_BATCH_STATEMENTS,
): Promise<void> {
	let batch = new BatchBuilder();
	let size = 0;
	for (const group of groups) {
		if (size > 0 && size + group.length > maxStatements) {
			await batch.execute();
			batch = new BatchBuilder();
			size = 0;
		}
		for (const query of group) batch.addPrepared(query);
		size += group.length;
	}
	await batch.execute();
}
