// SPDX-License-Identifier: AGPL-3.0-or-later

import {setTimeout as sleep} from 'node:timers/promises';
import {hasDatabaseQueryExecutor} from '@app/api/database/CassandraQueryExecution';
import {Logger} from '@app/api/Logger';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import {registerCounter, registerGauge, registerHistogram} from '@fluxer/hono/src/middleware/Metrics';
import {getClient} from '@pkgs/cassandra/src/Client';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export type MentionFanoutLane = 'direct' | 'bulk';

const WINDOW_MS = 1000;
const BLOCK_OPS = 50;
const BULK_SHARE = 0.8;
const DEFAULT_NODE_OPS_PER_SEC = 8000;
const START_SHARE = 0.5;
const FLOOR_SHARE = 0.05;
const GROW_SHARE = 0.05;
const DEGRADED_SHARE = 0.5;
const HIGH_P99_MS = 50;
const LOW_P99_MS = 20;
const MAX_IN_FLIGHT_PER_HOST = 256;
const PAUSE_SECONDS = 5;
const CUT_COOLDOWN_SECONDS = 2;
const GROW_COOLDOWN_SECONDS = 1;
const RATE_REFRESH_MS = 1000;
const PAUSE_REFRESH_MS = 250;
const PARTICIPANT_BUCKET_MS = 10_000;
const PARTICIPANT_TTL_SECONDS = 30;
const FALLBACK_MIN_DIVISOR = 8;
const MAX_PARALLEL_CLAIMS = 16;
const LAYOUT_REFRESH_MS = 600_000;
const MAX_CLAIM_SLEEP_MS = 1000;

const KEY_PREFIX = 'mention_fanout';
const RATE_KEY = `${KEY_PREFIX}:rate`;
const CEILING_KEY = `${KEY_PREFIX}:node_ops`;
const CUT_KEY = `${KEY_PREFIX}:rate_cut`;
const GROW_KEY = `${KEY_PREFIX}:rate_grow`;
const PAUSE_KEY = `${KEY_PREFIX}:pause`;
const ALL_BUCKET_KEY = `${KEY_PREFIX}:bucket:all`;
const BULK_BUCKET_KEY = `${KEY_PREFIX}:bucket:bulk`;
const PARTICIPANTS_PREFIX = `${KEY_PREFIX}:participants`;

const RESPONSE_UNAVAILABLE = 0x1000;
const RESPONSE_OVERLOADED = 0x1001;
const RESPONSE_WRITE_TIMEOUT = 0x1100;
const RESPONSE_READ_TIMEOUT = 0x1200;
const OVERLOAD_ERROR_NAMES: ReadonlySet<string> = new Set([
	'BusyConnectionError',
	'NoHostAvailableError',
	'DriverError',
]);

let currentRate = DEFAULT_NODE_OPS_PER_SEC * START_SHARE;

const budgetWaitSeconds = registerHistogram(
	'fluxer_api_mention_fanout_budget_wait_seconds',
	'Time a mention fan-out waited for write budget',
	[0.01, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10, 30],
);
const budgetCuts = registerCounter(
	'fluxer_api_mention_fanout_bucket_cuts_total',
	'Times the mention fan-out rate was cut, by cause',
);
const budgetFallbacks = registerCounter(
	'fluxer_api_mention_fanout_bucket_fallback_total',
	'Budget takes that fell back to the local bucket because Valkey failed',
);
registerGauge(
	'fluxer_api_mention_fanout_bucket_rate',
	'Mention fan-out rate in replica operations per node per second',
	() => Math.round(currentRate),
);

export interface WindowHealth {
	latenciesMs: Array<number>;
	overloaded: boolean;
	timedOut: boolean;
	errors: number;
}

export function newWindowHealth(): WindowHealth {
	return {latenciesMs: [], overloaded: false, timedOut: false, errors: 0};
}

function nestedErrors(error: object): Array<unknown> {
	const nested: Array<unknown> = [];
	const {cause, innerErrors} = error as {cause?: unknown; innerErrors?: unknown};
	if (cause != null) nested.push(cause);
	if (innerErrors != null && typeof innerErrors === 'object') nested.push(...Object.values(innerErrors));
	return nested;
}

function classifyError(error: unknown, health: WindowHealth): void {
	health.errors++;
	const pending: Array<{value: unknown; depth: number}> = [{value: error, depth: 0}];
	let isKnown = false;
	while (pending.length > 0) {
		const {value, depth} = pending.pop()!;
		if (value == null || typeof value !== 'object' || depth > 4) continue;
		const {code, name} = value as {code?: unknown; name?: unknown};
		if (
			value instanceof ServiceUnavailableError ||
			code === RESPONSE_OVERLOADED ||
			code === RESPONSE_UNAVAILABLE ||
			(typeof name === 'string' && OVERLOAD_ERROR_NAMES.has(name))
		) {
			health.overloaded = true;
			isKnown = true;
		}
		if (code === RESPONSE_WRITE_TIMEOUT || code === RESPONSE_READ_TIMEOUT || name === 'OperationTimedOutError') {
			health.timedOut = true;
			isKnown = true;
		}
		for (const nested of nestedErrors(value)) pending.push({value: nested, depth: depth + 1});
	}
	if (!isKnown) health.timedOut = true;
}

export async function timed<T>(health: WindowHealth, run: () => Promise<T>): Promise<T> {
	const started = performance.now();
	try {
		return await run();
	} catch (error) {
		classifyError(error, health);
		throw error;
	} finally {
		health.latenciesMs.push(performance.now() - started);
	}
}

interface ClusterLayout {
	writeReplicasPerNode: number;
	readReplicasPerNode: number;
	degraded: boolean;
}

let replication: Record<string, number> | null = null;
let replicationReadAt = 0;
let replicationReading = false;

const REPLICATION_CQL = 'SELECT replication FROM system_schema.keyspaces WHERE keyspace_name = ?';

async function refreshReplication(): Promise<void> {
	const client = getClient();
	if (!client.keyspace) return;
	const result = await client.execute(REPLICATION_CQL, [client.keyspace], {prepare: true});
	const raw = (result.first()?.get('replication') ?? {}) as Record<string, string>;
	const factors: Record<string, number> = {};
	for (const [name, value] of Object.entries(raw)) {
		if (name === 'class') continue;
		const factor = Number.parseInt(value, 10);
		if (Number.isFinite(factor) && factor > 0) factors[name] = factor;
	}
	if (Object.keys(factors).length > 0) replication = factors;
}

function localDataCenter(): string | undefined {
	const {options} = getClient() as unknown as {options?: {localDataCenter?: string}};
	return options?.localDataCenter;
}

function clusterLayout(): ClusterLayout {
	if (hasDatabaseQueryExecutor()) return {writeReplicasPerNode: 1, readReplicasPerNode: 1, degraded: false};
	const hosts = getClient().hosts.values();
	const now = Date.now();
	if (!replicationReading && now - replicationReadAt > LAYOUT_REFRESH_MS) {
		replicationReading = true;
		replicationReadAt = now;
		refreshReplication()
			.catch((error: unknown) => Logger.warn({error}, 'Could not read the replication factor for mention fan-out'))
			.finally(() => {
				replicationReading = false;
			});
	}
	const nodes = Math.max(1, hosts.length);
	const localDc = localDataCenter();
	const localHosts = Math.max(1, hosts.filter((host) => localDc === undefined || host.datacenter === localDc).length);
	const factors = replication ?? {};
	const simple = factors.replication_factor;
	const totalReplicas =
		simple ?? (Object.values(factors).reduce((sum, factor) => sum + factor, 0) || Math.min(nodes, 3));
	const localReplicas = simple ?? (localDc !== undefined ? factors[localDc] : undefined) ?? totalReplicas;
	return {
		writeReplicasPerNode: Math.min(nodes, totalReplicas) / nodes,
		readReplicasPerNode: (Math.floor(Math.min(localHosts, localReplicas) / 2) + 1) / localHosts,
		degraded: hosts.some((host) => !host.isUp()),
	};
}

export function writeCost(count = 1): number {
	return count * clusterLayout().writeReplicasPerNode;
}

export function readCost(count = 1): number {
	return count * clusterLayout().readReplicasPerNode;
}

function percentile(values: ReadonlyArray<number>, share: number): number {
	if (values.length === 0) return 0;
	const sorted = [...values].sort((a, b) => a - b);
	return sorted[Math.min(sorted.length - 1, Math.floor(sorted.length * share))]!;
}

function laneBlocks(rate: number, lane: MentionFanoutLane): number {
	const allBlocks = Math.max(1, Math.floor((rate * WINDOW_MS) / 1000 / BLOCK_OPS));
	return lane === 'bulk' ? Math.max(1, Math.floor(allBlocks * BULK_SHARE)) : allBlocks;
}

function blockIntervalMs(rate: number, lane: MentionFanoutLane): number {
	return WINDOW_MS / laneBlocks(rate, lane);
}

function maxInFlightPerHost(): number {
	if (hasDatabaseQueryExecutor()) return 0;
	const state = getClient().getState();
	return Math.max(0, ...state.getConnectedHosts().map((host) => state.getInFlightQueries(host)));
}

export class MentionFanoutBudget {
	private readonly credit: Record<MentionFanoutLane, number> = {direct: 0, bulk: 0};
	private readonly turns: Record<MentionFanoutLane, Promise<void>> = {
		direct: Promise.resolve(),
		bulk: Promise.resolve(),
	};
	private rateReadAt = 0;
	private ceiling = DEFAULT_NODE_OPS_PER_SEC;
	private participants = FALLBACK_MIN_DIVISOR;
	private joinedBucket = -1;
	private pausedUntil = 0;
	private pauseReadAt = 0;
	private localAvailable = 0;
	private localRefilledAt = performance.now();

	constructor(private readonly kv: IKVProvider) {}

	async take(nodeOps: number, lane: MentionFanoutLane): Promise<void> {
		await this.claim(nodeOps, lane, Number.POSITIVE_INFINITY);
	}

	async tryTake(nodeOps: number, lane: MentionFanoutLane, maxWaitMs: number): Promise<boolean> {
		return this.claim(nodeOps, lane, performance.now() + maxWaitMs);
	}

	async report(health: WindowHealth): Promise<void> {
		try {
			if (health.overloaded) {
				await this.kv.setnx(PAUSE_KEY, '1', PAUSE_SECONDS);
				this.pausedUntil = Date.now() + PAUSE_SECONDS * 1000;
				await this.cut('overloaded');
				return;
			}
			const p99 = percentile(health.latenciesMs, 0.99);
			if (health.timedOut || p99 > HIGH_P99_MS) {
				await this.cut(health.timedOut ? 'timeout' : 'latency');
				return;
			}
			if (health.errors === 0 && p99 < LOW_P99_MS && maxInFlightPerHost() < MAX_IN_FLIGHT_PER_HOST) {
				await this.grow();
			}
		} catch (error) {
			Logger.warn({error}, 'Could not adjust the mention fan-out rate');
		}
	}

	private async claim(nodeOps: number, lane: MentionFanoutLane, deadline: number): Promise<boolean> {
		if (nodeOps <= 0) return true;
		const started = performance.now();
		const previous = this.turns[lane];
		let release: () => void = () => {};
		const mine = new Promise<void>((resolve) => {
			release = resolve;
		});
		this.turns[lane] = previous.then(() => mine);
		try {
			if (!(await this.waitTurn(previous, deadline))) return false;
			return await this.claimInTurn(nodeOps, lane, deadline, started);
		} finally {
			release();
		}
	}

	private async waitTurn(previous: Promise<void>, deadline: number): Promise<boolean> {
		if (!Number.isFinite(deadline)) {
			await previous;
			return true;
		}
		const timeout = new AbortController();
		const turned = await Promise.race([
			previous.then(() => true),
			sleep(Math.max(0, deadline - performance.now()), false, {signal: timeout.signal}).catch(() => false),
		]);
		timeout.abort();
		return turned;
	}

	private async claimInTurn(
		nodeOps: number,
		lane: MentionFanoutLane,
		deadline: number,
		started: number,
	): Promise<boolean> {
		while (this.credit[lane] < nodeOps) {
			if (performance.now() >= deadline) return false;
			await this.waitWhilePaused(deadline);
			const rate = await this.rate();
			const wanted = Math.min(MAX_PARALLEL_CLAIMS, Math.ceil((nodeOps - this.credit[lane]) / BLOCK_OPS));
			let retryAfterMs: number;
			try {
				const outcomes = await Promise.all(Array.from({length: wanted}, () => this.claimBlock(lane, rate)));
				const granted = outcomes.filter((outcome) => outcome === 0).length;
				this.credit[lane] += granted * BLOCK_OPS;
				const missing = Math.ceil((nodeOps - this.credit[lane]) / BLOCK_OPS);
				retryAfterMs =
					granted === wanted
						? 0
						: Math.min(
								MAX_CLAIM_SLEEP_MS,
								Math.max(1, ...outcomes.filter((ms) => ms > 0), missing * blockIntervalMs(rate, lane)),
							);
			} catch (error) {
				budgetFallbacks.inc();
				Logger.warn({error}, 'Mention fan-out budget fell back to the local bucket');
				await this.takeLocal(nodeOps - this.credit[lane], rate);
				this.credit[lane] = nodeOps;
				retryAfterMs = 0;
			}
			if (retryAfterMs > 0 && this.credit[lane] < nodeOps) {
				const remaining = deadline - performance.now();
				if (remaining <= 0) return false;
				await sleep(Math.min(retryAfterMs, remaining));
			}
		}
		this.credit[lane] -= nodeOps;
		budgetWaitSeconds.observe((performance.now() - started) / 1000);
		return true;
	}

	private async claimBlock(lane: MentionFanoutLane, rate: number): Promise<number> {
		const allBlocks = laneBlocks(rate, 'direct');
		if (lane === 'bulk') {
			const bulk = await this.kv.checkLeakyBucketLimit(BULK_BUCKET_KEY, laneBlocks(rate, 'bulk'), WINDOW_MS, 1);
			if (!bulk.allowed) return bulk.retryAfterMs;
		}
		const all = await this.kv.checkLeakyBucketLimit(ALL_BUCKET_KEY, allBlocks, WINDOW_MS, 1);
		return all.allowed ? 0 : all.retryAfterMs;
	}

	private async takeLocal(need: number, rate: number): Promise<void> {
		const perSecond = Math.max(1, Math.min(rate, this.ceiling * START_SHARE) / this.participants);
		const now = performance.now();
		this.localAvailable = Math.min(perSecond, this.localAvailable + ((now - this.localRefilledAt) * perSecond) / 1000);
		this.localRefilledAt = now;
		this.localAvailable -= need;
		if (this.localAvailable < 0) await sleep((-this.localAvailable * 1000) / perSecond);
	}

	private async waitWhilePaused(deadline: number): Promise<void> {
		const now = Date.now();
		if (now - this.pauseReadAt > PAUSE_REFRESH_MS) {
			this.pauseReadAt = now;
			try {
				const ttl = await this.kv.ttl(PAUSE_KEY);
				if (ttl > 0) this.pausedUntil = Math.max(this.pausedUntil, now + ttl * 1000);
			} catch {}
		}
		const wait = Math.min(this.pausedUntil - Date.now(), deadline - performance.now());
		if (wait > 0) await sleep(wait);
	}

	private maxRate(): number {
		return clusterLayout().degraded ? this.ceiling * DEGRADED_SHARE : this.ceiling;
	}

	private async rate(): Promise<number> {
		const now = Date.now();
		if (now - this.rateReadAt < RATE_REFRESH_MS) return currentRate;
		this.rateReadAt = now;
		const bucket = Math.floor(now / PARTICIPANT_BUCKET_MS);
		try {
			const [rawRate, rawCeiling, rawParticipants] = await this.kv.mget(
				RATE_KEY,
				CEILING_KEY,
				`${PARTICIPANTS_PREFIX}:${bucket - 1}`,
			);
			if (this.joinedBucket !== bucket) {
				this.joinedBucket = bucket;
				const key = `${PARTICIPANTS_PREFIX}:${bucket}`;
				if ((await this.kv.incr(key)) === 1) await this.kv.expire(key, PARTICIPANT_TTL_SECONDS);
			}
			const participants = Number(rawParticipants);
			if (Number.isFinite(participants) && participants > 0) {
				this.participants = Math.max(FALLBACK_MIN_DIVISOR, participants);
			}
			const ceiling = Number(rawCeiling);
			this.ceiling = Number.isFinite(ceiling) && ceiling > 0 ? ceiling : DEFAULT_NODE_OPS_PER_SEC;
			const stored = Number(rawRate);
			if (rawRate === null || !Number.isFinite(stored) || stored <= 0) {
				const start = this.ceiling * START_SHARE;
				await this.kv.setnx(RATE_KEY, String(start));
				currentRate = start;
			} else {
				currentRate = stored;
			}
		} catch (error) {
			Logger.warn({error}, 'Could not read the mention fan-out rate');
		}
		currentRate = Math.max(this.ceiling * FLOOR_SHARE, Math.min(this.maxRate(), currentRate));
		return currentRate;
	}

	private async cut(cause: 'overloaded' | 'timeout' | 'latency'): Promise<void> {
		if (!(await this.kv.setnx(CUT_KEY, '1', CUT_COOLDOWN_SECONDS))) return;
		const rate = await this.rate();
		currentRate = Math.max(this.ceiling * FLOOR_SHARE, rate / 2);
		await this.kv.set(RATE_KEY, String(currentRate));
		budgetCuts.inc(`cause="${cause}"`);
		Logger.warn({cause, rate: currentRate}, 'Cut the mention fan-out rate');
	}

	private async grow(): Promise<void> {
		const rate = await this.rate();
		if (rate >= this.maxRate()) return;
		if (!(await this.kv.setnx(GROW_KEY, '1', GROW_COOLDOWN_SECONDS))) return;
		currentRate = Math.min(this.maxRate(), rate + this.ceiling * GROW_SHARE);
		await this.kv.set(RATE_KEY, String(currentRate));
	}
}

let sharedBudget: MentionFanoutBudget | null = null;

export function mentionFanoutBudget(kv: IKVProvider): MentionFanoutBudget {
	sharedBudget ??= new MentionFanoutBudget(kv);
	return sharedBudget;
}
