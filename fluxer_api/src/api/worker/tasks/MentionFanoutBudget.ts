// SPDX-License-Identifier: AGPL-3.0-or-later

import {setTimeout as sleep} from 'node:timers/promises';
import {hasDatabaseQueryExecutor} from '@app/api/database/CassandraQueryExecution';
import {Logger} from '@app/api/Logger';
import {registerCounter, registerGauge, registerHistogram} from '@fluxer/hono/src/middleware/Metrics';
import {getClient} from '@pkgs/cassandra/src/Client';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export type MentionFanoutLane = 'direct' | 'bulk';

const SLOT_MS = 250;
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
const SLOT_KEY_TTL_SECONDS = 10;
const LOCAL_FALLBACK_DIVISOR = 8;
const LAYOUT_REFRESH_MS = 600_000;

const KEY_PREFIX = 'mention_fanout';
const RATE_KEY = `${KEY_PREFIX}:rate`;
const CEILING_KEY = `${KEY_PREFIX}:node_ops`;
const CUT_KEY = `${KEY_PREFIX}:rate_cut`;
const GROW_KEY = `${KEY_PREFIX}:rate_grow`;
const PAUSE_KEY = `${KEY_PREFIX}:pause`;

let currentRate = DEFAULT_NODE_OPS_PER_SEC * START_SHARE;

const budgetWaitSeconds = registerHistogram(
	'mention_fanout_budget_wait_seconds',
	'Time a mention fan-out waited for write budget',
	[0.01, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10, 30],
);
const budgetCuts = registerCounter(
	'mention_fanout_bucket_cuts_total',
	'Times the mention fan-out rate was cut, by cause',
);
const budgetFallbacks = registerCounter(
	'mention_fanout_bucket_fallback_total',
	'Budget takes that fell back to the local bucket because Valkey failed',
);
registerGauge('mention_fanout_bucket_rate', 'Mention fan-out rate in replica operations per node per second', () =>
	Math.round(currentRate),
);

interface ClusterLayout {
	nodes: number;
	replicas: number;
	degraded: boolean;
}

export interface WindowHealth {
	latenciesMs: ReadonlyArray<number>;
	overloaded: boolean;
	timedOut: boolean;
}

let replicationFactor: number | null = null;
let replicationReadAt = 0;
let replicationReading = false;

const REPLICATION_CQL = 'SELECT replication FROM system_schema.keyspaces WHERE keyspace_name = ?';

async function refreshReplicationFactor(): Promise<void> {
	const client = getClient();
	if (!client.keyspace) return;
	const result = await client.execute(REPLICATION_CQL, [client.keyspace], {prepare: true});
	const replication = (result.first()?.get('replication') ?? {}) as Record<string, string>;
	const factors = Object.entries(replication)
		.filter(([name]) => name !== 'class')
		.map(([, value]) => Number.parseInt(value, 10))
		.filter((value) => Number.isFinite(value) && value > 0);
	if (factors.length > 0) replicationFactor = Math.max(...factors);
}

function clusterLayout(): ClusterLayout {
	if (hasDatabaseQueryExecutor()) return {nodes: 1, replicas: 1, degraded: false};
	const hosts = getClient().hosts.values();
	const nodes = Math.max(1, hosts.length);
	const now = Date.now();
	if (!replicationReading && now - replicationReadAt > LAYOUT_REFRESH_MS) {
		replicationReading = true;
		replicationReadAt = now;
		refreshReplicationFactor()
			.catch((error: unknown) => Logger.warn({error}, 'Could not read the replication factor for mention fan-out'))
			.finally(() => {
				replicationReading = false;
			});
	}
	return {
		nodes,
		replicas: Math.min(nodes, replicationFactor ?? nodes),
		degraded: hosts.some((host) => !host.isUp()),
	};
}

export function writeCost(count = 1): number {
	const {nodes, replicas} = clusterLayout();
	return (count * replicas) / nodes;
}

export function readCost(count = 1): number {
	const {nodes, replicas} = clusterLayout();
	return (count * (Math.floor(replicas / 2) + 1)) / nodes;
}

function percentile(values: ReadonlyArray<number>, share: number): number {
	if (values.length === 0) return 0;
	const sorted = [...values].sort((a, b) => a - b);
	return sorted[Math.min(sorted.length - 1, Math.floor(sorted.length * share))]!;
}

function maxInFlightPerHost(): number {
	if (hasDatabaseQueryExecutor()) return 0;
	const state = getClient().getState();
	return Math.max(0, ...state.getConnectedHosts().map((host) => state.getInFlightQueries(host)));
}

export class MentionFanoutBudget {
	private readonly credit: Record<MentionFanoutLane, number> = {direct: 0, bulk: 0};
	private rateReadAt = 0;
	private ceiling = DEFAULT_NODE_OPS_PER_SEC;
	private pausedUntil = 0;
	private pauseReadAt = 0;
	private localAvailable = 0;
	private localRefilledAt = performance.now();

	constructor(private readonly kv: IKVProvider) {}

	async take(nodeOps: number, lane: MentionFanoutLane): Promise<void> {
		if (nodeOps <= 0) return;
		const started = performance.now();
		let need = nodeOps - this.credit[lane];
		while (need > 0) {
			await this.waitWhilePaused();
			const rate = await this.rate();
			const slotCapacity = Math.max(1, Math.floor((rate * SLOT_MS) / 1000 / BLOCK_OPS));
			const limit = lane === 'bulk' ? Math.max(1, Math.floor(slotCapacity * BULK_SHARE)) : slotCapacity;
			const slot = Math.floor(Date.now() / SLOT_MS);
			const wanted = Math.min(Math.ceil(need / BLOCK_OPS), limit);
			let granted: number;
			try {
				granted = await this.claimBlocks(slot, wanted, limit);
			} catch (error) {
				budgetFallbacks.inc();
				Logger.warn({error}, 'Mention fan-out budget fell back to the local bucket');
				await this.takeLocal(need, rate);
				granted = Math.ceil(need / BLOCK_OPS);
			}
			this.credit[lane] += granted * BLOCK_OPS;
			need -= granted * BLOCK_OPS;
			if (need > 0 && granted < wanted) {
				await sleep(Math.max(1, (slot + 1) * SLOT_MS - Date.now()));
			}
		}
		this.credit[lane] -= nodeOps;
		budgetWaitSeconds.observe((performance.now() - started) / 1000);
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
			if (p99 < LOW_P99_MS && maxInFlightPerHost() < MAX_IN_FLIGHT_PER_HOST) {
				await this.grow();
			}
		} catch (error) {
			Logger.warn({error}, 'Could not adjust the mention fan-out rate');
		}
	}

	private async claimBlocks(slot: number, wanted: number, limit: number): Promise<number> {
		const key = `${KEY_PREFIX}:slot:${slot}`;
		const counts = await Promise.all(Array.from({length: wanted}, () => this.kv.incr(key)));
		if (counts.includes(1)) await this.kv.expire(key, SLOT_KEY_TTL_SECONDS);
		return counts.filter((count) => count <= limit).length;
	}

	private async takeLocal(need: number, rate: number): Promise<void> {
		const perSecond = Math.max(1, rate / LOCAL_FALLBACK_DIVISOR);
		const now = performance.now();
		this.localAvailable = Math.min(perSecond, this.localAvailable + ((now - this.localRefilledAt) * perSecond) / 1000);
		this.localRefilledAt = now;
		this.localAvailable -= need;
		if (this.localAvailable < 0) await sleep((-this.localAvailable * 1000) / perSecond);
	}

	private async waitWhilePaused(): Promise<void> {
		const now = Date.now();
		if (now - this.pauseReadAt > PAUSE_REFRESH_MS) {
			this.pauseReadAt = now;
			try {
				const ttl = await this.kv.ttl(PAUSE_KEY);
				if (ttl > 0) this.pausedUntil = Math.max(this.pausedUntil, now + ttl * 1000);
			} catch {}
		}
		if (this.pausedUntil > now) await sleep(this.pausedUntil - now);
	}

	private maxRate(): number {
		return clusterLayout().degraded ? this.ceiling * DEGRADED_SHARE : this.ceiling;
	}

	private async rate(): Promise<number> {
		const now = Date.now();
		if (now - this.rateReadAt < RATE_REFRESH_MS) return currentRate;
		this.rateReadAt = now;
		try {
			const [rawRate, rawCeiling] = await this.kv.mget(RATE_KEY, CEILING_KEY);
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
