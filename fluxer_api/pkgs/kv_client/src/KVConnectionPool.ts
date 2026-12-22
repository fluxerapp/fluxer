// SPDX-License-Identifier: AGPL-3.0-or-later

import {Cluster, type default as Redis} from 'ioredis';

export type KVCommandClient = Redis | Cluster;

const STALLED_AFTER_MS = 20;

export interface KVConnectionStats {
	lane: string;
	index: number;
	ready: boolean;
	stalled: boolean;
	pending: number;
	oldestPendingMs: number;
}

interface KVPooledConnection {
	readonly client: KVCommandClient;
	readonly pending: Map<object, number>;
	timedOut: boolean;
}

export class KVConnectionPool {
	private readonly connections: ReadonlyArray<KVPooledConnection>;
	private readonly isTimeout: (error: unknown) => boolean;
	private next = 0;

	constructor(clients: ReadonlyArray<KVCommandClient>, isTimeout: (error: unknown) => boolean) {
		if (clients.length === 0) {
			throw new Error('KV connection pool needs at least one connection');
		}
		this.connections = clients.map((client) => ({client, pending: new Map(), timedOut: false}));
		this.isTimeout = isTimeout;
	}

	async run<T>(fn: (client: KVCommandClient) => Promise<T>): Promise<T> {
		const now = performance.now();
		const connection = this.pick(now);
		const call = {};
		connection.pending.set(call, now);
		try {
			return await fn(connection.client);
		} catch (error) {
			if (this.isTimeout(error)) {
				connection.timedOut = true;
			}
			throw error;
		} finally {
			connection.pending.delete(call);
		}
	}

	stats(lane: string): Array<KVConnectionStats> {
		const now = performance.now();
		return this.connections.map((connection, index) => ({
			lane,
			index,
			ready: connection.client.status === 'ready',
			stalled: isStalled(connection, now),
			pending: connection.pending.size,
			oldestPendingMs: oldestPendingMs(connection, now),
		}));
	}

	async close(): Promise<void> {
		await Promise.all(this.connections.map(async (connection) => closeConnection(connection.client)));
	}

	private pick(now: number): KVPooledConnection {
		const count = this.connections.length;
		const start = this.next;
		this.next = (start + 1) % count;
		let best = this.connections[start];
		for (let offset = 1; offset < count; offset++) {
			const candidate = this.connections[(start + offset) % count];
			if (isBetter(candidate, best, now)) {
				best = candidate;
			}
		}
		return best;
	}
}

function isBetter(candidate: KVPooledConnection, current: KVPooledConnection, now: number): boolean {
	const candidateReady = candidate.client.status === 'ready';
	if (candidateReady !== (current.client.status === 'ready')) {
		return candidateReady;
	}
	const candidateStalled = isStalled(candidate, now);
	if (candidateStalled !== isStalled(current, now)) {
		return !candidateStalled;
	}
	if (candidate.pending.size !== current.pending.size) {
		return candidate.pending.size < current.pending.size;
	}
	return oldestPendingMs(candidate, now) < oldestPendingMs(current, now);
}

function isStalled(connection: KVPooledConnection, now: number): boolean {
	if (connection.timedOut && awaitedReplies(connection.client) === 0) {
		connection.timedOut = false;
	}
	return connection.timedOut || oldestPendingMs(connection, now) > STALLED_AFTER_MS;
}

function awaitedReplies(client: KVCommandClient): number {
	if (!(client instanceof Cluster)) {
		return client.commandQueue.length;
	}
	return client.nodes().reduce((total, node) => total + node.commandQueue.length, 0);
}

function oldestPendingMs(connection: KVPooledConnection, now: number): number {
	for (const startedAt of connection.pending.values()) {
		return now - startedAt;
	}
	return 0;
}

async function closeConnection(client: KVCommandClient): Promise<void> {
	if (client.status === 'end') {
		return;
	}
	if (client.status !== 'ready') {
		client.disconnect(false);
		return;
	}
	try {
		await client.quit();
	} catch {
		client.disconnect(false);
	}
}
