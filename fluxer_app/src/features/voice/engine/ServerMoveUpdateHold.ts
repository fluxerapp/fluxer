// SPDX-License-Identifier: AGPL-3.0-or-later

export interface ServerMoveUpdate {
	readonly channel_id?: string | null;
	readonly connection_id?: string | null;
}

export interface ServerMoveConnection {
	readonly connectionId: string | null;
	readonly channelId: string | null;
	readonly connected: boolean;
}

export interface ServerMoveTeardown {
	readonly connectionId: string;
	readonly guildId: string | null;
}

export type ServerMoveLanding<T> =
	| {readonly type: 'land'; readonly channelId: string; readonly held: T | null}
	| {readonly type: 'removed'};

export type ServerMoveFollow<T> =
	| {readonly type: 'none'}
	| {readonly type: 'wait'; readonly from: string | null}
	| {readonly type: 'stay'; readonly from: string}
	| {readonly type: 'prepare'; readonly from: string; readonly teardown: ServerMoveTeardown; readonly update: T}
	| {readonly type: 'teardown'; readonly from: string | null; readonly teardown: ServerMoveTeardown}
	| {readonly type: 'retarget'; readonly from: string};

export type ServerMoveOffer<T> =
	| {readonly type: 'pass'}
	| {readonly type: 'held'}
	| {readonly type: 'prepare'; readonly teardown: ServerMoveTeardown; readonly update: T};

export type ServerMoveRemoval = 'none' | 'kept' | 'teardown' | 'landing';

export type ServerMovePrepared = 'switch' | 'adopt' | 'stale';

type ServerMovePhase = 'waiting' | 'preparing' | 'tearingDown' | 'landing';

interface ServerMove<T> {
	readonly teardown: ServerMoveTeardown;
	readonly origin: string | null;
	channelId: string;
	phase: ServerMovePhase;
	removed: boolean;
	held: T | null;
	early: T | null;
	adopting: T | null;
	holdsLoss: boolean;
	cancelKeep: (() => void) | null;
	cancelHold: (() => void) | null;
}

export interface ServerMoveKeep<T> {
	readonly keepMs: number;
	readonly holdMs: number;
	readonly expired: (teardown: ServerMoveTeardown) => void;
	readonly holdLoss: () => void;
	readonly abandon: (update: T | null) => void;
	readonly supersede: (update: T) => void;
}

const NONE = {type: 'none'} as const;
const PASS = {type: 'pass'} as const;
const HELD = {type: 'held'} as const;

export class ServerMoveUpdateHold<T extends ServerMoveUpdate> {
	private current: ServerMove<T> | null = null;

	constructor(private readonly keep: ServerMoveKeep<T>) {}

	follow(
		channelId: string,
		connectionId: string,
		guildId: string | null,
		connection: ServerMoveConnection,
	): ServerMoveFollow<T> {
		const move = this.of(connectionId);
		if (move !== null && this.keepsOrigin(move)) return this.followKept(move, channelId);
		if (move?.phase === 'tearingDown') {
			if (move.channelId === channelId) return NONE;
			const from = move.channelId;
			this.aim(move, channelId);
			return {type: 'retarget', from};
		}
		if (move !== null && this.landing(move, connection)) {
			if (move.channelId === channelId) return NONE;
			const next = this.begin(channelId, guildId, connectionId, null, 'tearingDown', move.early);
			return {type: 'teardown', from: move.channelId, teardown: next.teardown};
		}
		if (connection.connected && connection.connectionId === connectionId && connection.channelId !== channelId) {
			const next = this.begin(channelId, guildId, connectionId, connection.channelId, 'waiting', null);
			this.armHold(next);
			this.enter(next, 'waiting');
			next.holdsLoss = true;
			this.keep.holdLoss();
			return {type: 'wait', from: connection.channelId};
		}
		return NONE;
	}

	tracks(connectionId: string | null | undefined): boolean {
		return connectionId != null && this.of(connectionId) !== null;
	}

	target(connectionId: string): string | null {
		return this.of(connectionId)?.channelId ?? null;
	}

	offer(update: T, connection: ServerMoveConnection): ServerMoveOffer<T> {
		const move = update.connection_id ? this.of(update.connection_id) : null;
		if (move === null || !update.channel_id) return PASS;
		if (this.keepsOrigin(move)) {
			if (update.channel_id === move.origin) return PASS;
			if (update.channel_id !== move.channelId) {
				move.early = update;
				return HELD;
			}
			this.supersedePreparation(move);
			move.held = update;
			this.enter(move, 'preparing');
			return {type: 'prepare', teardown: move.teardown, update};
		}
		if (move.phase === 'tearingDown') {
			if (update.channel_id === move.channelId) move.held = update;
			else move.early = update;
			return HELD;
		}
		if (update.channel_id === move.channelId || !this.landing(move, connection)) return PASS;
		move.early = update;
		return HELD;
	}

	prepared(teardown: ServerMoveTeardown, update: T): ServerMovePrepared {
		const move = this.current;
		if (move === null || move.teardown !== teardown) return 'stale';
		if (move.adopting === update) return 'adopt';
		if (move.phase !== 'preparing' || move.held !== update) return 'stale';
		this.tearDown(move);
		return 'switch';
	}

	finish(teardown: ServerMoveTeardown): ServerMoveLanding<T> | null {
		const move = this.current;
		if (move === null || move.teardown !== teardown || move.phase !== 'tearingDown') return null;
		if (move.removed) {
			this.current = null;
			return {type: 'removed'};
		}
		const landing = {type: 'land' as const, channelId: move.channelId, held: move.held};
		move.phase = 'landing';
		move.held = null;
		move.early = null;
		return landing;
	}

	landed(channelId: string, connectionId: string | null): void {
		const move = connectionId === null ? null : this.of(connectionId);
		if (move !== null && move.phase === 'landing' && move.channelId === channelId) this.current = null;
	}

	remove(connectionId: string): ServerMoveRemoval {
		const move = this.of(connectionId);
		if (move === null) return 'none';
		if (move.phase === 'tearingDown') {
			move.removed = true;
			return 'teardown';
		}
		const removal = this.keepsOrigin(move) ? 'kept' : 'landing';
		this.end(move);
		return removal;
	}

	clear(): void {
		if (this.current !== null) this.end(this.current);
	}

	private followKept(move: ServerMove<T>, channelId: string): ServerMoveFollow<T> {
		if (move.channelId === channelId) return NONE;
		const from = move.channelId;
		if (channelId === move.origin) {
			this.end(move);
			return {type: 'stay', from};
		}
		this.supersedePreparation(move);
		this.aim(move, channelId);
		if (move.held === null) {
			this.enter(move, 'waiting');
			return {type: 'retarget', from};
		}
		this.enter(move, 'preparing');
		return {type: 'prepare', from, teardown: move.teardown, update: move.held};
	}

	private keepsOrigin(move: ServerMove<T>): boolean {
		return move.phase === 'waiting' || move.phase === 'preparing';
	}

	private of(connectionId: string): ServerMove<T> | null {
		const move = this.current;
		return move !== null && !move.removed && move.teardown.connectionId === connectionId ? move : null;
	}

	private begin(
		channelId: string,
		guildId: string | null,
		connectionId: string,
		origin: string | null,
		phase: ServerMovePhase,
		early: T | null,
	): ServerMove<T> {
		if (this.current !== null) this.end(this.current);
		const move: ServerMove<T> = {
			teardown: {connectionId, guildId},
			origin,
			channelId,
			phase,
			removed: false,
			held: null,
			early,
			adopting: null,
			holdsLoss: false,
			cancelKeep: null,
			cancelHold: null,
		};
		this.aim(move, channelId);
		this.current = move;
		return move;
	}

	private tearDown(move: ServerMove<T>): ServerMoveTeardown {
		this.disarmKeep(move);
		this.disarmHold(move);
		move.phase = 'tearingDown';
		return move.teardown;
	}

	private end(move: ServerMove<T>): void {
		this.disarmKeep(move);
		this.disarmHold(move);
		this.abandonPreparation(move);
		if (this.current === move) this.current = null;
	}

	private abandonPreparation(move: ServerMove<T>): void {
		if (move.phase === 'preparing') {
			move.phase = 'waiting';
			move.holdsLoss = false;
			this.keep.abandon(move.held);
			return;
		}
		if (move.phase !== 'waiting' || !move.holdsLoss) return;
		move.holdsLoss = false;
		this.keep.abandon(null);
	}

	private supersedePreparation(move: ServerMove<T>): void {
		if (move.phase !== 'preparing') return;
		move.phase = 'waiting';
		move.holdsLoss = true;
		if (move.held !== null) this.keep.supersede(move.held);
	}

	private enter(move: ServerMove<T>, phase: 'waiting' | 'preparing'): void {
		move.phase = phase;
		this.disarmKeep(move);
		if (phase === 'preparing') return;
		const timeout = setTimeout(() => {
			move.cancelKeep = null;
			if (move.phase === 'waiting') this.expire(move);
		}, this.keep.keepMs);
		move.cancelKeep = () => clearTimeout(timeout);
	}

	private armHold(move: ServerMove<T>): void {
		const timeout = setTimeout(() => {
			move.cancelHold = null;
			this.expire(move);
		}, this.keep.holdMs);
		move.cancelHold = () => clearTimeout(timeout);
	}

	private expire(move: ServerMove<T>): void {
		if (this.current !== move || !this.keepsOrigin(move)) return;
		move.adopting = move.phase === 'preparing' ? move.held : null;
		move.holdsLoss = false;
		this.keep.expired(this.tearDown(move));
	}

	private disarmKeep(move: ServerMove<T>): void {
		move.cancelKeep?.();
		move.cancelKeep = null;
	}

	private disarmHold(move: ServerMove<T>): void {
		move.cancelHold?.();
		move.cancelHold = null;
	}

	private aim(move: ServerMove<T>, channelId: string): void {
		move.channelId = channelId;
		move.adopting = null;
		move.held = move.early?.channel_id === channelId ? move.early : null;
		move.early = null;
	}

	private landing(move: ServerMove<T>, connection: ServerMoveConnection): boolean {
		return move.phase === 'landing' && !connection.connected && connection.channelId === move.channelId;
	}
}
