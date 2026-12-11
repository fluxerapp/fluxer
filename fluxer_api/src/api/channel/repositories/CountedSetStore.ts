// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, MessageID, UserID} from '@app/api/BrandedTypes';
import {deleteOneOrMany, executeConditional, upsertOne} from '@app/api/database/CassandraQueryExecution';
import {Db, type DbOp, type PreparedQuery} from '@app/api/database/CassandraTypes';

const CUTOFF_LEAD_MS = 5_000;
const ROWS_WITHOUT_CREATED_AT = new Date(0);

export type CountedMessageKey = {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
};

export interface CountState {
	cutoff: Date;
	backfilled: boolean;
	base: Map<string, number> | null;
	removed: Set<string> | null;
	removed_version: number;
}

interface CountStatePatch {
	cutoff?: DbOp<Date>;
	backfilled?: DbOp<boolean>;
	base?: DbOp<Map<string, number>>;
	removed?: DbOp<Set<string>>;
	removed_version?: DbOp<number>;
}

export interface CountedSetFamily<Group> {
	readonly recountKeyPrefix: string;
	readState(message: CountedMessageKey): Promise<CountState | null>;
	implicitState(message: CountedMessageKey): CountState | null;
	createState(message: CountedMessageKey, cutoff: Date): PreparedQuery | null;
	patchState(message: CountedMessageKey, patch: CountStatePatch, expected: Partial<CountState>): PreparedQuery;
	readCounter(message: CountedMessageKey, cutoff: Date, group: Group): Promise<bigint | null>;
	incrementCounter(message: CountedMessageKey, cutoff: Date, group: Group, amount: bigint): PreparedQuery;
	deleteCounters(message: CountedMessageKey): PreparedQuery;
	deletionQueries(message: CountedMessageKey): Array<PreparedQuery>;
	groupKeyText(group: Group): string;
	removedKey(group: Group, userId: UserID, createdAt: Date): string;
	prepareWrite?(message: CountedMessageKey, group: Group): Promise<((createdAt: Date) => Promise<void>) | null>;
}

export interface CountedRow<Group> {
	group: Group;
	userId: UserID;
}

export class CountedSetStore<Group> {
	private readonly queuedRecountMarks = new Map<string, Promise<Date | null>>();
	private readonly runningRecountMarks = new Map<string, Promise<Date | null>>();

	constructor(private readonly family: CountedSetFamily<Group>) {}

	async readState(message: CountedMessageKey): Promise<CountState | null> {
		return (await this.family.readState(message)) ?? this.family.implicitState(message);
	}

	async countGroup(message: CountedMessageKey, groups: ReadonlyArray<Group>): Promise<number | null> {
		const state = await this.readState(message);
		if (!state?.backfilled) return null;
		let total = 0;
		for (const group of groups) {
			const delta = await this.family.readCounter(message, state.cutoff, group);
			total += (state.base?.get(this.family.groupKeyText(group)) ?? 0) + Number(delta ?? 0n);
		}
		return total;
	}

	async countGroups(message: CountedMessageKey, groups: ReadonlyArray<Group>): Promise<Map<Group, number> | null> {
		const state = await this.readState(message);
		if (!state?.backfilled) return null;
		const deltas = await Promise.all(groups.map((group) => this.family.readCounter(message, state.cutoff, group)));
		return new Map(
			groups.map((group, index) => [
				group,
				Math.max(0, (state.base?.get(this.family.groupKeyText(group)) ?? 0) + Number(deltas[index] ?? 0n)),
			]),
		);
	}

	async writeCounted(
		message: CountedMessageKey,
		row: CountedRow<Group>,
		insertRow: (createdAt: Date) => Promise<void>,
	): Promise<Date> {
		const createdAt = new Date();
		const state = await this.readState(message);
		const afterInsert = this.family.prepareWrite ? await this.family.prepareWrite(message, row.group) : null;
		await insertRow(createdAt);
		if (afterInsert) await afterInsert(createdAt);
		if (state && createdAt.getTime() >= state.cutoff.getTime()) {
			await upsertOne(this.family.incrementCounter(message, state.cutoff, row.group, 1n));
		}
		return createdAt;
	}

	async deleteCounted(
		message: CountedMessageKey,
		row: CountedRow<Group> & {createdAt: Date | null},
		deleteRow: () => Promise<void>,
	): Promise<void> {
		const createdAt = row.createdAt ?? ROWS_WITHOUT_CREATED_AT;
		for (;;) {
			const state = await this.readState(message);
			if (!state) {
				await deleteRow();
				return;
			}
			if (state.backfilled || createdAt.getTime() >= state.cutoff.getTime()) {
				await deleteRow();
				await upsertOne(this.family.incrementCounter(message, state.cutoff, row.group, -1n));
				return;
			}
			const removed = new Set(state.removed ?? []);
			removed.add(this.family.removedKey(row.group, row.userId, createdAt));
			const recorded = await executeConditional(
				this.family.patchState(
					message,
					{removed: Db.set(removed), removed_version: Db.set(state.removed_version + 1)},
					{cutoff: state.cutoff, backfilled: false, removed_version: state.removed_version},
				),
			);
			if (recorded) {
				await deleteRow();
				return;
			}
		}
	}

	private async restartCount(message: CountedMessageKey, keepPendingRestart: boolean): Promise<Date | null> {
		for (;;) {
			const stored = await this.family.readState(message);
			const state = stored ?? this.family.implicitState(message);
			if (!state) return null;
			if (keepPendingRestart && !state.backfilled && state.cutoff.getTime() > Date.now()) return state.cutoff;
			const cutoff = new Date(Math.max(Date.now() + CUTOFF_LEAD_MS, state.cutoff.getTime() + 1));
			const create = stored ? null : this.family.createState(message, cutoff);
			const restarted = await executeConditional(
				create ??
					this.family.patchState(
						message,
						{
							cutoff: Db.set(cutoff),
							backfilled: Db.set(false),
							base: Db.clear(),
							removed: Db.clear(),
							removed_version: Db.set(0),
						},
						{cutoff: state.cutoff},
					),
			);
			if (restarted) return cutoff;
		}
	}

	async recount(message: CountedMessageKey): Promise<void> {
		await this.restartCount(message, false);
	}

	markForRecount(message: CountedMessageKey): Promise<Date | null> {
		const key = `${message.channel_id}:${message.bucket}:${message.message_id}`;
		const queued = this.queuedRecountMarks.get(key);
		if (queued) return queued;
		const mark: Promise<Date | null> = (this.runningRecountMarks.get(key) ?? Promise.resolve(null))
			.catch(() => null)
			.then(async () => {
				this.queuedRecountMarks.delete(key);
				this.runningRecountMarks.set(key, mark);
				try {
					return await this.restartCount(message, true);
				} finally {
					if (this.runningRecountMarks.get(key) === mark) this.runningRecountMarks.delete(key);
				}
			});
		this.queuedRecountMarks.set(key, mark);
		return mark;
	}

	recountKey(message: CountedMessageKey): string {
		return `${this.family.recountKeyPrefix}:${message.message_id}`;
	}

	deletionQueries(message: CountedMessageKey): Array<PreparedQuery> {
		return this.family.deletionQueries(message);
	}

	async deleteCounters(messages: ReadonlyArray<CountedMessageKey>): Promise<void> {
		await Promise.all(messages.map((message) => deleteOneOrMany(this.family.deleteCounters(message))));
	}
}
