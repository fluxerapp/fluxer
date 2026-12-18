// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {AccountScopedWork} from '@app/features/platform/state/AccountScopedWork';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {GuildRoleMemberCountsResponse} from '@fluxer/schema/src/domains/guild/GuildRoleSchemas';
import {makeAutoObservable, observable, runInAction} from 'mobx';

const REFETCH_AFTER_MS = 30_000;
const SERVER_CACHE_MS = 30_000;
const REFETCH_DEBOUNCE_MS = 1_000;
const logger = new Logger('RoleMemberCounts');

class RoleMemberCounts {
	private readonly counts = observable.map<string, ReadonlyMap<string, number>>();
	private readonly fetchedAt = new Map<string, number>();
	private readonly inFlight = new Map<string, Promise<void>>();
	private readonly failures = observable.set<string>();
	private readonly adjustments = new Map<string, Array<{roleId: string; delta: number; seq: number}>>();
	private readonly holdUntil = new Map<string, number>();
	private readonly staleSince = new Map<string, number>();
	private readonly watchers = new Map<string, number>();
	private readonly refetchTimers = new Map<string, ReturnType<typeof setTimeout>>();
	private sequence = 0;
	private generation = 0;

	constructor() {
		makeAutoObservable<
			this,
			| 'fetchedAt'
			| 'inFlight'
			| 'generation'
			| 'adjustments'
			| 'sequence'
			| 'holdUntil'
			| 'staleSince'
			| 'watchers'
			| 'refetchTimers'
		>(
			this,
			{
				fetchedAt: false,
				inFlight: false,
				generation: false,
				adjustments: false,
				sequence: false,
				holdUntil: false,
				staleSince: false,
				watchers: false,
				refetchTimers: false,
			},
			{autoBind: true},
		);
	}

	get(guildId: string): ReadonlyMap<string, number> | null {
		return this.counts.get(guildId) ?? null;
	}

	countFor(guildId: string, roleId: string): number | null {
		const counts = this.counts.get(guildId);
		return counts == null ? null : (counts.get(roleId) ?? 0);
	}

	watch(guildId: string): () => void {
		this.watchers.set(guildId, (this.watchers.get(guildId) ?? 0) + 1);
		if (this.staleSince.has(guildId)) this.scheduleRefetch(guildId);
		return () => {
			const left = (this.watchers.get(guildId) ?? 1) - 1;
			if (left > 0) {
				this.watchers.set(guildId, left);
				return;
			}
			this.watchers.delete(guildId);
			clearTimeout(this.refetchTimers.get(guildId));
			this.refetchTimers.delete(guildId);
		};
	}

	fetch(guildId: string): Promise<void> {
		const running = this.inFlight.get(guildId);
		if (running) return running;
		const fetchedAt = this.fetchedAt.get(guildId);
		if (fetchedAt !== undefined && !this.staleSince.has(guildId) && Date.now() - fetchedAt < REFETCH_AFTER_MS) {
			return Promise.resolve();
		}
		const holdUntil = this.holdUntil.get(guildId);
		if (holdUntil !== undefined && this.counts.has(guildId) && Date.now() < holdUntil) return Promise.resolve();
		const request: Promise<void> = this.load(guildId).finally(() => {
			if (this.inFlight.get(guildId) === request) this.inFlight.delete(guildId);
		});
		this.inFlight.set(guildId, request);
		return request;
	}

	hasFailed(guildId: string): boolean {
		return this.failures.has(guildId);
	}

	retry(guildId: string): Promise<void> {
		this.fetchedAt.delete(guildId);
		this.holdUntil.delete(guildId);
		return this.fetch(guildId);
	}

	reserve(): number {
		this.sequence += 1;
		return this.sequence;
	}

	adjust(guildId: string, roleId: string, delta: number, seq: number): void {
		const log = this.adjustments.get(guildId) ?? [];
		log.push({roleId, delta, seq});
		this.holdUntil.set(guildId, Date.now() + SERVER_CACHE_MS);
		this.adjustments.set(guildId, log);
		const current = this.counts.get(guildId);
		if (current == null) return;
		const next = new Map(current);
		next.set(roleId, Math.max(0, (current.get(roleId) ?? 0) + delta));
		this.counts.set(guildId, next);
	}

	invalidate(guildId: string): void {
		this.staleSince.set(guildId, Date.now());
		if (this.watchers.has(guildId)) this.scheduleRefetch(guildId);
	}

	handleGuildRoleDelete(guildId: string, roleId: string): void {
		const current = this.counts.get(guildId);
		if (current?.has(roleId)) {
			const next = new Map(current);
			next.delete(roleId);
			this.counts.set(guildId, next);
		}
		this.invalidate(guildId);
	}

	reset(): void {
		this.generation += 1;
		this.counts.clear();
		this.failures.clear();
		this.fetchedAt.clear();
		this.inFlight.clear();
		this.adjustments.clear();
		this.holdUntil.clear();
		this.staleSince.clear();
		for (const timer of this.refetchTimers.values()) clearTimeout(timer);
		this.refetchTimers.clear();
	}

	private scheduleRefetch(guildId: string): void {
		if (this.refetchTimers.has(guildId)) return;
		const now = Date.now();
		const due = Math.max(
			now + REFETCH_DEBOUNCE_MS,
			(this.fetchedAt.get(guildId) ?? 0) + SERVER_CACHE_MS,
			this.holdUntil.get(guildId) ?? 0,
		);
		const timer = setTimeout(() => {
			this.refetchTimers.delete(guildId);
			if (!this.watchers.has(guildId)) return;
			void this.fetch(guildId).then(() => {
				if (this.staleSince.has(guildId) && this.watchers.has(guildId) && !this.failures.has(guildId)) {
					this.scheduleRefetch(guildId);
				}
			});
		}, due - now);
		this.refetchTimers.set(guildId, timer);
	}

	private async load(guildId: string): Promise<void> {
		const generation = this.generation;
		const startedAt = this.sequence;
		const requestedAt = Date.now();
		try {
			const response = await http.get<GuildRoleMemberCountsResponse>(Endpoints.GUILD_ROLE_MEMBER_COUNTS(guildId));
			if (generation !== this.generation) return;
			runInAction(() => {
				const next = new Map(Object.entries(response.body));
				const later = (this.adjustments.get(guildId) ?? []).filter((entry) => entry.seq > startedAt);
				for (const entry of later) {
					next.set(entry.roleId, Math.max(0, (next.get(entry.roleId) ?? 0) + entry.delta));
				}
				this.adjustments.set(guildId, later);
				this.counts.set(guildId, next);
				this.fetchedAt.set(guildId, Date.now());
				this.failures.delete(guildId);
				if ((this.staleSince.get(guildId) ?? Number.NEGATIVE_INFINITY) <= requestedAt) this.staleSince.delete(guildId);
			});
		} catch (error) {
			logger.warn(`Failed to load role member counts for guild ${guildId}:`, error);
			if (generation === this.generation) runInAction(() => this.failures.add(guildId));
		}
	}
}

const roleMemberCounts = new RoleMemberCounts();

AccountScopedWork.registerCancellation(() => roleMemberCounts.reset());

export default roleMemberCounts;
