// SPDX-License-Identifier: AGPL-3.0-or-later

import Authentication from '@app/features/auth/state/Authentication';
import {
	type CountedEntry,
	type CountedMap,
	type CountedRecord,
	type CountedSetEvent,
	type CountedSetFamily,
	emptyCountedMap,
	transitionCountedMap,
} from '@app/features/messaging/state/CountedSetStateMachine';
import {
	createReactionUsersSnapshot,
	type FetchStatus,
	getReactionUsersFetchStatus,
	type ReactionUsersMachineEvent,
	type ReactionUsersMachineSnapshot,
	transitionReactionUsersSnapshot,
} from '@app/features/messaging/state/ReactionUsersStateMachine';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import type {UserPartial} from '@fluxer/schema/src/domains/user/UserResponseSchemas';

export type {FetchStatus};

export interface CountedSetDescriptor<K, W> extends CountedSetFamily<K> {
	entryKey(messageId: string, item: K): string;
	toWire(record: CountedRecord<K>): W;
}

interface UsersEntry {
	snapshot: ReactionUsersMachineSnapshot;
}

interface MessageState<K, W> {
	map: CountedMap<K>;
	items: ReadonlyArray<W>;
	currentUserId: string | null;
	version: number;
}

type Listener = () => void;

const EMPTY_USERS: ReadonlyArray<User> = Object.freeze([]);
const MAX_TRACKED_REQUEST_KEYS = 512;

function isEmptyHydration<K>(event: CountedSetEvent<K>): boolean {
	return event.type === 'hydrate' && (event.entries == null || event.entries.length === 0);
}

function isMissingStateNoop<K>(event: CountedSetEvent<K>): boolean {
	switch (event.type) {
		case 'hydrate':
			return isEmptyHydration(event);
		case 'add':
			return false;
		case 'remove':
		case 'removeAll':
		case 'removeItem':
		case 'trackMembers':
			return true;
		case 'setMine':
			return event.items.length === 0;
	}
}

export class CountedSetManager<K, W> {
	private readonly emptyItems: ReadonlyArray<W> = Object.freeze([]);
	private messageStates: Map<string, MessageState<K, W>> = new Map();
	private usersEntries: Map<string, UsersEntry> = new Map();
	private keysByMessage: Map<string, Set<string>> = new Map();
	private retiredRequests: Map<string, number> = new Map();
	private inFlightRequests: Map<string, Set<number>> = new Map();
	private messageListeners: Map<string, Set<Listener>> = new Map();
	private itemListeners: Map<string, Set<Listener>> = new Map();
	private transactionDepth = 0;
	private pendingMessages = new Set<string>();
	private pendingItems = new Set<string>();

	constructor(private readonly descriptor: CountedSetDescriptor<K, W>) {}

	getItems(messageId: string): ReadonlyArray<W> {
		return this.messageStates.get(messageId)?.items ?? this.emptyItems;
	}

	getVersion(messageId: string): number {
		return this.messageStates.get(messageId)?.version ?? 0;
	}

	hydrate(messageId: string, entries: ReadonlyArray<CountedEntry<K>> | null | undefined): void {
		this.commitEvent(messageId, {type: 'hydrate', entries, currentUserId: Authentication.currentUserId});
	}

	handleAdd(
		messageId: string,
		userId: string | null,
		item: K,
		isCurrentUser = userId !== null && Authentication.currentUserId === userId,
	): void {
		this.commitEvent(messageId, {type: 'add', item, userId, isCurrentUser});
		if (userId === null) return;
		const user = Users.getUser(userId);
		if (user) {
			this.commitUsersEvent(this.entryKey(messageId, item), this.getOrCreateUsersEntry(messageId, item), {
				type: 'user.add',
				user,
			});
		}
	}

	handleRemove(
		messageId: string,
		userId: string | null,
		item: K,
		isCurrentUser = userId !== null && Authentication.currentUserId === userId,
	): void {
		this.commitEvent(messageId, {type: 'remove', item, userId, isCurrentUser});
		if (userId === null) return;
		const entry = this.getUsersEntry(messageId, item);
		if (entry) this.commitUsersEvent(this.entryKey(messageId, item), entry, {type: 'user.remove', userId});
	}

	setMine(messageId: string, items: ReadonlyArray<K>): void {
		this.commitEvent(messageId, {type: 'setMine', items});
	}

	handleRemoveAll(messageId: string): void {
		this.commitEvent(messageId, {type: 'removeAll'});
		this.pruneAllUsersEntries(messageId);
	}

	handleRemoveItem(messageId: string, item: K): void {
		this.commitEvent(messageId, {type: 'removeItem', item});
		const key = this.entryKey(messageId, item);
		if (!this.usersEntries.has(key) && !this.keysByMessage.get(messageId)?.has(key)) return;
		this.retireUsersEntry(key);
		const keys = this.keysByMessage.get(messageId);
		if (keys) {
			keys.delete(key);
			if (keys.size === 0) this.keysByMessage.delete(messageId);
		}
		this.queueItemNotify(key);
	}

	handleMessageDelete(messageId: string): void {
		this.pruneAllUsersEntries(messageId);
		if (!this.messageStates.delete(messageId)) return;
		this.queueMessageNotify(messageId);
	}

	handleGatewayReady(): void {
		const messageIds = Array.from(this.messageStates.keys());
		const itemKeys = Array.from(this.usersEntries.keys());
		for (const key of itemKeys) this.retireUsersEntry(key);
		this.messageStates.clear();
		this.usersEntries.clear();
		this.keysByMessage.clear();
		this.batch(() => {
			for (const messageId of messageIds) this.queueMessageNotify(messageId);
			for (const key of itemKeys) this.queueItemNotify(key);
		});
	}

	batch(run: () => void): void {
		this.transactionDepth += 1;
		try {
			run();
		} finally {
			this.transactionDepth -= 1;
			if (this.transactionDepth === 0) this.flushNotifications();
		}
	}

	getUsers(messageId: string, item: K): ReadonlyArray<User> {
		return this.getUsersEntry(messageId, item)?.snapshot.context.userSnapshot ?? EMPTY_USERS;
	}

	getFetchStatus(messageId: string, item: K): FetchStatus {
		const entry = this.getUsersEntry(messageId, item);
		return entry ? getReactionUsersFetchStatus(entry.snapshot) : 'idle';
	}

	getHasMore(messageId: string, item: K): boolean {
		return this.getUsersEntry(messageId, item)?.snapshot.context.hasMore ?? true;
	}

	getLastUserId(messageId: string, item: K): string | null {
		return this.getUsersEntry(messageId, item)?.snapshot.context.lastUserId ?? null;
	}

	getInitialFetchLimit(messageId: string, item: K): number {
		return this.getUsersEntry(messageId, item)?.snapshot.context.initialFetchLimit ?? 0;
	}

	getUsersVersion(messageId: string, item: K): number {
		return this.getUsersEntry(messageId, item)?.snapshot.context.version ?? 0;
	}

	handleFetchPending(messageId: string, item: K): number {
		const key = this.entryKey(messageId, item);
		const entry = this.getOrCreateUsersEntry(messageId, item);
		this.commitUsersEvent(key, entry, {type: 'fetch.pending'});
		const requestId = entry.snapshot.context.activeRequestId ?? entry.snapshot.context.requestSerial;
		this.trackInFlightRequest(key, requestId);
		return requestId;
	}

	handleFetchSuccess(
		mode: 'replace' | 'append',
		messageId: string,
		users: ReadonlyArray<UserPartial>,
		item: K,
		requestedLimit?: number,
		responseHasMore?: boolean,
		totalCount?: number,
		requestId?: number,
		nextAfter?: string | null,
	): void {
		const key = this.entryKey(messageId, item);
		const ignored = this.shouldIgnoreFetchResult(key, requestId);
		this.settleInFlightRequest(key, requestId);
		if (ignored) return;
		const entry = this.getOrCreateUsersEntry(messageId, item);
		Users.cacheUsers(users.slice());
		this.commitUsersEvent(key, entry, {
			type: 'fetch.success',
			mode,
			users,
			requestedLimit,
			responseHasMore,
			totalCount,
			requestId,
			nextAfter,
		});
		if (users.length > 0 && this.messageStates.has(messageId)) {
			this.commitEvent(messageId, {type: 'trackMembers', item, userIds: users.map((user) => user.id)});
		}
	}

	handleFetchError(messageId: string, item: K, requestId?: number): void {
		const key = this.entryKey(messageId, item);
		const ignored = this.shouldIgnoreFetchResult(key, requestId);
		this.settleInFlightRequest(key, requestId);
		if (ignored) return;
		this.commitUsersEvent(key, this.getOrCreateUsersEntry(messageId, item), {type: 'fetch.error', requestId});
	}

	subscribeMessage(messageId: string, listener: Listener): () => void {
		return this.subscribeTo(this.messageListeners, messageId, listener);
	}

	subscribeItem(messageId: string, item: K, listener: Listener): () => void {
		return this.subscribeTo(this.itemListeners, this.entryKey(messageId, item), listener);
	}

	private entryKey(messageId: string, item: K): string {
		return this.descriptor.entryKey(messageId, item);
	}

	private getUsersEntry(messageId: string, item: K): UsersEntry | undefined {
		return this.usersEntries.get(this.entryKey(messageId, item));
	}

	private commitEvent(messageId: string, event: CountedSetEvent<K>): void {
		const current = this.messageStates.get(messageId);
		if (!current && isMissingStateNoop(event)) {
			if (isEmptyHydration(event)) this.pruneAllUsersEntries(messageId);
			return;
		}
		const currentUserId = current?.currentUserId ?? Authentication.currentUserId;
		const nextMap = transitionCountedMap(current?.map ?? emptyCountedMap<K>(), this.descriptor, event, currentUserId);
		const nextCurrentUserId = event.type === 'hydrate' ? (event.currentUserId ?? currentUserId) : currentUserId;
		this.commitMap(messageId, nextMap, nextCurrentUserId);
	}

	private commitMap(messageId: string, nextMap: CountedMap<K>, currentUserId: string | null): void {
		const current = this.messageStates.get(messageId);
		if (current && current.map === nextMap) {
			if (current.currentUserId !== currentUserId) current.currentUserId = currentUserId;
			return;
		}
		if (nextMap.size === 0) {
			this.pruneAllUsersEntries(messageId);
			if (!current) return;
			this.messageStates.delete(messageId);
			this.queueMessageNotify(messageId);
			return;
		}
		this.pruneUsersEntries(messageId, nextMap);
		this.messageStates.set(messageId, {
			map: nextMap,
			items: this.toItems(nextMap),
			currentUserId,
			version: (current?.version ?? 0) + 1,
		});
		this.queueMessageNotify(messageId);
	}

	private toItems(map: CountedMap<K>): ReadonlyArray<W> {
		const out: Array<W> = [];
		for (const record of map.values()) {
			if (record.count > 0 || record.me) out.push(Object.freeze(this.descriptor.toWire(record)));
		}
		return out.length > 0 ? Object.freeze(out) : this.emptyItems;
	}

	private getOrCreateUsersEntry(messageId: string, item: K): UsersEntry {
		const key = this.entryKey(messageId, item);
		let entry = this.usersEntries.get(key);
		if (!entry) {
			entry = {snapshot: createReactionUsersSnapshot(this.retiredRequests.get(key) ?? 0)};
			this.usersEntries.set(key, entry);
			let keys = this.keysByMessage.get(messageId);
			if (!keys) {
				keys = new Set();
				this.keysByMessage.set(messageId, keys);
			}
			keys.add(key);
		}
		return entry;
	}

	private commitUsersEvent(key: string, entry: UsersEntry, event: ReactionUsersMachineEvent): void {
		const previousVersion = entry.snapshot.context.version;
		const nextSnapshot = transitionReactionUsersSnapshot(entry.snapshot, event);
		if (nextSnapshot === entry.snapshot || nextSnapshot.context.version === previousVersion) return;
		entry.snapshot = nextSnapshot;
		this.queueItemNotify(key);
	}

	private pruneUsersEntries(messageId: string, nextMap: CountedMap<K>): void {
		const keys = this.keysByMessage.get(messageId);
		if (!keys) return;
		const retainedKeys = new Set<string>();
		for (const record of nextMap.values()) retainedKeys.add(this.entryKey(messageId, record.item));
		for (const key of Array.from(keys)) {
			if (retainedKeys.has(key)) continue;
			keys.delete(key);
			this.retireUsersEntry(key);
			this.queueItemNotify(key);
		}
		if (keys.size === 0) this.keysByMessage.delete(messageId);
	}

	private pruneAllUsersEntries(messageId: string): void {
		const keys = this.keysByMessage.get(messageId);
		if (!keys) return;
		for (const key of keys) {
			this.retireUsersEntry(key);
			this.queueItemNotify(key);
		}
		this.keysByMessage.delete(messageId);
	}

	private retireUsersEntry(key: string, entry = this.usersEntries.get(key)): void {
		this.usersEntries.delete(key);
		if (!this.inFlightRequests.has(key)) {
			this.retiredRequests.delete(key);
			return;
		}
		const requestSerial = entry?.snapshot.context.requestSerial ?? 0;
		this.retiredRequests.set(key, Math.max(this.retiredRequests.get(key) ?? 0, requestSerial));
	}

	private trackInFlightRequest(key: string, requestId: number): void {
		const requestIds = this.inFlightRequests.get(key) ?? new Set<number>();
		requestIds.add(requestId);
		this.inFlightRequests.delete(key);
		this.inFlightRequests.set(key, requestIds);
		while (this.inFlightRequests.size > MAX_TRACKED_REQUEST_KEYS) {
			const oldest = this.inFlightRequests.keys().next();
			if (oldest.done) break;
			this.inFlightRequests.delete(oldest.value);
			this.retiredRequests.delete(oldest.value);
		}
	}

	private settleInFlightRequest(key: string, requestId?: number): void {
		if (requestId == null) return;
		const requestIds = this.inFlightRequests.get(key);
		if (!requestIds) return;
		requestIds.delete(requestId);
		if (requestIds.size > 0) return;
		this.inFlightRequests.delete(key);
		this.retiredRequests.delete(key);
	}

	private shouldIgnoreFetchResult(key: string, requestId?: number): boolean {
		const retiredRequestId = this.retiredRequests.get(key);
		return requestId != null && retiredRequestId != null && requestId <= retiredRequestId;
	}

	private subscribeTo(map: Map<string, Set<Listener>>, key: string, listener: Listener): () => void {
		let listeners = map.get(key);
		if (!listeners) {
			listeners = new Set();
			map.set(key, listeners);
		}
		listeners.add(listener);
		return () => {
			const current = map.get(key);
			if (!current) return;
			current.delete(listener);
			if (current.size === 0) map.delete(key);
		};
	}

	protected queueMessageNotify(messageId: string): void {
		this.pendingMessages.add(messageId);
		if (this.transactionDepth === 0) this.flushNotifications();
	}

	private queueItemNotify(key: string): void {
		this.pendingItems.add(key);
		if (this.transactionDepth === 0) this.flushNotifications();
	}

	private flushNotifications(): void {
		const messageIds = Array.from(this.pendingMessages);
		const itemKeys = Array.from(this.pendingItems);
		this.pendingMessages.clear();
		this.pendingItems.clear();
		for (const messageId of messageIds) {
			const listeners = this.messageListeners.get(messageId);
			if (listeners) for (const listener of Array.from(listeners)) listener();
		}
		for (const key of itemKeys) {
			const listeners = this.itemListeners.get(key);
			if (listeners) for (const listener of Array.from(listeners)) listener();
		}
	}
}
