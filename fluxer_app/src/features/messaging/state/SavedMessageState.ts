// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import FavoritesRollout from '@app/features/favorites/state/FavoritesRollout';
import type {Message as WireMessage} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {makeAutoObservable} from 'mobx';

const STALE_AFTER_MS = 10 * 60 * 1000;

interface SavedEntry {
	saved: boolean;
	asOf: number;
	writtenAt: number;
	channelId: string | null;
}

class SavedMessageState {
	private entries = new Map<string, SavedEntry>();
	private seq = 0;
	private floor = 0;
	private resumedAt = 0;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	get readQuery(): {with_saved?: true} {
		return FavoritesRollout.enabled ? {with_saved: true} : {};
	}

	get(messageId: string): boolean | undefined {
		return this.entries.get(messageId)?.saved;
	}

	needsRefresh(messageId: string): boolean {
		const entry = this.entries.get(messageId);
		if (entry === undefined) return true;
		return entry.asOf < this.resumedAt || Date.now() - entry.writtenAt > STALE_AFTER_MS;
	}

	beginRead(): number {
		return ++this.seq;
	}

	takeMessages(asOf: number, messages: ReadonlyArray<WireMessage>): Array<WireMessage> {
		return messages.map((message) => this.takeMessage(asOf, message));
	}

	takeMessage(asOf: number, message: WireMessage): WireMessage {
		const {saved, ...rest} = message;
		if (saved !== undefined) this.write(message.id, message.channel_id, saved, asOf);
		if (rest.referenced_message == null) return rest;
		return {...rest, referenced_message: this.takeMessage(asOf, rest.referenced_message)};
	}

	handleEvent(messageId: string, channelId: string | null, saved: boolean): void {
		this.write(messageId, channelId, saved, ++this.seq);
	}

	setOptimistic(messageId: string, channelId: string | null, saved: boolean): number {
		const asOf = ++this.seq;
		this.write(messageId, channelId, saved, asOf);
		return asOf;
	}

	rollback(messageId: string, saved: boolean, optimisticAsOf: number): void {
		const entry = this.entries.get(messageId);
		if (entry?.asOf !== optimisticAsOf) return;
		this.write(messageId, entry.channelId, saved, ++this.seq);
	}

	handleOwnMessageCreate(messageId: string, channelId: string): void {
		if (this.entries.has(messageId)) return;
		this.write(messageId, channelId, false, ++this.seq);
	}

	handleMessagesDelete(messageIds: ReadonlyArray<string>): void {
		for (const messageId of messageIds) this.entries.delete(messageId);
	}

	handleChannelsDelete(channelIds: ReadonlyArray<string>): void {
		const gone = new Set(channelIds);
		for (const [messageId, entry] of this.entries) {
			if (entry.channelId !== null && gone.has(entry.channelId)) this.entries.delete(messageId);
		}
	}

	handleGatewayReady(): void {
		this.floor = ++this.seq;
		this.entries.clear();
	}

	handleConnectionResumed(): void {
		this.resumedAt = ++this.seq;
	}

	private write(messageId: string, channelId: string | null, saved: boolean, asOf: number): void {
		if (asOf <= this.floor) return;
		const current = this.entries.get(messageId);
		if (current !== undefined && current.asOf >= asOf) return;
		this.entries.set(messageId, {saved, asOf, writtenAt: Date.now(), channelId: current?.channelId ?? channelId});
	}
}

const savedMessageState = new SavedMessageState();
ResettableStates.register(savedMessageState, savedMessageState.handleGatewayReady);
export default savedMessageState;
