// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, MessageID, SavedMessageItemID, UserID} from '@app/api/BrandedTypes';
import type {ChannelService} from '@app/api/channel/services/ChannelService';
import type {SavedMessageRow} from '@app/api/database/types/UserTypes';
import {Logger} from '@app/api/Logger';
import {getChannelRepository, getUserRepository} from '@app/api/middleware/ServiceSingletons';
import type {Channel} from '@app/api/models/Channel';
import type {Message} from '@app/api/models/Message';
import type {User} from '@app/api/models/User';
import {enqueueSavedMessageIndex} from '@app/api/saved_messages/SavedMessageJobs';
import {
	isAgeRestrictedChannel,
	type SavedMessageService,
	SYSTEM_VIEWER_FOR,
} from '@app/api/saved_messages/SavedMessageService';
import {encodeSnapshot} from '@app/api/saved_messages/SavedMessageSnapshot';
import {backfillItemId, SavedMessageStore} from '@app/api/saved_messages/SavedMessageStore';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {AccessDeniedError} from '@fluxer/errors/src/domains/core/AccessDeniedError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {NsfwContentAgeRestrictedError} from '@fluxer/errors/src/domains/moderation/NsfwContentAgeRestrictedError';
import type {MessageResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

export interface BackfillCounts {
	users: number;
	rows: number;
	skipped: number;
	withCopy: number;
	withoutCopy: number;
	removed: number;
	retry: number;
	snapshotBytes: Array<number>;
}

function emptyBackfillCounts(): BackfillCounts {
	return {users: 0, rows: 0, skipped: 0, withCopy: 0, withoutCopy: 0, removed: 0, retry: 0, snapshotBytes: []};
}

type ChannelRead =
	| {
			kind: 'readable';
			channel: Channel;
			messages: Map<string, Message>;
			guildName: string | null;
			ageRestricted: boolean;
	  }
	| {kind: 'lost'; channel: Channel}
	| {kind: 'gone'}
	| {kind: 'retry'};

function isAccessError(error: unknown): boolean {
	return (
		error instanceof MissingPermissionsError ||
		error instanceof UnknownChannelError ||
		error instanceof UnknownGuildError ||
		error instanceof AccessDeniedError ||
		error instanceof NsfwContentAgeRestrictedError
	);
}

async function readChannel(
	channelService: ChannelService,
	userId: UserID,
	channelId: ChannelID,
	messageIds: Array<MessageID>,
): Promise<ChannelRead> {
	const viewer = SYSTEM_VIEWER_FOR(userId);
	try {
		const auth = await channelService.channelData.auth.getChannelAuthenticated({userId, channelId, viewer});
		const messages = await channelService.messages.retrieval.getMessagesByIds({userId, viewer, channelId, messageIds});
		return {
			kind: 'readable',
			channel: auth.channel,
			messages,
			guildName: auth.guild?.name ?? null,
			ageRestricted: await isAgeRestrictedChannel(auth),
		};
	} catch (error) {
		if (!isAccessError(error)) {
			Logger.warn({error, userId: userId.toString()}, 'Bookmark backfill could not read a channel');
			return {kind: 'retry'};
		}
		const channel = await getChannelRepository().channelData.findUnique(channelId);
		return channel ? {kind: 'lost', channel} : {kind: 'gone'};
	}
}

function userIsGone(user: User | null): boolean {
	return user === null || user.pendingDeletionAt !== null || (user.flags & UserFlags.DELETED) !== 0n;
}

export async function backfillSavedMessagesForUser(
	service: SavedMessageService,
	userId: UserID,
	options: {dryRun: boolean},
	counts: BackfillCounts = emptyBackfillCounts(),
): Promise<BackfillCounts> {
	const user = await getUserRepository().findUnique(userId);
	if (userIsGone(user)) return counts;
	counts.users++;
	const pending: Array<SavedMessageRow> = [];
	for await (const rows of SavedMessageStore.walkIndex(userId)) {
		for (const row of rows) {
			counts.rows++;
			if (row.item_id && (await SavedMessageStore.getItem(userId, row.item_id))) {
				counts.skipped++;
				continue;
			}
			pending.push(row);
		}
	}
	const byChannel = new Map<string, Array<SavedMessageRow>>();
	for (const row of pending) {
		const key = row.channel_id.toString();
		byChannel.set(key, [...(byChannel.get(key) ?? []), row]);
	}
	const written: Array<SavedMessageItemID> = [];
	for (const rows of byChannel.values()) {
		const channelId = rows[0]!.channel_id;
		const read = await readChannel(
			service.channelService,
			userId,
			channelId,
			rows.map((row) => row.message_id),
		);
		if (read.kind === 'retry') {
			counts.retry += rows.length;
			continue;
		}
		let responses = new Map<string, MessageResponse>();
		if (read.kind === 'readable' && read.messages.size > 0) {
			responses = (await service.buildResponses(userId, SYSTEM_VIEWER_FOR(userId), [...read.messages.values()])).masked;
		}
		for (const row of rows) {
			try {
				const outcome = await backfillRow(service, user!, row, read, responses, options.dryRun, counts);
				if (outcome) written.push(outcome);
			} catch (error) {
				counts.retry++;
				Logger.warn({error, userId: userId.toString()}, 'Bookmark backfill skipped a row');
			}
		}
	}
	if (!options.dryRun) enqueueSavedMessageIndex(userId, written);
	return counts;
}

async function backfillRow(
	service: SavedMessageService,
	user: User,
	row: SavedMessageRow,
	read: ChannelRead,
	responses: Map<string, MessageResponse>,
	dryRun: boolean,
	counts: BackfillCounts,
): Promise<SavedMessageItemID | null> {
	const raw =
		read.kind === 'gone' ? null : await getChannelRepository().messages.getMessage(row.channel_id, row.message_id);
	if (read.kind === 'gone' || raw === null) {
		counts.removed++;
		if (!dryRun) {
			const observed = await SavedMessageStore.readIndex(user.id, row.message_id);
			if (observed && observed.row.item_id == null) {
				await SavedMessageStore.deleteIndex(user.id, row.message_id, observed);
			}
		}
		return null;
	}
	if (read.kind === 'retry') return null;
	const itemId = backfillItemId(user.id, row.message_id, row.saved_at);
	const live = read.kind === 'readable' ? read.messages.get(row.message_id.toString()) : undefined;
	const response = live ? responses.get(live.id.toString()) : undefined;
	const snapshot =
		read.kind === 'readable' && live && response
			? await service.takeSnapshot({
					userId: user.id,
					viewer: SYSTEM_VIEWER_FOR(user.id),
					channel: read.channel,
					message: live,
					response,
					source: 'backfill',
					ageRestricted: read.ageRestricted,
					guildName: read.guildName,
				})
			: null;
	if (snapshot) {
		counts.withCopy++;
		counts.snapshotBytes.push(Buffer.byteLength(encodeSnapshot(snapshot)));
	} else {
		counts.withoutCopy++;
	}
	if (dryRun) return null;
	const item = service.itemRow(user.id, itemId, read.channel, raw, row.saved_at, {
		name: null,
		tags: null,
		hasSnapshot: snapshot !== null,
	});
	await service.writeCopy(item, snapshot);
	const observed = await SavedMessageStore.readIndex(user.id, row.message_id);
	if (!observed || (observed.row.item_id != null && observed.row.item_id !== itemId)) {
		await service.unsave(user.id, {itemId}, {dispatch: false});
		return null;
	}
	await SavedMessageStore.writeIndex(
		{...observed.row, item_id: itemId},
		observed.writtenAtMicros === null ? undefined : observed.writtenAtMicros + 1n,
	);
	if (userIsGone(await getUserRepository().findUnique(user.id))) {
		await service.unsave(user.id, {itemId}, {dispatch: false});
		return null;
	}
	return itemId;
}

export function summarizeBackfill(counts: BackfillCounts): Record<string, number> {
	const sizes = [...counts.snapshotBytes].sort((a, b) => a - b);
	const at = (q: number) => (sizes.length === 0 ? 0 : sizes[Math.min(sizes.length - 1, Math.floor(q * sizes.length))]!);
	return {
		users: counts.users,
		rows: counts.rows,
		skipped: counts.skipped,
		with_copy: counts.withCopy,
		without_copy: counts.withoutCopy,
		removed: counts.removed,
		retry: counts.retry,
		snapshot_p50: at(0.5),
		snapshot_p99: at(0.99),
		snapshot_max: sizes.at(-1) ?? 0,
	};
}
