// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type ChannelID,
	createChannelID,
	createGuildID,
	createSavedMessageItemID,
	createUserID,
	type MessageID,
	type SavedMessageItemID,
	type UserID,
} from '@app/api/BrandedTypes';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import type {ChannelService} from '@app/api/channel/services/ChannelService';
import {createMessageResponseDataService} from '@app/api/channel/services/message/MessageResponseDataService';
import {
	carriesThreadArtifact,
	maskThreadArtifacts,
	maskThreadArtifactsByChannel,
} from '@app/api/channel/services/message/ThreadMessageResponses';
import {guildResponseToContentWarningView} from '@app/api/channel/utils/EffectiveContentWarning';
import {resolveEffectiveChannelNsfw} from '@app/api/channel/utils/ThreadNsfwScope';
import type {SavedMessageItemRow, SavedMessageSnapshotRow} from '@app/api/database/types/SavedMessageItemTypes';
import type {SavedMessageRow} from '@app/api/database/types/UserTypes';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import {bucketForItemId} from '@app/api/favorites/FavoritesKeys';
import {Logger} from '@app/api/Logger';
import {createRequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {getGatewayService, getSnowflakeService} from '@app/api/middleware/ServiceRegistry';
import {
	getChannelRepository,
	getGuildRepository,
	getUserCacheService,
	getUserRepository,
} from '@app/api/middleware/ServiceSingletons';
import type {Channel} from '@app/api/models/Channel';
import type {Message} from '@app/api/models/Message';
import type {User} from '@app/api/models/User';
import {enqueueSavedMessageIndex, enqueueSavedMessageUnindex} from '@app/api/saved_messages/SavedMessageJobs';
import {
	decodeSnapshot,
	encodeSnapshot,
	freezeMessage,
	presentMessage,
	type SavedMessageSnapshot,
	type SnapshotChannelRef,
	type SnapshotOrigin,
} from '@app/api/saved_messages/SavedMessageSnapshot';
import {backfillItemId, mapLimited, nowMicros, SavedMessageStore} from '@app/api/saved_messages/SavedMessageStore';
import {canUserAccessNsfwContent} from '@app/api/utils/AgeUtils';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {THREAD_CHANNEL_TYPES} from '@fluxer/constants/src/ThreadConstants';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {AccessDeniedError} from '@fluxer/errors/src/domains/core/AccessDeniedError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {UnknownFavoriteItemError} from '@fluxer/errors/src/domains/favorites/UnknownFavoriteItemError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {NsfwContentAgeRestrictedError} from '@fluxer/errors/src/domains/moderation/NsfwContentAgeRestrictedError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import type {
	SavedMessageItemListResponse,
	SavedMessageItemResponse,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {MessageResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';

const REPAIR_MIN_AGE_MS = 60_000;
const LIST_DEFAULT = 50;
const LIST_MAX = 100;
const RESYNC_THRESHOLD = 200;
const DISPATCH_CONCURRENCY = 32;

export const SYSTEM_VIEWER_FOR = (userId: UserID): ThreadViewer => ({kind: 'user', userId, bot: false, capable: true});

type Access = 'readable' | 'lost' | 'unknown';

interface LiveChannel {
	access: Access;
	contentHidden: boolean;
	channel: Channel | null;
	messages: Map<string, Message>;
}

interface PageContext {
	user: User;
	viewer: ThreadViewer;
	live: boolean;
}

export interface RemovedCopies {
	userId: UserID;
	itemIds: Array<string>;
	messageIds: Array<string>;
}

function isUnreachable(error: unknown): boolean {
	return (
		error instanceof MissingPermissionsError ||
		error instanceof UnknownChannelError ||
		error instanceof UnknownGuildError ||
		error instanceof AccessDeniedError ||
		error instanceof NsfwContentAgeRestrictedError
	);
}

function originKind(channel: Pick<Channel, 'type' | 'guildId'>): SnapshotOrigin['kind'] {
	if (channel.guildId !== null) return 'guild';
	return channel.type === ChannelTypes.GROUP_DM ? 'group_dm' : 'dm';
}

function savedUserIsGone(user: User | null): boolean {
	return user === null || user.pendingDeletionAt !== null || (user.flags & UserFlags.DELETED) !== 0n;
}

function recipientIdsOf(
	item: SavedMessageItemRow,
	channel: Channel | null,
	snapshot: SavedMessageSnapshot | null,
): Array<string> | null {
	if (item.guild_id !== null) return null;
	if (channel) return [...channel.recipientIds].map((id) => id.toString());
	return snapshot?.origin.recipients?.map((user) => user.id) ?? [];
}

async function resolveRecipients(
	viewerId: UserID,
	lists: ReadonlyArray<Array<string> | null>,
): Promise<Array<Array<UserPartialResponse> | null>> {
	const viewer = viewerId.toString();
	const ids = [...new Set(lists.flatMap((list) => list ?? []))].filter((id) => id !== viewer);
	const partials =
		ids.length === 0
			? new Map<UserID, UserPartialResponse>()
			: await getUserCacheService().getUserPartialResponses(
					ids.map((id) => createUserID(BigInt(id))),
					createRequestCache(),
				);
	const byId = new Map([...partials.values()].map((partial) => [partial.id, partial] as const));
	return lists.map((list) =>
		list === null
			? null
			: list.flatMap((id) => {
					const partial = byId.get(id);
					return partial && id !== viewer ? [partial] : [];
				}),
	);
}

export async function isAgeRestrictedChannel(auth: AuthenticatedChannel): Promise<boolean> {
	if (auth.guild?.nsfw === true) return true;
	return resolveEffectiveChannelNsfw(
		auth.channel,
		auth.guild ? guildResponseToContentWarningView(auth.guild) : null,
		(channelId) => getChannelRepository().channelData.findUnique(channelId),
	);
}

export class SavedMessageService {
	constructor(private readonly channelServiceOf: () => ChannelService) {}

	get channelService(): ChannelService {
		return this.channelServiceOf();
	}

	private get channels() {
		return getChannelRepository();
	}

	async buildResponses(
		userId: UserID,
		viewer: ThreadViewer,
		messages: Array<Message>,
	): Promise<{
		masked: Map<string, MessageResponse>;
		unmasked: Map<string, MessageResponse>;
		channels: Map<string, Channel>;
	}> {
		if (messages.length === 0) return {masked: new Map(), unmasked: new Map(), channels: new Map()};
		const channelIds = [...new Set(messages.map((message) => message.channelId.toString()))];
		const channels = await this.channels.channelData.listChannels(channelIds.map((id) => createChannelID(BigInt(id))));
		const channelById = new Map(channels.map((channel) => [channel.id.toString(), channel] as const));
		const unmasked = await createMessageResponseDataService().buildMessagesForChannels({
			userId,
			messages,
			channelById,
		});
		const masked = maskThreadArtifactsByChannel(viewer, channelById, unmasked);
		return {
			masked: new Map(masked.map((response) => [response.id, response])),
			unmasked: new Map(unmasked.map((response) => [response.id, response])),
			channels: channelById,
		};
	}

	private async canView(userId: UserID, viewer: ThreadViewer, channelId: ChannelID): Promise<boolean> {
		try {
			await this.channelService.channelData.auth.getChannelAuthenticated({userId, channelId, viewer});
			return true;
		} catch (error) {
			if (isUnreachable(error)) return false;
			throw error;
		}
	}

	private async channelRef(
		userId: UserID,
		viewer: ThreadViewer,
		channel: Channel | null,
	): Promise<SnapshotChannelRef | null> {
		if (!channel) return null;
		const visible = await this.canView(userId, viewer, channel.id);
		return {id: channel.id.toString(), name: visible ? channel.name : null, type: channel.type};
	}

	async takeSnapshot(params: {
		userId: UserID;
		viewer: ThreadViewer;
		channel: Channel;
		message: Message;
		response: MessageResponse;
		source: 'save' | 'backfill';
		ageRestricted: boolean;
		guildName: string | null;
	}): Promise<SavedMessageSnapshot> {
		const {channel, message} = params;
		const guildId = channel.guildId;
		const parent =
			THREAD_CHANNEL_TYPES.has(channel.type) && channel.parentId
				? await this.channels.channelData.findUnique(channel.parentId)
				: null;
		const roles =
			guildId !== null && message.mentionedRoleIds.size > 0
				? await getGuildRepository().listRolesByIds([...message.mentionedRoleIds], guildId)
				: [];
		const recipients =
			guildId === null
				? (await Promise.all([...channel.recipientIds].slice(0, 10).map((id) => getUserRepository().findUnique(id))))
						.filter((user): user is User => user !== null)
						.map((user) => ({id: user.id.toString(), username: user.username, global_name: user.globalName}))
				: null;
		return {
			v: 1,
			source: params.source,
			message: freezeMessage(params.response),
			roles: roles.map((role) => ({id: role.id.toString(), name: role.name, color: role.color})),
			origin: {
				kind: originKind(channel),
				guild: guildId !== null && params.guildName !== null ? {id: guildId.toString(), name: params.guildName} : null,
				channel: {id: channel.id.toString(), name: channel.name, type: channel.type},
				thread_parent: await this.channelRef(params.userId, params.viewer, parent),
				recipients,
				age_restricted: params.ageRestricted,
			},
		};
	}

	private async loadForSave(user: User, viewer: ThreadViewer, channelId: ChannelID, messageId: MessageID) {
		const auth = await this.channelService.channelData.auth.getChannelAuthenticated({
			userId: user.id,
			channelId,
			viewer,
		});
		const message = await this.channelService.messages.retrieval.getMessage({
			userId: user.id,
			viewer,
			channelId,
			messageId,
		});
		if (!message) throw new UnknownMessageError();
		const {masked, unmasked} = await this.buildResponses(user.id, viewer, [message]);
		const response = masked.get(message.id.toString());
		if (!response) throw new UnknownMessageError();
		return {
			channel: auth.channel,
			message,
			response,
			unmasked: unmasked.get(message.id.toString()) ?? response,
			guildName: auth.guild?.name ?? null,
			ageRestricted: await isAgeRestrictedChannel(auth),
		};
	}

	async save(
		user: User,
		viewer: ThreadViewer,
		channelId: ChannelID,
		messageId: MessageID,
		options: {nonce?: string | null; name?: string | null; tags?: ReadonlyArray<string> | null} = {},
	): Promise<{item: SavedMessageItemResponse; created: boolean}> {
		const loaded = await this.loadForSave(user, viewer, channelId, messageId);
		const existing = await SavedMessageStore.readIndex(user.id, messageId);
		if (existing?.row.item_id) {
			const item = await SavedMessageStore.getItem(user.id, existing.row.item_id);
			if (item) {
				const [response] = await this.mapItems({user, viewer, live: true}, [item]);
				if (response) return {item: response, created: false};
			}
		}
		const itemId = createSavedMessageItemID(await getSnowflakeService().generate());
		const savedAt = existing?.row.saved_at ?? new Date();
		const snapshot = await this.takeSnapshot({
			userId: user.id,
			viewer,
			channel: loaded.channel,
			message: loaded.message,
			response: loaded.response,
			source: 'save',
			ageRestricted: loaded.ageRestricted,
			guildName: loaded.guildName,
		});
		const item = this.itemRow(user.id, itemId, loaded.channel, loaded.message, savedAt, {
			name: options.name ?? null,
			tags: options.tags ?? null,
			hasSnapshot: true,
		});
		await this.writeCopy(item, snapshot);
		await this.claimIndex(item);
		if (savedUserIsGone(await getUserRepository().findUnique(user.id))) {
			await this.unsave(user.id, {itemId});
			throw new UnknownUserError();
		}
		enqueueSavedMessageIndex(user.id, [itemId]);
		const [recipients] = await resolveRecipients(user.id, [recipientIdsOf(item, loaded.channel, null)]);
		const response = this.toResponse(
			item,
			{snapshot, snapshotAt: new Date()},
			{
				available: true,
				contentHidden: false,
				channel: loaded.channel,
				live: loaded.response,
				guild: loaded.guildName === null ? null : {name: loaded.guildName, icon: null},
				recipients: recipients ?? null,
			},
		);
		await this.dispatch(user.id, 'FAVORITE_ITEM_CREATE', {item: response, nonce: options.nonce ?? null});
		await this.dispatchLegacyCreate(user.id, loaded.channel, loaded.unmasked);
		return {item: response, created: true};
	}

	itemRow(
		userId: UserID,
		itemId: SavedMessageItemID,
		channel: Channel,
		message: Message,
		savedAt: Date,
		options: {name: string | null; tags: ReadonlyArray<string> | null; hasSnapshot: boolean},
	): SavedMessageItemRow {
		return {
			user_id: userId,
			bucket: bucketForItemId(itemId),
			item_id: itemId,
			guild_id: channel.guildId,
			channel_id: channel.id,
			message_id: message.id,
			name: options.name && options.name.trim().length > 0 ? options.name.trim() : null,
			tags: options.tags ? tagSet(options.tags) : null,
			saved_at: savedAt,
			updated_at: new Date(),
			has_snapshot: options.hasSnapshot,
			search_dirty: false,
		};
	}

	async writeCopy(item: SavedMessageItemRow, snapshot: SavedMessageSnapshot | null): Promise<void> {
		await SavedMessageStore.writeItem(item);
		if (snapshot) {
			await SavedMessageStore.writeSnapshot({
				user_id: item.user_id,
				item_id: item.item_id,
				snapshot: encodeSnapshot(snapshot),
				snapshot_at: new Date(),
			});
		}
	}

	private async claimIndex(item: SavedMessageItemRow): Promise<void> {
		const row: SavedMessageRow = {
			user_id: item.user_id,
			channel_id: item.channel_id,
			message_id: item.message_id,
			saved_at: item.saved_at,
			item_id: item.item_id,
		};
		await SavedMessageStore.writeIndex(row);
		const observed = await SavedMessageStore.readIndex(item.user_id, item.message_id);
		if (observed?.row.item_id === item.item_id) return;
		const now = nowMicros();
		const after = observed?.writtenAtMicros == null ? now + 1_000_000n : observed.writtenAtMicros + 1n;
		await SavedMessageStore.writeIndex(row, after > now ? after : now);
	}

	async unsave(
		userId: UserID,
		target: {messageId: MessageID} | {itemId: SavedMessageItemID},
		options: {dispatch?: boolean} = {},
	): Promise<RemovedCopies> {
		const removed: RemovedCopies = {userId, itemIds: [], messageIds: []};
		const byItem = 'itemId' in target ? await SavedMessageStore.getItem(userId, target.itemId) : null;
		const messageId = 'messageId' in target ? target.messageId : byItem?.message_id;
		if (messageId === undefined) return removed;
		const index = await SavedMessageStore.readIndex(userId, messageId);
		const candidates = new Set<string>();
		if (index?.row.item_id) candidates.add(index.row.item_id.toString());
		if (index) candidates.add(backfillItemId(userId, messageId, index.row.saved_at).toString());
		if (byItem) candidates.add(byItem.item_id.toString());
		const liveItemId = index?.row.item_id?.toString() ?? null;
		const removeIndex =
			index !== null && ('messageId' in target || liveItemId === null || liveItemId === target.itemId.toString());
		const targets =
			'messageId' in target || removeIndex
				? [...candidates]
				: [...candidates].filter((id) => id === target.itemId.toString());
		if (removeIndex) {
			await SavedMessageStore.deleteIndex(userId, messageId, index!);
			removed.messageIds.push(messageId.toString());
		}
		const items = await SavedMessageStore.getItems(
			userId,
			targets.map((id) => createSavedMessageItemID(BigInt(id))),
		);
		for (const item of items) {
			await SavedMessageStore.deleteItemRows(item);
			enqueueSavedMessageUnindex(userId, [item.item_id]);
			removed.itemIds.push(item.item_id.toString());
		}
		if (options.dispatch !== false) await this.dispatchRemoved([removed]);
		return removed;
	}

	async dispatchRemoved(batches: ReadonlyArray<RemovedCopies>): Promise<void> {
		const byUser = new Map<string, RemovedCopies>();
		for (const batch of batches) {
			const key = batch.userId.toString();
			const entry = byUser.get(key) ?? {userId: batch.userId, itemIds: [], messageIds: []};
			entry.itemIds.push(...batch.itemIds);
			entry.messageIds.push(...batch.messageIds);
			byUser.set(key, entry);
		}
		await mapLimited([...byUser.values()], DISPATCH_CONCURRENCY, async (entry) => {
			if (entry.itemIds.length === 0 && entry.messageIds.length === 0) return;
			const resync = entry.itemIds.length > RESYNC_THRESHOLD;
			await this.dispatch(entry.userId, 'FAVORITE_ITEM_DELETE', {
				kind: 'message',
				item_ids: resync ? [] : entry.itemIds,
				message_ids: resync ? [] : entry.messageIds,
				resync,
			});
			for (const messageId of entry.messageIds) {
				await this.dispatch(entry.userId, 'SAVED_MESSAGE_DELETE', {message_id: messageId});
			}
		});
	}

	async dispatch(
		userId: UserID,
		event:
			| 'FAVORITE_ITEM_CREATE'
			| 'FAVORITE_ITEM_UPDATE'
			| 'FAVORITE_ITEM_DELETE'
			| 'SAVED_MESSAGE_DELETE'
			| 'SAVED_MESSAGE_CREATE',
		data: unknown,
	): Promise<void> {
		await getGatewayService()
			.dispatchPresence({userId, event, data})
			.catch((error) => Logger.warn({error, event, userId: userId.toString()}, 'Failed to dispatch a bookmark event'));
	}

	private async dispatchLegacyCreate(userId: UserID, channel: Channel, data: MessageResponse): Promise<void> {
		for (const payload of legacyCreatePayloads(channel, data)) {
			await this.dispatch(userId, 'SAVED_MESSAGE_CREATE', payload);
		}
	}

	async list(
		user: User,
		viewer: ThreadViewer,
		query: {cursor?: bigint | null; limit?: number | null},
	): Promise<SavedMessageItemListResponse> {
		const limit = Math.min(Math.max(query.limit ?? LIST_DEFAULT, 1), LIST_MAX);
		const buckets = await SavedMessageStore.listBuckets(user.id);
		const items: Array<SavedMessageItemRow> = [];
		let before = query.cursor ? createSavedMessageItemID(query.cursor) : null;
		let exhausted = false;
		while (items.length < limit && !exhausted) {
			const page = await SavedMessageStore.pageItems(user.id, {before, limit: limit - items.length, buckets});
			exhausted = page.exhausted;
			if (page.rows.length === 0) break;
			before = page.rows.at(-1)!.item_id;
			items.push(...(await this.liveOnly(user.id, page.rows)));
		}
		return {
			items: await this.mapItems({user, viewer, live: true}, items),
			next_cursor: !exhausted && before !== null ? before.toString() : null,
		};
	}

	async getItem(user: User, viewer: ThreadViewer, itemId: SavedMessageItemID): Promise<SavedMessageItemResponse> {
		const item = await SavedMessageStore.getItem(user.id, itemId);
		const [live] = item ? await this.liveOnly(user.id, [item]) : [];
		if (!live) throw new UnknownFavoriteItemError();
		const [response] = await this.mapItems({user, viewer, live: true}, [live]);
		if (!response) throw new UnknownFavoriteItemError();
		return response;
	}

	async update(
		user: User,
		viewer: ThreadViewer,
		itemId: SavedMessageItemID,
		patch: {name?: string | null; tags?: ReadonlyArray<string> | null},
	): Promise<SavedMessageItemResponse> {
		const item = await SavedMessageStore.getItem(user.id, itemId);
		const [live] = item ? await this.liveOnly(user.id, [item]) : [];
		if (!live) throw new UnknownFavoriteItemError();
		const next: SavedMessageItemRow = {
			...live,
			name: patch.name === undefined ? live.name : patch.name?.trim() || null,
			tags: patch.tags == null ? live.tags : tagSet(patch.tags),
			updated_at: new Date(),
		};
		await SavedMessageStore.patchItem(next);
		enqueueSavedMessageIndex(user.id, [itemId]);
		const [response] = await this.mapItems({user, viewer, live: true}, [next]);
		if (!response) throw new UnknownFavoriteItemError();
		await this.dispatch(user.id, 'FAVORITE_ITEM_UPDATE', {item: response});
		return response;
	}

	async liveOnly(userId: UserID, items: ReadonlyArray<SavedMessageItemRow>): Promise<Array<SavedMessageItemRow>> {
		if (items.length === 0) return [];
		const index = await SavedMessageStore.readIndexMany(
			userId,
			items.map((item) => item.message_id),
		);
		const live: Array<SavedMessageItemRow> = [];
		const orphans: Array<SavedMessageItemRow> = [];
		for (const item of items) {
			const row = index.get(item.message_id.toString());
			if (row?.item_id === item.item_id) {
				live.push(item);
				continue;
			}
			if (Date.now() - snowflakeToDate(item.item_id).getTime() >= REPAIR_MIN_AGE_MS) orphans.push(item);
		}
		for (const orphan of orphans) {
			await this.unsave(userId, {itemId: orphan.item_id}).catch((error) =>
				Logger.warn({error, itemId: orphan.item_id.toString()}, 'Failed to remove an orphaned bookmark copy'),
			);
		}
		return live;
	}

	async readLive(
		user: User,
		viewer: ThreadViewer,
		items: ReadonlyArray<SavedMessageItemRow>,
	): Promise<{byChannel: Map<string, LiveChannel>; responses: Map<string, MessageResponse>}> {
		const grouped = new Map<string, {channelId: ChannelID; messageIds: Array<MessageID>}>();
		for (const item of items) {
			const key = item.channel_id.toString();
			const group = grouped.get(key) ?? {channelId: item.channel_id, messageIds: []};
			group.messageIds.push(item.message_id);
			grouped.set(key, group);
		}
		const byChannel = new Map<string, LiveChannel>();
		await Promise.all(
			[...grouped.values()].map(async (group) => {
				try {
					const messages = await this.channelService.messages.retrieval.getMessagesByIds({
						userId: user.id,
						viewer,
						channelId: group.channelId,
						messageIds: group.messageIds,
					});
					byChannel.set(group.channelId.toString(), {
						access: 'readable',
						contentHidden: false,
						channel: null,
						messages,
					});
				} catch (error) {
					if (!isUnreachable(error)) throw error;
					byChannel.set(group.channelId.toString(), {
						access: 'lost',
						contentHidden: error instanceof NsfwContentAgeRestrictedError,
						channel: null,
						messages: new Map(),
					});
				}
			}),
		);
		const found = [...byChannel.values()].flatMap((entry) => [...entry.messages.values()]);
		const {masked, channels} = await this.buildResponses(user.id, viewer, found);
		for (const [channelId, entry] of byChannel) entry.channel = channels.get(channelId) ?? null;
		return {byChannel, responses: masked};
	}

	async mapItems(
		context: PageContext,
		items: ReadonlyArray<SavedMessageItemRow>,
	): Promise<Array<SavedMessageItemResponse>> {
		if (items.length === 0) return [];
		const snapshots = await SavedMessageStore.getSnapshots(
			context.user.id,
			items.map((item) => item.item_id),
		);
		const live = context.live ? await this.readLive(context.user, context.viewer, items) : null;
		const guilds = live
			? await this.guildsOf(items, live.byChannel)
			: new Map<string, {name: string; icon: string | null}>();
		const nsfwAllowed = canUserAccessNsfwContent(context.user);
		const entries = items.map((item) => {
			const row = snapshots.get(item.item_id.toString()) ?? null;
			const snapshot = row ? decodeSnapshot(row.snapshot) : null;
			const channelEntry = live?.byChannel.get(item.channel_id.toString());
			const readableChannel = channelEntry?.access === 'readable' ? channelEntry.channel : null;
			const liveResponse =
				channelEntry?.access === 'readable' ? (live!.responses.get(item.message_id.toString()) ?? null) : null;
			return {item, row, snapshot, channelEntry, readableChannel, liveResponse};
		});
		const recipients = await resolveRecipients(
			context.user.id,
			entries.map(({item, readableChannel, snapshot}) => recipientIdsOf(item, readableChannel, snapshot)),
		);
		return entries.map(({item, row, snapshot, channelEntry, readableChannel, liveResponse}, index) => {
			const available = liveResponse !== null;
			const ageHidden = context.live && !nsfwAllowed && snapshot?.origin.age_restricted === true;
			return this.toResponse(item, snapshot && row ? {snapshot, snapshotAt: row.snapshot_at} : null, {
				available,
				contentHidden: (channelEntry?.contentHidden ?? false) || ageHidden,
				channel: available ? readableChannel : null,
				live: liveResponse,
				guild: available && item.guild_id ? (guilds.get(item.guild_id.toString()) ?? null) : null,
				recipients: recipients[index] ?? null,
			});
		});
	}

	private async guildsOf(
		items: ReadonlyArray<SavedMessageItemRow>,
		byChannel: Map<string, LiveChannel>,
	): Promise<Map<string, {name: string; icon: string | null}>> {
		const ids = new Set<string>();
		for (const item of items) {
			if (item.guild_id && byChannel.get(item.channel_id.toString())?.access === 'readable')
				ids.add(item.guild_id.toString());
		}
		const guilds = await Promise.all([...ids].map((id) => getGuildRepository().findUnique(createGuildID(BigInt(id)))));
		return new Map(
			guilds
				.filter((guild) => guild !== null)
				.map((guild) => [guild!.id.toString(), {name: guild!.name, icon: guild!.iconHash}] as const),
		);
	}

	toResponse(
		item: SavedMessageItemRow,
		stored: {snapshot: SavedMessageSnapshot; snapshotAt: Date} | null,
		state: {
			available: boolean;
			contentHidden: boolean;
			channel: Channel | null;
			live: MessageResponse | null;
			guild: {name: string; icon: string | null} | null;
			recipients: Array<UserPartialResponse> | null;
		},
	): SavedMessageItemResponse {
		const snapshot = stored?.snapshot ?? null;
		const frozenOrigin = snapshot?.origin ?? null;
		const channel = state.channel;
		const origin: SavedMessageItemResponse['origin'] = {
			kind: channel ? originKind(channel) : (frozenOrigin?.kind ?? (item.guild_id ? 'guild' : 'dm')),
			guild: originGuild(item, state.guild, frozenOrigin),
			channel: channel
				? {id: channel.id.toString(), name: channel.name, type: channel.type}
				: (frozenOrigin?.channel ?? {id: item.channel_id.toString(), name: null, type: 0}),
			thread_parent: frozenOrigin?.thread_parent ?? null,
			recipients: state.recipients,
		};
		const response: SavedMessageItemResponse = {
			id: item.item_id.toString(),
			kind: 'message',
			name: item.name,
			tags: [...(item.tags ?? [])],
			saved_at: item.saved_at.toISOString(),
			snapshot_at: stored ? stored.snapshotAt.toISOString() : null,
			snapshot: snapshot ? 'full' : 'none',
			snapshot_source: snapshot?.source ?? null,
			source: {
				type: 'message',
				guild_id: item.guild_id?.toString() ?? null,
				channel_id: item.channel_id.toString(),
				message_id: item.message_id.toString(),
			},
			available: state.available,
			message: snapshot ? presentMessage(snapshot, state.available ? state.live : null, state.contentHidden) : null,
			origin,
		};
		if (state.available && snapshot) {
			const savedEdit = snapshot.message.edited_timestamp ?? null;
			const liveEdit = state.live?.edited_timestamp ?? null;
			response.edited_since_saved = liveEdit !== null && liveEdit !== savedEdit;
		}
		if (state.contentHidden) response.content_hidden = true;
		return response;
	}

	async frozenResponses(
		userId: UserID,
		items: ReadonlyArray<SavedMessageItemRow>,
		snapshots: ReadonlyMap<string, SavedMessageSnapshotRow>,
	): Promise<Array<SavedMessageItemResponse>> {
		const entries = items.map((item) => {
			const row = snapshots.get(item.item_id.toString()) ?? null;
			return {item, row, snapshot: row ? decodeSnapshot(row.snapshot) : null};
		});
		const recipients = await resolveRecipients(
			userId,
			entries.map(({item, snapshot}) => recipientIdsOf(item, null, snapshot)),
		);
		return entries.map(({item, row, snapshot}, index) =>
			this.toResponse(item, snapshot && row ? {snapshot, snapshotAt: row.snapshot_at} : null, {
				available: false,
				contentHidden: false,
				channel: null,
				live: null,
				guild: null,
				recipients: recipients[index] ?? null,
			}),
		);
	}
}

function tagSet(tags: ReadonlyArray<string>): Set<string> | null {
	return tags.length > 0 ? new Set(tags) : null;
}

function originGuild(
	item: SavedMessageItemRow,
	live: {name: string; icon: string | null} | null,
	frozen: SnapshotOrigin | null,
): SavedMessageItemResponse['origin']['guild'] {
	if (!item.guild_id) return null;
	if (live) return {id: item.guild_id.toString(), name: live.name, icon: live.icon};
	return frozen?.guild ? {...frozen.guild, icon: null} : null;
}

function legacyCreatePayloads(channel: Channel, data: MessageResponse): Array<unknown> {
	const guildId = channel.guildId?.toString();
	if (!guildId) return [data];
	const inThread = THREAD_CHANNEL_TYPES.has(channel.type);
	if (!inThread && !carriesThreadArtifact(data)) return [data];
	const scoped = {...data, __thread_scoped: guildId};
	if (inThread) return [scoped];
	const [masked] = maskThreadArtifacts([data]);
	return masked ? [scoped, {...masked, __thread_unscoped: guildId}] : [scoped];
}
