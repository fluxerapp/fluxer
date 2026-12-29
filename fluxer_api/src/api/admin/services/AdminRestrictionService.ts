// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {mapUserToAdminResponse} from '@app/api/admin/models/UserTypes';
import type {AdminArchiveService} from '@app/api/admin/services/AdminArchiveService';
import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import type {ChannelID, GuildID, MessageID, UserID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {dispatchChannelEvent} from '@app/api/channel/services/ChannelGatewayDispatch';
import {
	type GuildInvitePauseDeps,
	type InvitePauseResult,
	pauseGuildInvites,
} from '@app/api/guild/services/GuildInvitePauseApplier';
import {emitAdminAction} from '@app/api/infrastructure/events/DomainEvents';
import type {KVBulkMessageDeletionQueueService} from '@app/api/infrastructure/KVBulkMessageDeletionQueueService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import type {User} from '@app/api/models/User';
import {clearNewConversationLimit, setNewConversationLimit} from '@app/api/user/NewConversationLimit';
import {isUnderLegalHold} from '@app/api/user/UserHelpers';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ConflictError} from '@fluxer/errors/src/domains/core/ConflictError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import {ms} from 'itty-time';

interface AdminRestrictionServiceDeps {
	apiContext: ApiContext;
	auditService: AdminAuditService;
	userCacheService: UserCacheService;
	channelRepository: Pick<ChannelRepository, 'channelData' | 'messages'>;
	archives: Pick<AdminArchiveService, 'triggerUserArchive' | 'listArchives'>;
	bulkMessageDeletionQueue: Pick<KVBulkMessageDeletionQueueService, 'scheduleDeletion'>;
	messageDeletionDelayMs: number;
	guildInvites: GuildInvitePauseDeps;
}

interface AdminActor {
	adminUserId: UserID;
	auditLogReason: string | null;
	acls: ReadonlySet<string>;
}

export interface AccountRestrictionsUpdate {
	content_hidden_since?: string | null;
	new_conversations_limited_until?: string | null;
}

const AUTHORED_PAGE_SIZE = 200;
const RECENT_ARCHIVE_MS = ms('1 day');
const RECENT_ARCHIVE_SCAN = 20;

export class AdminRestrictionService {
	constructor(private readonly deps: AdminRestrictionServiceDeps) {}

	async updateRestrictions(userId: UserID, data: AccountRestrictionsUpdate, actor: AdminActor) {
		const users = this.deps.apiContext.services.users;
		let user = await users.findUniqueAssert(userId);
		const metadata = new Map<string, string>();
		if (data.content_hidden_since !== undefined) {
			const hidden = await this.setContentHiddenSince(user, data.content_hidden_since);
			user = hidden.user;
			metadata.set('content_hidden_since', user.contentHiddenSince?.toISOString() ?? 'none');
			metadata.set('removed_messages', hidden.removedMessages.toString());
		}
		if (data.new_conversations_limited_until !== undefined) {
			const store = {cache: this.deps.apiContext.services.cache};
			const until = data.new_conversations_limited_until;
			if (until === null) {
				await clearNewConversationLimit(userId, store);
			} else {
				await setNewConversationLimit(userId, Date.parse(until), store);
			}
			metadata.set('new_conversations_limited_until', until ?? 'none');
		}
		await this.deps.auditService.createAuditLog({
			adminUserId: actor.adminUserId,
			targetType: 'user',
			targetId: BigInt(userId),
			action: 'update_restrictions',
			auditLogReason: actor.auditLogReason,
			metadata,
		});
		emitAdminAction(actor.adminUserId, userId, 'update_restrictions');
		return {user: await mapUserToAdminResponse(user, this.deps.apiContext.services.cache, actor.acls)};
	}

	async scheduleMessageDeletion(userId: UserID, data: {archive: boolean}, actor: AdminActor) {
		const users = this.deps.apiContext.services.users;
		const user = await users.findUniqueAssert(userId);
		if (isUnderLegalHold(user)) {
			throw new ConflictError({
				code: APIErrorCodes.CONFLICT,
				message: 'This account is under legal hold, so its messages cannot be deleted until the hold is lifted',
			});
		}
		const now = Date.now();
		const archiveId = data.archive ? await this.archiveBeforeDeletion(userId, actor.adminUserId, now) : null;
		const target = now + this.deps.messageDeletionDelayMs;
		const current = user.pendingBulkMessageDeletionAt?.getTime() ?? null;
		const scheduledAt = current === null ? target : Math.min(current, target);
		await this.deps.bulkMessageDeletionQueue.scheduleDeletion(userId, new Date(scheduledAt));
		let scheduled = user;
		if (scheduledAt !== current) {
			scheduled = await users.patchUpsert(
				userId,
				{
					pending_bulk_message_deletion_at: new Date(scheduledAt),
					pending_bulk_message_deletion_channel_count: null,
					pending_bulk_message_deletion_message_count: null,
				},
				user.toRow(),
			);
			await dispatchUserUpdate(this.deps.apiContext.services.gateway, scheduled);
		}
		await this.deps.auditService.createAuditLog({
			adminUserId: actor.adminUserId,
			targetType: 'user',
			targetId: BigInt(userId),
			action: 'schedule_bulk_message_deletion',
			auditLogReason: actor.auditLogReason,
			metadata: new Map([
				['scheduled_at', new Date(scheduledAt).toISOString()],
				...(archiveId ? ([['archive_id', archiveId]] as Array<[string, string]>) : []),
			]),
		});
		emitAdminAction(actor.adminUserId, userId, 'schedule_bulk_message_deletion');
		return {user: await mapUserToAdminResponse(scheduled, this.deps.apiContext.services.cache, actor.acls)};
	}

	async pauseGuildInvites(
		guildId: GuildID,
		data: {until: string | null},
		actor: AdminActor,
	): Promise<{status: InvitePauseResult['status']; invites_paused_until: string | null}> {
		if (!(await this.deps.guildInvites.guilds.findUnique(guildId))) throw new UnknownGuildError();
		const result = await pauseGuildInvites(
			this.deps.guildInvites,
			guildId,
			data.until === null ? {on: false, until_ms: 0} : {on: true, until_ms: Date.parse(data.until)},
		);
		const pausedUntil = result.until_ms === null ? null : new Date(result.until_ms).toISOString();
		await this.deps.auditService.createAuditLog({
			adminUserId: actor.adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'pause_guild_invites',
			auditLogReason: actor.auditLogReason,
			metadata: new Map([
				['status', result.status],
				['invites_paused_until', pausedUntil ?? 'none'],
			]),
		});
		emitAdminAction(actor.adminUserId, guildId, 'pause_guild_invites', {targetType: 'guild'});
		return {status: result.status, invites_paused_until: pausedUntil};
	}

	private async setContentHiddenSince(
		user: User,
		hiddenSince: string | null,
	): Promise<{user: User; removedMessages: number}> {
		const users = this.deps.apiContext.services.users;
		const current = user.contentHiddenSince?.getTime() ?? null;
		if (hiddenSince === null) {
			const shown =
				current === null ? user : await users.patchUpsert(user.id, {content_hidden_since: null}, user.toRow());
			await this.deps.userCacheService.invalidateUserCache(user.id);
			return {user: shown, removedMessages: 0};
		}
		const requested = Date.parse(hiddenSince);
		const since = current === null ? requested : Math.min(current, requested);
		const hidden =
			since === current
				? user
				: await users.patchUpsert(user.id, {content_hidden_since: new Date(since)}, user.toRow());
		await this.deps.userCacheService.invalidateUserCache(user.id);
		return {user: hidden, removedMessages: await this.removeAuthoredMessagesSince(user.id, since)};
	}

	private async removeAuthoredMessagesSince(authorId: UserID, sinceMs: number): Promise<number> {
		let cursor: MessageID | undefined;
		let removed = 0;
		while (true) {
			const refs = await this.deps.channelRepository.messages.listMessagesByAuthor(
				authorId,
				AUTHORED_PAGE_SIZE,
				cursor,
			);
			const inWindow = refs.filter(({messageId}) => snowflakeToDate(messageId).getTime() >= sinceMs);
			const byChannel = new Map<ChannelID, Array<MessageID>>();
			for (const {channelId, messageId} of inWindow) {
				const ids = byChannel.get(channelId);
				if (ids) ids.push(messageId);
				else byChannel.set(channelId, [messageId]);
			}
			for (const [channelId, messageIds] of byChannel) {
				await this.dispatchMessagesRemoved(channelId, authorId, messageIds);
			}
			removed += inWindow.length;
			if (inWindow.length < refs.length || refs.length < AUTHORED_PAGE_SIZE) return removed;
			cursor = refs[refs.length - 1].messageId;
		}
	}

	private async dispatchMessagesRemoved(
		channelId: ChannelID,
		authorId: UserID,
		messageIds: Array<MessageID>,
	): Promise<void> {
		const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
		if (!channel) return;
		for (const messageId of messageIds) {
			await dispatchChannelEvent({
				gatewayService: this.deps.apiContext.services.gateway,
				channel,
				event: 'MESSAGE_DELETE',
				data: {channel_id: channelId.toString(), id: messageId.toString(), author_id: authorId.toString()},
			});
		}
	}

	private async archiveBeforeDeletion(userId: UserID, requestedBy: UserID, now: number): Promise<string> {
		const archives = await this.deps.archives.listArchives({
			subjectType: 'user',
			subjectId: userId,
			limit: RECENT_ARCHIVE_SCAN,
		});
		const recent = archives.find(
			(archive) => archive.failed_at === null && now - Date.parse(archive.requested_at) < RECENT_ARCHIVE_MS,
		);
		if (recent) return recent.archive_id;
		const created = await this.deps.archives.triggerUserArchive(userId, requestedBy, true);
		return created.archive_id;
	}
}
