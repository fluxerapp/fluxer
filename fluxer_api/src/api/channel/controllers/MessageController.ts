// SPDX-License-Identifier: AGPL-3.0-or-later

import {requireSudoMode} from '@app/api/auth/services/SudoVerificationService';
import {createAttachmentID, createChannelID, createMessageID, type GuildID} from '@app/api/BrandedTypes';
import type {MessageRequest, MessageUpdateRequest} from '@app/api/channel/MessageTypes';
import {parseMessageRequestBody} from '@app/api/channel/services/message/MessageRequestParser';
import {isPersonalNotesChannelId} from '@app/api/channel/services/PersonalNotesChannelRepair';
import {viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {assertGuildAvailableForRequest} from '@app/api/middleware/GuildAvailabilityMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {MultipartUploadRoute} from '@app/api/middleware/RequestBodyLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {SudoModeMiddleware} from '@app/api/middleware/SudoModeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import {readStateCapable} from '@app/api/read_state/ReadStateChannelMeta';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {assertAccountNotLimited} from '@app/api/user/AccountLimit';
import {assertTierAllows, NO_TIER_CONTEXT} from '@app/api/user/AccountTier';
import {requireRequestClientIp} from '@app/api/utils/RequestClientIp';
import {Validator} from '@app/api/Validator';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {SudoVerificationSchema} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {TypingCooldownResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';
import {
	ChannelIdMessageIdAttachmentIdParam,
	ChannelIdMessageIdParam,
	ChannelIdParam,
} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	AbortMultipartAttachmentUploadRequest,
	CompleteMultipartAttachmentUploadRequest,
	CompleteMultipartAttachmentUploadResponse,
	PresignedAttachmentUploadRequest,
	PresignedAttachmentUploadResponse,
} from '@fluxer/schema/src/domains/message/AttachmentUploadSchemas';
import {CrosspostSourceResponse} from '@fluxer/schema/src/domains/message/CrosspostSourceSchemas';
import {
	BulkDeleteMessagesRequest,
	BulkMessageFetchRequest,
	MessageAckRequest,
	MessageRequestSchema,
	MessagesQuery,
	MessageUpdateRequestSchema,
	WithSavedQuery,
} from '@fluxer/schema/src/domains/message/MessageRequestSchemas';
import {
	BulkMessageFetchResponse,
	MessageListResponse,
	MessagePurgeResponse,
	MessageResponseSchema,
} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

export function MessageController(app: HonoApp) {
	app.get(
		'/channels/:channel_id/messages',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGES_GET),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('query', MessagesQuery),
		OpenAPI({
			operationId: 'list_messages',
			summary: 'List messages in a channel',
			responseSchema: MessageListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Lists messages in a channel, newest first.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const {limit, before, after, around, with_saved} = ctx.req.valid('query');
			const requestCache = ctx.get('requestCache');
			const messageRequestService = ctx.get('messageRequestService');
			return ctx.json(
				await messageRequestService.listMessages({
					viewer: viewerFromCtx(ctx),
					userId: user.id,
					channelId,
					query: {
						limit,
						before: before ? createMessageID(before) : undefined,
						after: after ? createMessageID(after) : undefined,
						around: around ? createMessageID(around) : undefined,
					},
					requestCache,
					includeSaved: with_saved && !user.isBot,
				}),
			);
		},
	);
	app.post(
		'/channels/messages/bulk',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGES_BULK_GET),
		LoginRequired,
		DefaultUserOnly,
		Validator('query', WithSavedQuery),
		Validator('json', BulkMessageFetchRequest),
		OpenAPI({
			operationId: 'bulk_list_channel_messages',
			summary: 'List messages from multiple channels',
			responseSchema: BulkMessageFetchResponse,
			requestSchema: BulkMessageFetchRequest,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Lists messages from several channels in one request.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const {requests} = ctx.req.valid('json');
			const requestCache = ctx.get('requestCache');
			const messageRequestService = ctx.get('messageRequestService');
			const channelIds = new Set(requests.map((request) => createChannelID(request.channel_id)));
			const channels = await Promise.all(
				Array.from(channelIds, async (channelId) => {
					const channel = await ctx.get('channelRepository').channelData.findUnique(channelId);
					requestCache.channels.set(channelId, channel);
					return channel;
				}),
			);
			const guildIds = new Set<GuildID>();
			for (const channel of channels) {
				if (channel?.guildId) {
					guildIds.add(channel.guildId);
				}
			}
			await Promise.all(
				Array.from(guildIds, (guildId) => assertGuildAvailableForRequest(ctx, guildId, ctx.get('user'))),
			);
			return ctx.json(
				await messageRequestService.listMessagesBulk({
					viewer: viewerFromCtx(ctx),
					userId,
					requests: requests.map((request) => ({
						channelId: createChannelID(request.channel_id),
						query: {
							limit: request.limit,
							before: request.before ? createMessageID(request.before) : undefined,
							after: request.after ? createMessageID(request.after) : undefined,
							around: request.around ? createMessageID(request.around) : undefined,
						},
					})),
					requestCache,
					includeSaved: ctx.req.valid('query').with_saved,
				}),
			);
		},
	);
	app.get(
		'/channels/:channel_id/messages/:message_id',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_GET),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		Validator('query', WithSavedQuery),
		OpenAPI({
			operationId: 'get_message',
			summary: 'Fetch a message',
			responseSchema: MessageResponseSchema,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Returns a single message in a channel.',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const user = ctx.get('user');
			const userId = user.id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const requestCache = ctx.get('requestCache');
			const messageRequestService = ctx.get('messageRequestService');
			return ctx.json(
				await messageRequestService.getMessage({
					viewer: viewerFromCtx(ctx),
					userId,
					channelId,
					messageId,
					requestCache,
					includeSaved: ctx.req.valid('query').with_saved && !user.isBot,
				}),
			);
		},
	);
	app.post(
		'/channels/:channel_id/messages',
		MultipartUploadRoute(),
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_CREATE),
		LoginRequired,
		Validator('param', ChannelIdParam),
		OpenAPI({
			operationId: 'send_message',
			summary: 'Send a message',
			responseSchema: MessageResponseSchema,
			requestSchema: MessageRequestSchema,
			requestFormSchema: MessageRequestSchema,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Sends a message to a channel.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const requestCache = ctx.get('requestCache');
			const messageRequestService = ctx.get('messageRequestService');
			const validatedData = await parseMessageRequestBody(ctx, user, channelId, MessageRequestSchema);
			const response = await messageRequestService.sendMessage({
				viewer: viewerFromCtx(ctx),
				user,
				channelId,
				data: validatedData as MessageRequest,
				requestCache,
			});
			return ctx.json(response);
		},
	);
	app.post(
		'/channels/:channel_id/attachments',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_ATTACHMENT_UPLOAD),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('json', PresignedAttachmentUploadRequest),
		OpenAPI({
			operationId: 'request_presigned_message_attachment_uploads',
			summary: 'Request presigned attachment upload URLs',
			responseSchema: PresignedAttachmentUploadResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Returns presigned URLs for uploading message attachments.',
		}),
		async (ctx) => {
			const clientIp = requireRequestClientIp(ctx);
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const {attachments} = ctx.req.valid('json');
			return ctx.json({
				attachments: await ctx.get('channelService').attachments.requestPresignedAttachmentUploadUrls({
					viewer: viewerFromCtx(ctx),
					userId: ctx.get('user').id,
					channelId,
					clientIp,
					attachments,
				}),
			});
		},
	);
	app.post(
		'/channels/:channel_id/attachments/complete',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_ATTACHMENT_UPLOAD),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('json', CompleteMultipartAttachmentUploadRequest),
		OpenAPI({
			operationId: 'complete_multipart_message_attachment_uploads',
			summary: 'Finalize multipart attachment uploads',
			responseSchema: CompleteMultipartAttachmentUploadResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Completes multipart attachment uploads so they can be attached to a message.',
		}),
		async (ctx) => {
			const clientIp = requireRequestClientIp(ctx);
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const {uploads} = ctx.req.valid('json');
			return ctx.json({
				uploads: await ctx.get('channelService').attachments.completeMultipartAttachmentUploads({
					viewer: viewerFromCtx(ctx),
					userId: ctx.get('user').id,
					channelId,
					clientIp,
					uploads,
				}),
			});
		},
	);
	app.post(
		'/channels/:channel_id/attachments/abort',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_ATTACHMENT_UPLOAD),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('json', AbortMultipartAttachmentUploadRequest),
		OpenAPI({
			operationId: 'abort_multipart_message_attachment_uploads',
			summary: 'Abort multipart attachment uploads',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Cancels multipart attachment uploads and discards their uploaded parts.',
		}),
		async (ctx) => {
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const {uploads} = ctx.req.valid('json');
			await ctx.get('channelService').attachments.abortMultipartAttachmentUploads({
				userId: ctx.get('user').id,
				channelId,
				uploads,
			});
			return ctx.body(null, 204);
		},
	);
	app.patch(
		'/channels/:channel_id/messages/:message_id',
		MultipartUploadRoute(),
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_UPDATE),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'edit_message',
			summary: 'Edit a message',
			responseSchema: MessageResponseSchema,
			requestSchema: MessageUpdateRequestSchema,
			requestFormSchema: MessageUpdateRequestSchema,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Edits an existing message.',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const user = ctx.get('user');
			const userId = user.id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const requestCache = ctx.get('requestCache');
			const messageRequestService = ctx.get('messageRequestService');
			if (!isPersonalNotesChannelId({userId, channelId})) {
				assertTierAllows(user, TierGatedActions.MESSAGE, NO_TIER_CONTEXT);
			}
			const validatedData = await parseMessageRequestBody(ctx, user, channelId, MessageUpdateRequestSchema);
			return ctx.json(
				await messageRequestService.editMessage({
					viewer: viewerFromCtx(ctx),
					userId,
					channelId,
					messageId,
					data: validatedData as MessageUpdateRequest,
					requestCache,
				}),
			);
		},
	);
	app.delete(
		'/channels/:channel_id/messages/ack',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_READ_STATE_DELETE),
		LoginRequired,
		Validator('param', ChannelIdParam),
		OpenAPI({
			operationId: 'clear_channel_read_state',
			summary: 'Clear channel read state',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			deprecated: true,
			description: 'Deprecated and has no effect.',
		}),
		async (ctx) => {
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/channels/:channel_id/messages/:message_id',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_DELETE),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'delete_message',
			summary: 'Delete a message',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Deletes a message.',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx.get('channelService').messages.deletion.deleteMessage({
				viewer: viewerFromCtx(ctx),
				userId,
				channelId,
				messageId,
				requestCache,
				auditLogReason,
			});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/channels/:channel_id/messages/:message_id/attachments/:attachment_id',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_DELETE),
		LoginRequired,
		Validator('param', ChannelIdMessageIdAttachmentIdParam),
		OpenAPI({
			operationId: 'delete_message_attachment',
			summary: 'Delete a message attachment',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Removes an attachment from a message without deleting the message.',
		}),
		async (ctx) => {
			const {channel_id, message_id, attachment_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const attachmentId = createAttachmentID(attachment_id);
			const requestCache = ctx.get('requestCache');
			await ctx.get('channelService').attachments.deleteAttachment({
				viewer: viewerFromCtx(ctx),
				userId,
				channelId,
				messageId: messageId,
				attachmentId,
				requestCache,
			});
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/channels/:channel_id/messages/bulk-delete',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_BULK_DELETE),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('json', BulkDeleteMessagesRequest),
		OpenAPI({
			operationId: 'bulk_delete_messages',
			summary: 'Bulk delete messages',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Deletes several messages in a channel at once.',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const messageIds = ctx.req.valid('json').message_ids.map(createMessageID);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx.get('channelService').messages.deletion.bulkDeleteMessages({
				viewer: viewerFromCtx(ctx),
				userId,
				channelId,
				messageIds,
				auditLogReason,
			});
			return ctx.body(null, 204);
		},
	);
	app.post(
		'/channels/:channel_id/messages/purge',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_PURGE),
		LoginRequired,
		Validator('param', ChannelIdParam),
		OpenAPI({
			operationId: 'purge_personal_notes_messages',
			summary: 'Purge all messages in personal notes',
			responseSchema: MessagePurgeResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: "Deletes every message in the current user's personal notes.",
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const {deletedCount} = await ctx
				.get('channelService')
				.messages.deletion.purgePersonalNotesMessages({viewer: viewerFromCtx(ctx), userId, channelId});
			return ctx.json({deleted_count: deletedCount});
		},
	);
	app.post(
		'/channels/:channel_id/messages/bulk-delete-mine',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_BULK_DELETE),
		LoginRequired,
		Validator('param', ChannelIdParam),
		SudoModeMiddleware,
		Validator('json', SudoVerificationSchema),
		OpenAPI({
			operationId: 'bulk_delete_my_messages_in_channel',
			summary: 'Bulk delete my messages in channel',
			responseSchema: null,
			statusCode: 202,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Deletes every message the current user sent in a channel and its threads.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const userId = user.id;
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const body = ctx.req.valid('json');
			await ctx
				.get('channelService')
				.channelData.operations.getChannel({viewer: viewerFromCtx(ctx), userId, channelId});
			await requireSudoMode(ctx, user, body);
			await ctx.get('channelService').userMessageDeletion.enqueueDeleteUserMessagesInScope(userId, {
				channelIds: [channelId],
			});
			return ctx.body(null, 202);
		},
	);
	app.post(
		'/channels/:channel_id/typing',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_TYPING),
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_TYPING_ALL_CHANNELS, {
			skipRouteLimit: async (ctx) => ctx.get('user')?.isBot === true,
		}),
		LoginRequired,
		Validator('param', ChannelIdParam),
		OpenAPI({
			operationId: 'indicate_typing',
			summary: 'Indicate typing activity',
			responseSchema: TypingCooldownResponse,
			statusCode: [200, 204],
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Shows other users in the channel that the current user is typing.',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const viewer = viewerFromCtx(ctx);
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			if (!isPersonalNotesChannelId({userId: user.id, channelId})) {
				assertTierAllows(user, TierGatedActions.TYPING, NO_TIER_CONTEXT);
			}
			const channelService = ctx.get('channelService');
			const auth = await channelService.interactions.startTyping({viewer, userId: user.id, channelId});
			const cooldown = await channelService.getTypingCooldown({user, viewer, auth});
			return cooldown ? ctx.json(cooldown, 200) : ctx.body(null, 204);
		},
	);
	app.post(
		'/channels/:channel_id/messages/:message_id/crosspost',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_CROSSPOST),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'crosspost_message',
			summary: 'Publish a message to following channels',
			responseSchema: MessageResponseSchema,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Publishes an announcement channel message to every channel that follows it.',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			assertAccountNotLimited(ctx.get('user'));
			assertTierAllows(ctx.get('user'), TierGatedActions.MESSAGE, NO_TIER_CONTEXT);
			return ctx.json(
				await ctx.get('messageRequestService').crosspostMessage({
					userId: ctx.get('user').id,
					viewer: viewerFromCtx(ctx),
					channelId: createChannelID(channel_id),
					messageId: createMessageID(message_id),
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
	app.get(
		'/channels/:channel_id/messages/:message_id/crosspost-source',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_CROSSPOST_SOURCE),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'get_message_crosspost_source',
			summary: 'Get the source community of a published message copy',
			responseSchema: CrosspostSourceResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Returns the guild a published message copy came from.',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			return ctx.json(
				await ctx.get('messageRequestService').getCrosspostSource({
					userId: ctx.get('user').id,
					viewer: viewerFromCtx(ctx),
					channelId: createChannelID(channel_id),
					messageId: createMessageID(message_id),
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
	app.post(
		'/channels/:channel_id/messages/:message_id/ack',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_MESSAGE_ACK),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', ChannelIdMessageIdParam),
		Validator('json', MessageAckRequest),
		OpenAPI({
			operationId: 'acknowledge_message',
			summary: 'Acknowledge a message',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
			description: 'Marks a message as read for the current user.',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const {mention_count: mentionCount, manual} = ctx.req.valid('json');
			await ctx.get('readStateService').ackMessage({
				userId,
				channelId,
				messageId,
				mentionCount: mentionCount ?? 0,
				manual,
				capable: readStateCapable(ctx),
			});
			return ctx.body(null, 204);
		},
	);
}
