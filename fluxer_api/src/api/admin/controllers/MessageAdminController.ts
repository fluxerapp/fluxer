// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead, recordAdminWrite} from '@app/api/admin/AdminAuditRecorder';
import {createChannelID, createMessageID, createUserID} from '@app/api/BrandedTypes';
import {enforcementActor} from '@app/api/enforcement/EnforcementActor';
import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {
	AdminChannelMessageListQuery,
	AdminMessageSearchQuery,
	AdminMessageSearchResponse,
	BrowseChannelResponse,
} from '@fluxer/schema/src/domains/admin/AdminMessageBrowseSchemas';
import {
	AdminMessageDeleteRequest,
	AdminMessageDetailQuery,
	AdminUserMessageDeleteQuery,
	AdminUserMessageDeleteRequest,
	AdminUserMessageShredPreviewRequest,
	AdminUserMessageShredRequest,
	DeleteAllUserMessagesResponse,
	MessageShredJobIdParam,
	MessageShredPreviewResponse,
	MessageShredResponse,
} from '@fluxer/schema/src/domains/admin/AdminMessageSchemas';
import {
	DeleteMessageResponse,
	LookupMessageResponse,
	MessageShredStatusResponse,
} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import {
	ChannelIdMessageIdParam,
	ChannelIdParam,
	UserIdParam,
} from '@fluxer/schema/src/domains/common/CommonParamSchemas';

export function MessageAdminController(app: HonoApp) {
	app.get(
		'/admin/messages',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_LOOKUP),
		Validator('query', AdminMessageSearchQuery),
		OpenAPI({
			operationId: 'search_admin_messages',
			summary: 'Search messages',
			description:
				'Searches the messages of a channel or looks up a single message. Requires the MESSAGE_LOOKUP permission.',
			responseSchema: AdminMessageSearchResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const query = ctx.req.valid('query');
			if (query.message_id != null) {
				const messageId = query.message_id;
				const response = await adminService.messageService.lookupMessage({
					channel_id: query.channel_id,
					message_id: messageId,
					context_limit: query.context_limit,
				});
				await recordAdminRead(ctx, {
					targetType: 'message',
					targetId: messageId,
					action: AdminAuditReadActions.SEARCH_MESSAGES,
					metadata: {
						mode: 'message',
						channel_id: query.channel_id,
						context_limit: query.context_limit,
						found: response.messages.some((message) => message.id === messageId.toString()),
						result_count: response.messages.length,
					},
				});
				return ctx.json(response);
			}
			if (query.attachment_id != null) {
				if (query.filename == null) {
					throw InputValidationError.fromCode('filename', ValidationErrorCodes.INVALID_FORMAT);
				}
				const response = await adminService.messageService.lookupMessageByAttachment({
					channel_id: query.channel_id,
					attachment_id: query.attachment_id,
					filename: query.filename,
					context_limit: query.context_limit,
				});
				await recordAdminRead(ctx, {
					targetType: 'channel',
					targetId: query.channel_id,
					action: AdminAuditReadActions.SEARCH_MESSAGES,
					metadata: {
						mode: 'attachment',
						attachment_id: query.attachment_id,
						message_id: response.message_id,
						context_limit: query.context_limit,
						found: response.message_id !== null,
						result_count: response.messages.length,
					},
				});
				return ctx.json(response);
			}
			const response = await adminService.messageService.searchChannelMessages({
				channel_id: query.channel_id,
				query: query.q ?? '',
				limit: query.limit,
			});
			await recordAdminRead(ctx, {
				targetType: 'channel',
				targetId: query.channel_id,
				action: AdminAuditReadActions.SEARCH_MESSAGES,
				metadata: {
					mode: 'search',
					has_query: query.q === undefined ? undefined : true,
					limit: query.limit,
					result_count: response.messages.length,
					total: response.total,
				},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/messages/shreds/:job_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_SHRED),
		Validator('param', MessageShredJobIdParam),
		OpenAPI({
			operationId: 'get_admin_message_shred',
			summary: 'Get message shred job',
			description: 'Returns the progress of a message shred job. Requires the MESSAGE_SHRED permission.',
			responseSchema: MessageShredStatusResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {job_id} = ctx.req.valid('param');
			const response = await adminService.messageShredService.getMessageShredStatus(job_id.toString());
			await recordAdminRead(ctx, {
				targetType: 'message_shred',
				targetId: 0n,
				action: AdminAuditReadActions.GET_MESSAGE_SHRED_STATUS,
				metadata: {job_id, status: response.status},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/channels/:channel_id/messages',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_LOOKUP),
		Validator('param', ChannelIdParam),
		Validator('query', AdminChannelMessageListQuery),
		OpenAPI({
			operationId: 'list_admin_channel_messages',
			summary: 'List channel messages',
			description: 'Lists the messages of a channel, newest first. Requires the MESSAGE_LOOKUP permission.',
			responseSchema: BrowseChannelResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {channel_id} = ctx.req.valid('param');
			const {limit, before, after} = ctx.req.valid('query');
			const response = await adminService.messageService.browseChannel({
				channel_id,
				before,
				after,
				limit,
			});
			await recordAdminRead(ctx, {
				targetType: 'channel',
				targetId: channel_id,
				action: AdminAuditReadActions.LIST_CHANNEL_MESSAGES,
				metadata: {
					limit,
					before,
					after,
					result_count: response.messages.length,
					has_more: response.has_more,
				},
			});
			return ctx.json(response);
		},
	);
	app.get(
		'/admin/channels/:channel_id/messages/:message_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_LOOKUP),
		Validator('param', ChannelIdMessageIdParam),
		Validator('query', AdminMessageDetailQuery),
		OpenAPI({
			operationId: 'get_admin_message',
			summary: 'Get message',
			description: 'Returns a message with the messages around it. Requires the MESSAGE_LOOKUP permission.',
			responseSchema: LookupMessageResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const {channel_id, message_id} = ctx.req.valid('param');
			const {context_limit} = ctx.req.valid('query');
			const response = await adminService.messageService.lookupMessage({
				channel_id,
				message_id,
				context_limit,
			});
			await recordAdminRead(ctx, {
				targetType: 'message',
				targetId: message_id,
				action: AdminAuditReadActions.GET_MESSAGE,
				metadata: {
					channel_id,
					context_limit,
					found: response.messages.some((message) => message.id === message_id.toString()),
					result_count: response.messages.length,
				},
			});
			return ctx.json(response);
		},
	);
	app.delete(
		'/admin/channels/:channel_id/messages/:message_id',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_DELETE),
		Validator('param', ChannelIdMessageIdParam),
		Validator('json', AdminMessageDeleteRequest),
		OpenAPI({
			operationId: 'delete_admin_message',
			summary: 'Delete message',
			description: 'Permanently deletes a single message and its attachments. Requires the MESSAGE_DELETE permission.',
			responseSchema: DeleteMessageResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const adminService = ctx.get('adminService');
			const adminUserId = ctx.get('adminUserId');
			const auditLogReason = ctx.get('auditLogReason');
			const {channel_id, message_id} = ctx.req.valid('param');
			return ctx.json(
				await adminService.messageService.deleteMessage(
					createChannelID(channel_id),
					createMessageID(message_id),
					ctx.req.valid('json'),
					adminUserId,
					auditLogReason,
				),
			);
		},
	);
	app.post(
		'/admin/users/:user_id/message-shreds/preview',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_SHRED),
		Validator('param', UserIdParam),
		Validator('json', AdminUserMessageShredPreviewRequest),
		OpenAPI({
			operationId: 'preview_admin_user_message_shred',
			summary: 'Preview a message shred',
			description:
				'Lists the messages a shred would remove, without removing them. Requires the MESSAGE_SHRED permission.',
			responseSchema: MessageShredPreviewResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {user_id} = ctx.req.valid('param');
			const body = ctx.req.valid('json');
			const preview = await ctx
				.get('adminService')
				.messageShredService.previewMessageShred(createUserID(user_id), body);
			await recordAdminWrite(ctx, {
				targetType: 'message_shred',
				targetId: user_id,
				action: 'preview_message_shred',
				metadata: {
					user_id,
					requested_entries: body.entries.length,
					message_count: preview.message_count,
					skipped_entries: preview.skipped.length,
				},
			});
			return ctx.json(preview);
		},
	);
	app.post(
		'/admin/users/:user_id/message-shreds',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_SHRED),
		Validator('param', UserIdParam),
		Validator('json', AdminUserMessageShredRequest),
		OpenAPI({
			operationId: 'shred_admin_user_messages',
			summary: 'Shred user messages',
			description: 'Queues deletion of selected messages from a user. Requires the MESSAGE_SHRED permission.',
			responseSchema: MessageShredResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {user_id} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.messageShredService.queueMessageShred(createUserID(user_id), ctx.req.valid('json'), enforcementActor(ctx)),
			);
		},
	);
	app.delete(
		'/admin/users/:user_id/messages',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_MESSAGE_OPERATION),
		requireAdminACL(AdminACLs.MESSAGE_DELETE_ALL),
		Validator('param', UserIdParam),
		Validator('query', AdminUserMessageDeleteQuery),
		Validator('json', AdminUserMessageDeleteRequest),
		OpenAPI({
			operationId: 'delete_admin_user_messages',
			summary: 'Delete all user messages',
			description:
				'Deletes or counts all messages from a user across every channel. Requires the MESSAGE_DELETE_ALL permission.',
			responseSchema: DeleteAllUserMessagesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
		}),
		async (ctx) => {
			const {user_id} = ctx.req.valid('param');
			return ctx.json(
				await ctx
					.get('adminService')
					.messageDeletionService.deleteAllUserMessages(
						createUserID(user_id),
						{dryRun: ctx.req.valid('query').dry_run, basis: ctx.req.valid('json').basis},
						enforcementActor(ctx),
					),
			);
		},
	);
}
