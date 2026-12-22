// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID, createMessageID, createUserID} from '@app/api/BrandedTypes';
import {isPersonalNotesChannelId} from '@app/api/channel/services/PersonalNotesChannelRepair';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import {THREAD_FEATURE_CHANNEL_TYPES, userViewerActive, viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {chargeRouteRateLimit, RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {RequestBodyLimit} from '@app/api/middleware/RequestBodyLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import {readStateCapable} from '@app/api/read_state/ReadStateChannelMeta';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {assertTierAllows, NO_TIER_CONTEXT} from '@app/api/user/AccountTier';
import {Validator} from '@app/api/Validator';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InvalidChannelTypeError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {
	ChannelIdMessageIdAnswerIdParam,
	ChannelIdMessageIdEmojiParam,
	ChannelIdMessageIdEmojiTargetIdParam,
	ChannelIdMessageIdParam,
	ChannelIdParam,
	SessionIdQuerySchema,
} from '@fluxer/schema/src/domains/common/CommonParamSchemas';
import {
	ChannelPinsQuerySchema,
	ReactionUsersQuerySchema,
} from '@fluxer/schema/src/domains/message/MessageRequestSchemas';
import {
	ChannelPinsResponse,
	MessageResponseSchema,
	PollAnswerVotersResponse,
	ReactionUsersListResponse,
	ReactionUsersPageResponse,
} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {PollVoteRequest} from '@fluxer/schema/src/domains/message/PollSchemas';
import type {Context} from 'hono';

const POLL_VOTE_MAX_BODY_BYTES = 1024;

function fetchReactionUsers(
	ctx: Context<HonoEnv>,
	{channel_id, message_id, emoji}: ChannelIdMessageIdEmojiParam,
	{limit, after}: ReactionUsersQuerySchema,
) {
	return ctx.get('channelService').interactions.getUsersForReaction({
		viewer: viewerFromCtx(ctx),
		userId: ctx.get('user').id,
		channelId: createChannelID(channel_id),
		messageId: createMessageID(message_id),
		emoji,
		limit,
		after: after ? createUserID(after) : undefined,
	});
}

export function MessageInteractionController(app: HonoApp) {
	app.get(
		'/channels/:channel_id/messages/pins',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_PINS),
		LoginRequired,
		Validator('param', ChannelIdParam),
		Validator('query', ChannelPinsQuerySchema),
		OpenAPI({
			operationId: 'list_pinned_messages',
			summary: 'List pinned messages',
			description: 'Lists the pinned messages in a channel.',
			responseSchema: ChannelPinsResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const {limit, before, with_saved} = ctx.req.valid('query');
			return ctx.json(
				await ctx.get('channelService').interactions.getChannelPins({
					viewer: viewerFromCtx(ctx),
					userId: user.id,
					channelId,
					limit,
					beforeTimestamp: before,
					includeSaved: with_saved && !user.isBot,
				}),
			);
		},
	);
	app.post(
		'/channels/:channel_id/pins/ack',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_PINS),
		LoginRequired,
		Validator('param', ChannelIdParam),
		OpenAPI({
			operationId: 'acknowledge_pins',
			summary: 'Acknowledge new pin notifications',
			description: 'Marks the pins in a channel as seen.',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const userId = ctx.get('user').id;
			const channelId = createChannelID(ctx.req.valid('param').channel_id);
			const channelService = ctx.get('channelService');
			const channel = await channelService.channelData.operations.getChannelSystem(channelId);
			if (channel && THREAD_FEATURE_CHANNEL_TYPES.has(channel.type)) {
				const viewer = viewerFromCtx(ctx);
				if (channel.guildId === null || !userViewerActive(viewer)) {
					return ctx.body(null, 204);
				}
				if (channel.isThreadOnly()) {
					throw new InvalidChannelTypeError();
				}
				await channelService.channelData.auth.getChannelAuthenticated({
					userId,
					channelId,
					viewer,
					skipNsfwValidation: true,
				});
			}
			const timestamp = channel?.lastPinTimestamp;
			if (timestamp != null) {
				await ctx.get('readStateService').ackPins({
					userId,
					channelId,
					timestamp,
					capable: readStateCapable(ctx),
					channel,
				});
			}
			return ctx.body(null, 204);
		},
	);
	app.put(
		'/channels/:channel_id/pins/:message_id',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_PINS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'pin_message',
			summary: 'Pin a message',
			description: 'Pins a message in a channel.',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const requestCache = ctx.get('requestCache');
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx.get('channelService').interactions.pinMessage({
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
		'/channels/:channel_id/pins/:message_id',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_PINS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'unpin_message',
			summary: 'Unpin a message',
			description: 'Unpins a message in a channel.',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const auditLogReason = ctx.get('auditLogReason') ?? null;
			await ctx.get('channelService').interactions.unpinMessage({
				viewer: viewerFromCtx(ctx),
				userId,
				channelId,
				messageId,
				auditLogReason,
			});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/channels/:channel_id/messages/:message_id/reactions/:emoji',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_REACTIONS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdEmojiParam),
		Validator('query', ReactionUsersQuerySchema),
		OpenAPI({
			operationId: 'list_reaction_users',
			summary: 'List users who reacted with emoji',
			description: 'Lists the users who reacted to a message with an emoji.',
			responseSchema: ReactionUsersListResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const result = await fetchReactionUsers(ctx, ctx.req.valid('param'), ctx.req.valid('query'));
			ctx.header('X-Has-More', result.has_more ? 'true' : 'false');
			if (result.next_after !== null) {
				ctx.header('X-Next-After', result.next_after);
			}
			return ctx.json(result.users, 200);
		},
	);
	app.get(
		'/channels/:channel_id/messages/:message_id/reactions/:emoji/users',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_REACTIONS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdEmojiParam),
		Validator('query', ReactionUsersQuerySchema),
		OpenAPI({
			operationId: 'list_reaction_users_v2',
			summary: 'List users who reacted with emoji',
			description: 'Lists the users who reacted to a message with an emoji, with a pagination cursor.',
			responseSchema: ReactionUsersPageResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const result = await fetchReactionUsers(ctx, ctx.req.valid('param'), ctx.req.valid('query'));
			return ctx.json(
				{
					items: result.users,
					has_more: result.has_more,
					next_after: result.next_after,
				},
				200,
			);
		},
	);
	app.put(
		'/channels/:channel_id/messages/:message_id/reactions/:emoji/@me',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_REACTIONS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdEmojiParam),
		Validator('query', SessionIdQuerySchema),
		OpenAPI({
			operationId: 'add_reaction',
			summary: 'Add reaction to message',
			description: 'Adds an emoji reaction to a message.',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const {channel_id, message_id, emoji} = ctx.req.valid('param');
			const user = ctx.get('user');
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const sessionId = ctx.req.valid('query').session_id;
			const requestCache = ctx.get('requestCache');
			if (!isPersonalNotesChannelId({userId: user.id, channelId})) {
				assertTierAllows(user, TierGatedActions.REACTION, NO_TIER_CONTEXT);
			}
			if (!user.isBot && user.id !== SYSTEM_USER_ID && !(user.flags & UserFlags.HAS_SESSION_STARTED)) {
				throw InputValidationError.fromCode('emoji', ValidationErrorCodes.MUST_START_SESSION_BEFORE_SENDING);
			}
			await ctx.get('channelService').interactions.addReaction({
				viewer: viewerFromCtx(ctx),
				userId: user.id,
				sessionId,
				channelId,
				messageId,
				emoji,
				requestCache,
			});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/channels/:channel_id/messages/:message_id/reactions/:emoji/@me',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_REACTIONS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdEmojiParam),
		Validator('query', SessionIdQuerySchema),
		OpenAPI({
			operationId: 'remove_own_reaction',
			summary: 'Remove own reaction from message',
			description: "Removes the current user's emoji reaction from a message.",
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const {channel_id, message_id, emoji} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const sessionId = ctx.req.valid('query').session_id;
			await ctx.get('channelService').interactions.removeOwnReaction({
				viewer: viewerFromCtx(ctx),
				userId,
				sessionId,
				channelId,
				messageId,
				emoji,
			});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/channels/:channel_id/messages/:message_id/reactions/:emoji/:target_id',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_REACTIONS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdEmojiTargetIdParam),
		Validator('query', SessionIdQuerySchema),
		OpenAPI({
			operationId: 'remove_reaction',
			summary: 'Remove reaction from message',
			description: "Removes another user's emoji reaction from a message.",
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const {channel_id, message_id, emoji, target_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const targetId = createUserID(target_id);
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			const sessionId = ctx.req.valid('query').session_id;
			await ctx.get('channelService').interactions.removeReaction({
				viewer: viewerFromCtx(ctx),
				userId,
				sessionId,
				channelId,
				messageId,
				emoji,
				targetId,
			});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/channels/:channel_id/messages/:message_id/reactions/:emoji',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_REACTIONS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdEmojiParam),
		OpenAPI({
			operationId: 'remove_all_reactions_for_emoji',
			summary: 'Remove all reactions with emoji',
			description: 'Removes every reaction with an emoji from a message.',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const {channel_id, message_id, emoji} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			await ctx
				.get('channelService')
				.interactions.removeAllReactionsForEmoji({viewer: viewerFromCtx(ctx), userId, channelId, messageId, emoji});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/channels/:channel_id/messages/:message_id/reactions',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_REACTIONS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'remove_all_reactions',
			summary: 'Remove all reactions from message',
			description: 'Removes every reaction from a message.',
			responseSchema: null,
			statusCode: 204,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const userId = ctx.get('user').id;
			const channelId = createChannelID(channel_id);
			const messageId = createMessageID(message_id);
			await ctx
				.get('channelService')
				.interactions.removeAllReactions({viewer: viewerFromCtx(ctx), userId, channelId, messageId});
			return ctx.body(null, 204);
		},
	);
	app.put(
		'/channels/:channel_id/polls/:message_id/answers/@me',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_POLL_VOTES),
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_POLL_MESSAGE_VOTES),
		LoginRequired,
		RequestBodyLimit(POLL_VOTE_MAX_BODY_BYTES),
		Validator('param', ChannelIdMessageIdParam),
		Validator('query', SessionIdQuerySchema),
		Validator('json', PollVoteRequest),
		OpenAPI({
			operationId: 'set_poll_votes',
			summary: 'Vote on a poll',
			description: 'Replaces your votes on a poll. An empty list removes them.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			const user = ctx.get('user');
			const channelId = createChannelID(channel_id);
			if (!isPersonalNotesChannelId({userId: user.id, channelId})) {
				assertTierAllows(user, TierGatedActions.POLL_VOTE, NO_TIER_CONTEXT);
			}
			if (!user.isBot && user.id !== SYSTEM_USER_ID && !(user.flags & UserFlags.HAS_SESSION_STARTED)) {
				throw InputValidationError.fromCode('answer_ids', ValidationErrorCodes.MUST_START_SESSION_BEFORE_SENDING);
			}
			await ctx.get('channelService').interactions.setPollVotes({
				user,
				viewer: viewerFromCtx(ctx),
				sessionId: ctx.req.valid('query').session_id,
				channelId,
				messageId: createMessageID(message_id),
				answerIds: ctx.req.valid('json').answer_ids,
				chargeVoteEvents: (count) => chargeRouteRateLimit(ctx, RateLimitConfigs.CHANNEL_POLL_VOTE_EVENTS, count),
			});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/channels/:channel_id/polls/:message_id/answers/:answer_id',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_POLL_VOTERS),
		LoginRequired,
		Validator('param', ChannelIdMessageIdAnswerIdParam),
		Validator('query', ReactionUsersQuerySchema),
		OpenAPI({
			operationId: 'list_poll_answer_voters',
			summary: 'List voters for a poll answer',
			description:
				'Returns the users who voted for a poll answer. It fails with MISSING_PERMISSIONS while results_visibility hides the counts from you. On an anonymous poll it works only when moderators_see_votes is true and you have SEE_VOTES_ON_ANONYMOUS_POLLS in the channel, and fails with MISSING_PERMISSIONS for everyone else.',
			responseSchema: PollAnswerVotersResponse,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
		}),
		async (ctx) => {
			const {channel_id, message_id, answer_id} = ctx.req.valid('param');
			const {limit, after} = ctx.req.valid('query');
			const page = await ctx.get('channelService').interactions.getPollVoters({
				userId: ctx.get('user').id,
				viewer: viewerFromCtx(ctx),
				channelId: createChannelID(channel_id),
				messageId: createMessageID(message_id),
				answerId: answer_id,
				limit,
				after: after ? createUserID(after) : undefined,
			});
			return ctx.json({users: page.users}, 200);
		},
	);
	app.post(
		'/channels/:channel_id/polls/:message_id/expire',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_POLL_EXPIRE),
		LoginRequired,
		Validator('param', ChannelIdMessageIdParam),
		OpenAPI({
			operationId: 'end_poll',
			summary: 'End a poll now',
			description: 'Ends a poll you sent before it expires.',
			responseSchema: MessageResponseSchema,
			statusCode: 200,
			security: ['botToken', 'bearerToken', 'sessionToken'],
			tags: ['Channels', 'Messages'],
		}),
		async (ctx) => {
			const {channel_id, message_id} = ctx.req.valid('param');
			return ctx.json(
				await ctx.get('messageRequestService').endPoll({
					userId: ctx.get('user').id,
					viewer: viewerFromCtx(ctx),
					channelId: createChannelID(channel_id),
					messageId: createMessageID(message_id),
					requestCache: ctx.get('requestCache'),
				}),
			);
		},
	);
}
