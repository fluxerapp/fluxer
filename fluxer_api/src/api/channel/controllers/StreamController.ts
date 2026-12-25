// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID} from '@app/api/BrandedTypes';
import {viewerFromCtx} from '@app/api/experiment/ChannelThreadsGate';
import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {requireRequestClientIp} from '@app/api/utils/RequestClientIp';
import {Validator} from '@app/api/Validator';
import {fluxerVoiceEnabledNow} from '@app/api/voice/FluxerVoiceActivation';
import {STREAM_PREVIEW_CONTENT_TYPE_E2EE} from '@fluxer/constants/src/StreamConstants';
import {
	StreamPreviewResponse,
	StreamPreviewUploadBodySchema,
	StreamPreviewUploadUrlBodySchema,
	StreamPreviewUploadUrlResponseSchema,
	StreamUpdateBodySchema,
} from '@fluxer/schema/src/domains/channel/ChannelRequestSchemas';
import {StreamKeyParam} from '@fluxer/schema/src/domains/common/CommonParamSchemas';

export function StreamController(app: HonoApp) {
	app.patch(
		'/streams/:stream_key/stream',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_STREAM_UPDATE),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', StreamUpdateBodySchema),
		Validator('param', StreamKeyParam),
		OpenAPI({
			operationId: 'update_stream_region',
			summary: 'Update stream region',
			description: 'Changes the media server region of an active stream.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const {region} = ctx.req.valid('json');
			const streamKey = ctx.req.valid('param').stream_key;
			await ctx
				.get('streamService')
				.updateStreamRegion({viewer: viewerFromCtx(ctx), streamKey, region, userId: user.id});
			return ctx.body(null, 204);
		},
	);
	app.get(
		'/streams/:stream_key/preview',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_STREAM_PREVIEW_GET),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', StreamKeyParam),
		OpenAPI({
			operationId: 'get_stream_preview',
			summary: 'Get stream preview image',
			description:
				"Returns the current preview image of a stream. The preview of an end-to-end encrypted stream is sealed with the call's group keys and is only returned when the Accept header lists application/vnd.fluxer.stream-preview.",
			responseSchema: StreamPreviewResponse,
			responseContentType: 'image/*',
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const streamKey = ctx.req.valid('param').stream_key;
			const acceptsSealed = (ctx.req.header('accept') ?? '')
				.split(',')
				.some((entry) => entry.split(';', 1)[0]?.trim().toLowerCase() === STREAM_PREVIEW_CONTENT_TYPE_E2EE);
			const preview = await ctx
				.get('streamService')
				.getPreview({viewer: viewerFromCtx(ctx), streamKey, userId: user.id, acceptsSealed});
			if (!preview) {
				return ctx.body(null, 404);
			}
			const payload: ArrayBuffer = preview.body.slice().buffer;
			const headers = {
				'Content-Type': preview.contentType,
				...(fluxerVoiceEnabledNow() && {Vary: 'Accept'}),
				'Cache-Control': 'no-store, private',
				Pragma: 'no-cache',
			};
			return ctx.newResponse(payload, 200, headers);
		},
	);
	app.post(
		'/streams/:stream_key/preview/upload-url',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_STREAM_PREVIEW_UPLOAD_URL),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', StreamPreviewUploadUrlBodySchema),
		Validator('param', StreamKeyParam),
		OpenAPI({
			operationId: 'create_stream_preview_upload_url',
			summary: 'Create stream preview upload URL',
			description: 'Creates an upload URL for the preview image of a stream.',
			responseSchema: StreamPreviewUploadUrlResponseSchema,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const {channel_id, content_type} = ctx.req.valid('json');
			const streamKey = ctx.req.valid('param').stream_key;
			const clientIp = requireRequestClientIp(ctx);
			const response = await ctx.get('streamService').createPreviewUploadUrl({
				viewer: viewerFromCtx(ctx),
				streamKey,
				channelId: createChannelID(channel_id),
				userId: user.id,
				contentType: content_type,
				clientIp,
			});
			return ctx.json(response, 200);
		},
	);
	app.post(
		'/streams/:stream_key/preview',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_STREAM_PREVIEW_POST),
		LoginRequired,
		DefaultUserOnly,
		Validator('json', StreamPreviewUploadBodySchema),
		Validator('param', StreamKeyParam),
		OpenAPI({
			operationId: 'upload_stream_preview',
			summary: 'Upload stream preview image',
			description: 'Uploads a preview image for a stream.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const {thumbnail, channel_id, content_type} = ctx.req.valid('json');
			const streamKey = ctx.req.valid('param').stream_key;
			await ctx.get('streamService').uploadPreview({
				viewer: viewerFromCtx(ctx),
				streamKey,
				channelId: createChannelID(channel_id),
				userId: user.id,
				thumbnail,
				contentType: content_type,
			});
			return ctx.body(null, 204);
		},
	);
	app.delete(
		'/streams/:stream_key/preview',
		RateLimitMiddleware(RateLimitConfigs.CHANNEL_STREAM_PREVIEW_DELETE),
		LoginRequired,
		DefaultUserOnly,
		Validator('param', StreamKeyParam),
		OpenAPI({
			operationId: 'delete_stream_preview',
			summary: 'Delete stream preview image',
			description: 'Removes the preview image of a stream.',
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Channels',
		}),
		async (ctx) => {
			const user = ctx.get('user');
			const streamKey = ctx.req.valid('param').stream_key;
			await ctx.get('streamService').deletePreview({viewer: viewerFromCtx(ctx), streamKey, userId: user.id});
			return ctx.body(null, 204);
		},
	);
}
