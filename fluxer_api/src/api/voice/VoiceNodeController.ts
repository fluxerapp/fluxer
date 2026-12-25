// SPDX-License-Identifier: AGPL-3.0-or-later

import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getFluxerVoiceRemovalOutbox, getKVClient, getVoiceServerHealth} from '@app/api/middleware/ServiceRegistry';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {parseUntrustedJson} from '@app/api/utils/LosslessJsonParser';
import {getRequestClientIp} from '@app/api/utils/RequestClientIp';
import {Validator} from '@app/api/Validator';
import {voiceOpsRuntime} from '@app/api/voice/ops/VoiceOpsHooks';
import {setVoiceOpsNodeCordon} from '@app/api/voice/ops/VoiceOpsNodeCordon';
import {VOICE_CONFIGURATION_CHANNEL} from '@app/api/voice/VoiceConstants';
import {VoiceJoinTokenRepository} from '@app/api/voice/VoiceJoinTokenRepository';
import {VOICE_NODE_PATH, VoiceNodeService} from '@app/api/voice/VoiceNodeService';
import {VoiceRepository} from '@app/api/voice/VoiceRepository';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {
	UpdateVoiceNodeRequest,
	VoiceJoinPreviewRequest,
	VoiceJoinPreviewResponse,
	VoiceJoinRequest,
	VoiceJoinResponse,
	VoiceNodeResponse,
} from '@fluxer/schema/src/domains/voice/VoiceNodeSchemas';
import type {Context} from 'hono';

const JOIN_CORDON_REASON = 'Joined with a join token, waiting for an admin to make it active';

function nodeService(ctx: Context<HonoEnv>): VoiceNodeService {
	const cache = ctx.get('apiContext').services.cache;
	return new VoiceNodeService({
		voiceRepository: new VoiceRepository(),
		joinTokenRepository: new VoiceJoinTokenRepository(),
		auditService: ctx.get('adminService').auditService,
		health: getVoiceServerHealth(),
		publish: (message) => cache.publish(VOICE_CONFIGURATION_CHANNEL, message),
		kv: getKVClient(),
		markStopping: (server) => getVoiceServerHealth()?.markStopping(server),
		evacuate: async (server, stopGraceMs) =>
			(await voiceOpsRuntime()?.nodeStopping(server, stopGraceMs)) ?? {evacuating: false, jobId: null},
		replayRevocations: async (server) => (await getFluxerVoiceRemovalOutbox()?.replay(server)) ?? null,
		fluxerVoiceEnabled: async () => (await getInstanceConfigRepository().getFluxerVoiceConfig()).enabled,
		cordon: (server, actor) => setVoiceOpsNodeCordon(server, true, actor, JOIN_CORDON_REASON),
	});
}

function parseNodeBody(text: string): UpdateVoiceNodeRequest {
	let value: unknown;
	try {
		value = text === '' ? {} : parseUntrustedJson(text);
	} catch {
		throw InputValidationError.create('body', 'The body is not JSON');
	}
	const parsed = UpdateVoiceNodeRequest.safeParse(value);
	if (!parsed.success) {
		throw InputValidationError.createMultiple(
			parsed.error.issues.map((issue) => ({path: issue.path.join('.') || 'body', message: issue.message})),
		);
	}
	return parsed.data;
}

export function VoiceNodeController(app: HonoApp) {
	app.post(
		'/voice/join/preview',
		RateLimitMiddleware(RateLimitConfigs.VOICE_JOIN),
		Validator('json', VoiceJoinPreviewRequest),
		OpenAPI({
			operationId: 'preview_voice_join',
			summary: 'Preview joining a voice server',
			description: 'Shows what a voice server would get from a join token without using it.',
			requestSchema: VoiceJoinPreviewRequest,
			responseSchema: VoiceJoinPreviewResponse,
			statusCode: 200,
			security: [],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const service = nodeService(ctx);
			const row = await service.authenticateJoin(ctx.req.header('Authorization'));
			return ctx.json(await service.preview(row, ctx.req.valid('json'), getRequestClientIp(ctx)));
		},
	);
	app.post(
		'/voice/join',
		RateLimitMiddleware(RateLimitConfigs.VOICE_JOIN),
		Validator('json', VoiceJoinRequest),
		OpenAPI({
			operationId: 'create_voice_join',
			summary: 'Join a voice server to the instance',
			description: 'Registers a new voice server with a join token.',
			requestSchema: VoiceJoinRequest,
			responseSchema: VoiceJoinResponse,
			statusCode: 200,
			security: [],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const service = nodeService(ctx);
			const row = await service.authenticateJoin(ctx.req.header('Authorization'));
			return ctx.json(await service.join(row, ctx.req.valid('json'), getRequestClientIp(ctx)));
		},
	);
	app.get(
		VOICE_NODE_PATH,
		RateLimitMiddleware(RateLimitConfigs.VOICE_NODE),
		OpenAPI({
			operationId: 'get_voice_node',
			summary: 'Get the calling voice server',
			description: 'Returns the voice server that signed the request.',
			responseSchema: VoiceNodeResponse,
			statusCode: 200,
			security: [],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const service = nodeService(ctx);
			const server = await service.authenticateNode(ctx.req.header('Authorization'), 'GET', '');
			return ctx.json(service.describe(server));
		},
	);
	app.patch(
		VOICE_NODE_PATH,
		RateLimitMiddleware(RateLimitConfigs.VOICE_NODE),
		OpenAPI({
			operationId: 'update_voice_node',
			summary: 'Update the calling voice server',
			description:
				'Updates the voice server that signed the request. stopping marks it draining and down until it sends draining false again, so rejoins of its rooms go to another server. With evacuate and stop_grace_ms, when the features list evacuate, the API answers 202 and keeps the server up while it moves its calls to other servers.',
			requestSchema: UpdateVoiceNodeRequest,
			responseSchema: VoiceNodeResponse,
			statusCode: 200,
			security: [],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const service = nodeService(ctx);
			const text = await ctx.req.text();
			const server = await service.authenticateNode(ctx.req.header('Authorization'), 'PATCH', text);
			const result = await service.updateNode(server, parseNodeBody(text));
			return ctx.json(result.node, result.evacuating ? 202 : 200);
		},
	);
	app.delete(
		VOICE_NODE_PATH,
		RateLimitMiddleware(RateLimitConfigs.VOICE_NODE),
		OpenAPI({
			operationId: 'delete_voice_node',
			summary: 'Remove the calling voice server',
			description: 'Removes the voice server that signed the request.',
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const service = nodeService(ctx);
			const server = await service.authenticateNode(ctx.req.header('Authorization'), 'DELETE', '');
			await service.remove(server);
			return ctx.body(null, 204);
		},
	);
}
