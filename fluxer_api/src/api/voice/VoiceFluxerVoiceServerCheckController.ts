// SPDX-License-Identifier: AGPL-3.0-or-later

import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getKVClient, getVoiceServerHealth, getVoiceTopology} from '@app/api/middleware/ServiceRegistry';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {FluxerVoiceRouteGate} from '@app/api/voice/FluxerVoiceRouteGate';
import {checkFluxerVoiceServer} from '@app/api/voice/FluxerVoiceServerCheck';
import {VoiceOpsConnGrants} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {
	VoiceFluxerVoiceServerCheckRequest,
	VoiceFluxerVoiceServerCheckResponse,
} from '@fluxer/schema/src/domains/voice/VoiceFluxerVoiceServerCheckSchemas';

export function VoiceFluxerVoiceServerCheckController(app: HonoApp) {
	app.post(
		'/voice/fluxer-voice/server-checks',
		RateLimitMiddleware(RateLimitConfigs.VOICE_FLUXER_VOICE_SERVER_CHECKS),
		FluxerVoiceRouteGate,
		LoginRequired,
		DefaultUserOnly,
		Validator('json', VoiceFluxerVoiceServerCheckRequest),
		OpenAPI({
			operationId: 'create_voice_fluxer_voice_server_check',
			summary: 'Check whether a voice server is up',
			description:
				'Checks the health of the Fluxer voice server a voice connection is resuming to, within one second, so a client whose resume does not open can distinguish a slow server from one that is gone. A server found down is no longer used for new placements, so a rejoin goes to another server. The connection must come from a Fluxer voice server grant given to the caller in the last 24 hours, and the endpoint must be the server that grant placed it on, the server that last reported it joined, or a server it was given a Go Live stream connection on in the last 24 hours. The check changes nothing about the connection or its voice state.',
			requestSchema: VoiceFluxerVoiceServerCheckRequest,
			responseSchema: VoiceFluxerVoiceServerCheckResponse,
			statusCode: 200,
			security: ['sessionToken'],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const status = await checkFluxerVoiceServer(
				{
					grants: new VoiceOpsConnGrants(getKVClient()),
					servers: () => getVoiceTopology()?.listFluxerVoiceServers() ?? [],
					health: getVoiceServerHealth(),
				},
				ctx.get('user').id,
				ctx.req.valid('json'),
			);
			return ctx.json({status} satisfies VoiceFluxerVoiceServerCheckResponse);
		},
	);
}
