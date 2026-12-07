// SPDX-License-Identifier: AGPL-3.0-or-later

import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import type {HonoApp} from '@app/api/types/HonoEnv';

export function VoiceP2pConnectionReportController(app: HonoApp) {
	app.post(
		'/voice/p2p/connection-reports',
		LoginRequired,
		OpenAPI({
			operationId: 'create_voice_p2p_connection_reports',
			summary: 'Report peer-to-peer connection outcomes',
			responseSchema: null,
			statusCode: 204,
			security: ['sessionToken'],
			tags: ['Voice'],
			deprecated: true,
			description: 'Deprecated. Stores nothing. Returns 204 No Content.',
		}),
		async (ctx) => {
			return ctx.body(null, 204);
		},
	);
}
