// SPDX-License-Identifier: AGPL-3.0-or-later

import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getKVClient} from '@app/api/middleware/ServiceRegistry';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {
	countFluxerVoiceOutcomeReplaced,
	countFluxerVoiceOutcomeReport,
	fluxerVoiceOutcomeSeries,
} from '@app/api/voice/FluxerVoiceMetrics';
import {claimFluxerVoiceOutcomeReport} from '@app/api/voice/FluxerVoiceOutcomeClaim';
import {FluxerVoiceRouteGate} from '@app/api/voice/FluxerVoiceRouteGate';
import {VoiceFluxerVoiceOutcomeReportRequest} from '@fluxer/schema/src/domains/voice/VoiceFluxerVoiceOutcomeReportSchemas';

export function VoiceFluxerVoiceOutcomeReportController(app: HonoApp) {
	app.post(
		'/voice/fluxer-voice/outcome-reports',
		RateLimitMiddleware(RateLimitConfigs.VOICE_FLUXER_VOICE_OUTCOME_REPORTS),
		FluxerVoiceRouteGate,
		LoginRequired,
		DefaultUserOnly,
		Validator('json', VoiceFluxerVoiceOutcomeReportRequest),
		OpenAPI({
			operationId: 'create_voice_fluxer_voice_outcome_report',
			summary: 'Report how a voice session ended',
			description:
				'Records which voice engine a session ran on, why the desktop native engine was not used or stopped, how the session ended and how smooth it was. The report identifies the voice connection it is about, which must come from a Fluxer voice server grant given to the caller in the last 24 hours, and each connection is counted by how its session ended: a later report for the same connection replaces one that reported a failure, and a connection whose session ended cleanly takes no further report. It has no user content and no per-user audio levels, and Fluxer counts it by engine, reason, outcome and operating system with no connection or user in the counts.',
			requestSchema: VoiceFluxerVoiceOutcomeReportRequest,
			responseSchema: null,
			statusCode: 204,
			security: ['sessionToken'],
			tags: ['Voice'],
		}),
		async (ctx) => {
			const report = ctx.req.valid('json');
			const replaced = await claimFluxerVoiceOutcomeReport(
				getKVClient(),
				ctx.get('user').id,
				report,
				fluxerVoiceOutcomeSeries(report),
			);
			if (replaced !== null) countFluxerVoiceOutcomeReplaced(replaced);
			countFluxerVoiceOutcomeReport(report);
			return ctx.body(null, 204);
		},
	);
}
