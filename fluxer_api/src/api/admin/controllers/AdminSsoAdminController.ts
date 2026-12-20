// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminPortOnlyMiddleware} from '@app/api/admin/AdminAccessGate';
import {signInWithAdminSso} from '@app/api/admin/AdminSsoSignIn';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminSsoSignInRequest, AdminSsoSignInResponse} from '@fluxer/schema/src/domains/admin/AdminSsoSchemas';

export function AdminSsoAdminController(app: HonoApp) {
	app.post(
		'/admin/sso/sign-in',
		AdminPortOnlyMiddleware,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_SSO_SIGN_IN),
		Validator('json', AdminSsoSignInRequest),
		OpenAPI({
			operationId: 'exchange_admin_sso_token',
			summary: 'Exchange admin SSO ID token',
			responseSchema: AdminSsoSignInResponse,
			statusCode: 200,
			security: [],
			tags: 'Admin',
			description: 'Exchanges an admin sign-on ID token for an admin panel access token.',
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			const result = await signInWithAdminSso(ctx, {
				authorizationHeader: ctx.req.header('authorization') ?? undefined,
				idToken: body.id_token,
				nonce: body.nonce,
			});
			return ctx.json(result);
		},
	);
}
