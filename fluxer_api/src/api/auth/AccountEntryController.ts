// SPDX-License-Identifier: AGPL-3.0-or-later

import {usesUsernameSignIn} from '@app/api/instance/AccountIdentityModeCache';
import {
	createCaptchaChallenge,
	EscalatingCaptchaMiddleware,
	verifyCaptchaToken,
} from '@app/api/middleware/CaptchaMiddleware';
import {LocalAuthMiddleware} from '@app/api/middleware/LocalAuthMiddleware';
import {getTrustedForwardedClientIp, RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {tierContextFrom} from '@app/api/user/AccountTier';
import {isJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {requireRequestClientIp} from '@app/api/utils/RequestClientIp';
import {requireRequestJsonBody} from '@app/api/utils/RequestJsonBody';
import {Validator} from '@app/api/Validator';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingAccessError} from '@fluxer/errors/src/domains/core/MissingAccessError';
import {
	AccountHandoffRedeemRequest,
	AccountHandoffRequest,
	AccountHandoffResponse,
	AuthRegisterSuccessResponse,
	CaptchaChallengeResponse,
	EmailCodeSendRequest,
	EmailCodeSendResponse,
	EmailCodeVerifyRequest,
	EmailCodeVerifyResponse,
	IdentifyRequest,
	IdentifyResponse,
} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import type {Context} from 'hono';

function captchaGate(ctx: Context<HonoEnv>) {
	return async (escalationSteps: number): Promise<void> => {
		await verifyCaptchaToken(ctx, escalationSteps);
	};
}

function requireTrustedClientIp(ctx: Context<HonoEnv>, bucket: string): string {
	const clientIp = getTrustedForwardedClientIp(ctx, bucket);
	if (!clientIp) throw new MissingAccessError();
	return clientIp;
}

async function handoffCaptchaSteps(ctx: Context<HonoEnv>): Promise<number> {
	const clientIp = requireTrustedClientIp(ctx, RateLimitConfigs.AUTH_REGISTER_HANDOFF.bucket);
	const body = await requireRequestJsonBody(ctx.req);
	const code = isJsonRecord(body) && typeof body.registration_url_code === 'string' ? body.registration_url_code : null;
	return await ctx.get('authRequestService').instantAccountChallengeSteps(ctx.req.raw, clientIp, code);
}

export function AccountEntryController(app: HonoApp) {
	app.post(
		'/auth/identify',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_IDENTIFY),
		Validator('json', IdentifyRequest),
		OpenAPI({
			operationId: 'identify_account',
			summary: 'Start signing in or signing up',
			responseSchema: IdentifyResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Looks up an email address or username and returns a ticket for signing in or signing up.',
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			const field = usesUsernameSignIn() ? 'login' : 'email';
			const identifier = body[field];
			if (!identifier) {
				throw InputValidationError.fromCode(
					field,
					field === 'login' ? ValidationErrorCodes.USERNAME_LENGTH_INVALID : ValidationErrorCodes.EMAIL_IS_REQUIRED,
				);
			}
			return ctx.json(
				await ctx.get('authRequestService').identify({
					identifier,
					deviceProof: body.device_proof,
					registrationUrlCode: body.registration_url_code,
					request: ctx.req.raw,
					clientIp: requireRequestClientIp(ctx),
					captcha: captchaGate(ctx),
				}),
			);
		},
	);
	app.post(
		'/auth/email-code/send',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_EMAIL_CODE_SEND),
		Validator('json', EmailCodeSendRequest),
		OpenAPI({
			operationId: 'send_email_code',
			summary: 'Send a sign-in or sign-up code',
			responseSchema: EmailCodeSendResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Emails a sign-in or sign-up code for an identify ticket.',
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			return ctx.json(
				await ctx.get('authRequestService').sendEmailCode({
					ticket: body.ticket,
					registrationUrlCode: body.registration_url_code,
					request: ctx.req.raw,
					clientIp: requireRequestClientIp(ctx),
					captcha: captchaGate(ctx),
				}),
			);
		},
	);
	app.post(
		'/auth/email-code/verify',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_EMAIL_CODE_VERIFY),
		Validator('json', EmailCodeVerifyRequest),
		OpenAPI({
			operationId: 'verify_email_code',
			summary: 'Finish signing in or signing up with a code',
			responseSchema: EmailCodeVerifyResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Verifies an emailed code to sign in or create an account.',
		}),
		async (ctx) => {
			return ctx.json(
				await ctx.get('authRequestService').verifyEmailCode({
					data: ctx.req.valid('json'),
					request: ctx.req.raw,
					clientIp: requireRequestClientIp(ctx),
					requestCache: ctx.get('requestCache'),
					tierContext: tierContextFrom(ctx),
					captcha: captchaGate(ctx),
				}),
			);
		},
	);
	app.get(
		'/auth/register/handoff/challenge',
		RateLimitMiddleware(RateLimitConfigs.AUTH_REGISTER_HANDOFF_CHALLENGE),
		OpenAPI({
			operationId: 'get_account_handoff_challenge',
			summary: 'Get the captcha challenge for creating an account from the website',
			responseSchema: CaptchaChallengeResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Returns the captcha challenge for starting an account on the website. Website server only.',
		}),
		async (ctx) => {
			const bucket = RateLimitConfigs.AUTH_REGISTER_HANDOFF_CHALLENGE.bucket;
			const clientIp = requireTrustedClientIp(ctx, bucket);
			const steps = await ctx.get('authRequestService').instantAccountChallengeSteps(ctx.req.raw, clientIp);
			ctx.header('Cache-Control', 'no-store');
			return ctx.json(await createCaptchaChallenge(ctx, steps));
		},
	);
	app.post(
		'/auth/register/handoff',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_REGISTER_HANDOFF),
		Validator('json', AccountHandoffRequest),
		EscalatingCaptchaMiddleware(handoffCaptchaSteps),
		OpenAPI({
			operationId: 'create_account_handoff',
			summary: 'Start an account from the website',
			responseSchema: AccountHandoffResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Starts an account from the website and returns a single-use code. Website server only.',
		}),
		async (ctx) => {
			const clientIp = requireTrustedClientIp(ctx, RateLimitConfigs.AUTH_REGISTER_HANDOFF.bucket);
			return ctx.json(
				await ctx.get('authRequestService').createAccountHandoff({data: ctx.req.valid('json'), clientIp}),
			);
		},
	);
	app.post(
		'/auth/register/handoff/redeem',
		LocalAuthMiddleware,
		RateLimitMiddleware(RateLimitConfigs.AUTH_ACCOUNT_HANDOFF_REDEEM),
		Validator('json', AccountHandoffRedeemRequest),
		OpenAPI({
			operationId: 'redeem_account_handoff',
			summary: 'Create the account started on the website',
			responseSchema: AuthRegisterSuccessResponse,
			statusCode: 200,
			security: [],
			tags: ['Auth'],
			description: 'Creates the account started on the website and signs in.',
		}),
		async (ctx) => {
			return ctx.json(
				await ctx.get('authRequestService').redeemHandoff({
					data: ctx.req.valid('json'),
					request: ctx.req.raw,
					requestCache: ctx.get('requestCache'),
					tierContext: tierContextFrom(ctx),
				}),
			);
		},
	);
}
