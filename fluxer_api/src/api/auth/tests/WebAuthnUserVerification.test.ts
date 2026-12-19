// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	createAuthHarness,
	createTestAccount,
	type LoginMfaResponse,
	loginUser,
	type TestAccount,
} from '@app/api/auth/tests/AuthTestUtils';
import {
	createAuthenticationResponse,
	createSudoWebAuthnBody,
	createWebAuthnDevice,
	registerWebAuthnCredential,
	setWebAuthnTwoFactor,
	type WebAuthnAuthenticationOptions,
	type WebAuthnDevice,
} from '@app/api/auth/tests/WebAuthnTestUtils';
import {Config} from '@app/api/Config';
import type {ApiTestHarness} from '@app/api/test/ApiTestHarness';
import {HTTP_STATUS} from '@app/api/test/TestConstants';
import {createBuilder, createBuilderWithoutAuth} from '@app/api/test/TestRequestBuilder';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {afterAll, afterEach, beforeAll, beforeEach, describe, expect, it} from 'vitest';

describe('WebAuthn user verification', () => {
	let harness: ApiTestHarness;
	let account: TestAccount;
	let device: WebAuthnDevice;
	beforeAll(async () => {
		harness = await createAuthHarness();
	});
	beforeEach(async () => {
		await harness.reset();
		account = await createTestAccount(harness);
		device = createWebAuthnDevice();
		device.origin = Config.auth.passkeys.allowedOrigins[0]!;
		Config.dev.testModeEnabled = false;
		await registerWebAuthnCredential(harness, account.token, device, () => ({password: account.password}));
	});
	afterEach(() => {
		Config.dev.testModeEnabled = true;
	});
	afterAll(async () => {
		await harness?.shutdown();
	});

	it('requires user verification for a sudo passkey proof', async () => {
		const error = await createBuilder(harness, account.token)
			.post('/users/@me/disable')
			.body(await createSudoWebAuthnBody(harness, account.token, device, {userVerified: false}))
			.expect(HTTP_STATUS.BAD_REQUEST, 'INVALID_FORM_BODY')
			.execute();
		expect(error).toMatchObject({errors: [{path: 'mfa_code', code: ValidationErrorCodes.INVALID_MFA_CODE}]});
		await createBuilder(harness, account.token)
			.post('/users/@me/disable')
			.body(await createSudoWebAuthnBody(harness, account.token, device))
			.expect(HTTP_STATUS.NO_CONTENT)
			.execute();
	});

	it('accepts a passkey without user verification as the second factor at password login', async () => {
		await setWebAuthnTwoFactor(harness, account.token, true, {password: account.password});
		// Password sign-in asks for a captcha outside test mode.
		Config.dev.testModeEnabled = true;
		const {ticket} = (await loginUser(harness, {email: account.email, password: account.password})) as LoginMfaResponse;
		Config.dev.testModeEnabled = false;
		const options = await createBuilderWithoutAuth<WebAuthnAuthenticationOptions>(harness)
			.post('/auth/login/mfa/webauthn/authentication-options')
			.body({ticket})
			.execute();
		await createBuilderWithoutAuth(harness)
			.post('/auth/login/mfa/webauthn')
			.body({
				response: createAuthenticationResponse(device, options, {userVerified: false}),
				challenge: options.challenge,
				ticket,
			})
			.expect(HTTP_STATUS.OK)
			.execute();
	});
});
