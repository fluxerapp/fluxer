// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHmac, randomBytes} from 'node:crypto';
import type {ApplicationID, UserID} from '@app/api/BrandedTypes';
import type {ApplicationRepository} from '@app/api/oauth/repositories/ApplicationRepository';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {canOwnerRunBots, isSignInRefused} from '@app/api/user/UserHelpers';
import {randomBase64Url} from '@app/api/utils/SecretHash';
import {hashStoredSecret, type StoredSecretVerifier} from '@app/api/utils/StoredSecret';

const VERIFIED_TOKEN_CACHE_LIMIT = 10_000;
const VERIFIED_TOKEN_CACHE_TTL_MS = 10 * 60 * 1000;

type BotTokenRejectionReason =
	| 'malformed'
	| 'unknown_application'
	| 'no_bot_token'
	| 'secret_mismatch'
	| 'owner_cannot_run_bots'
	| 'bot_sign_in_refused';

type BotTokenCheckResult = {ok: true; userId: UserID} | {ok: false; reason: BotTokenRejectionReason};

interface VerifiedTokenEntry {
	readonly valid: boolean;
	readonly expiresAt: number;
}

export class BotAuthService {
	private readonly verifiedTokenKey = randomBytes(32);
	private readonly verifiedTokens = new Map<string, VerifiedTokenEntry>();

	constructor(
		private readonly applicationRepository: ApplicationRepository,
		private readonly users: Pick<UserRepository, 'findUnique'>,
		private readonly storedSecrets: StoredSecretVerifier,
	) {}

	private parseBotToken(token: string): {
		applicationId: ApplicationID;
		secret: string;
	} | null {
		const parts = token.split('.');
		if (parts.length !== 2) {
			return null;
		}
		const [applicationIdStr, secret] = parts;
		if (!applicationIdStr || !secret) {
			return null;
		}
		try {
			const applicationId = BigInt(applicationIdStr) as ApplicationID;
			return {applicationId, secret};
		} catch {
			return null;
		}
	}

	async validateBotToken(token: string): Promise<UserID | null> {
		const result = await this.checkBotToken(token);
		return result.ok ? result.userId : null;
	}

	async checkBotToken(token: string): Promise<BotTokenCheckResult> {
		const parsed = this.parseBotToken(token);
		if (!parsed) {
			return {ok: false, reason: 'malformed'};
		}
		const {applicationId, secret} = parsed;
		const application = await this.applicationRepository.getApplication(applicationId);
		if (!application) {
			return {ok: false, reason: 'unknown_application'};
		}
		if (application.botUserId === null || !application.botTokenHash) {
			return {ok: false, reason: 'no_bot_token'};
		}
		const [isValid, owner, botUser] = await Promise.all([
			this.verifyBotSecret(applicationId, token, secret, application.botTokenHash),
			this.users.findUnique(application.ownerUserId),
			this.users.findUnique(application.botUserId),
		]);
		if (!isValid) return {ok: false, reason: 'secret_mismatch'};
		if (owner && !canOwnerRunBots(owner)) return {ok: false, reason: 'owner_cannot_run_bots'};
		if (botUser && isSignInRefused(botUser)) return {ok: false, reason: 'bot_sign_in_refused'};
		return {ok: true, userId: application.botUserId};
	}

	private async verifyBotSecret(
		applicationId: ApplicationID,
		token: string,
		secret: string,
		botTokenHash: string,
	): Promise<boolean> {
		const key = createHmac('sha256', this.verifiedTokenKey)
			.update(token)
			.update('\0')
			.update(botTokenHash)
			.digest('base64url');
		const now = Date.now();
		const cached = this.verifiedTokens.get(key);
		if (cached && cached.expiresAt > now) {
			this.verifiedTokens.delete(key);
			this.verifiedTokens.set(key, cached);
			return cached.valid;
		}
		const valid = await this.storedSecrets.matches(`bot_token:${applicationId}`, secret, botTokenHash);
		this.verifiedTokens.delete(key);
		this.verifiedTokens.set(key, {valid, expiresAt: now + VERIFIED_TOKEN_CACHE_TTL_MS});
		while (this.verifiedTokens.size > VERIFIED_TOKEN_CACHE_LIMIT) {
			const oldest = this.verifiedTokens.keys().next().value;
			if (oldest === undefined) break;
			this.verifiedTokens.delete(oldest);
		}
		return valid;
	}

	generateBotToken(applicationId: ApplicationID): {
		token: string;
		hash: string;
		preview: string;
	} {
		const secret = randomBase64Url(32);
		const hash = hashStoredSecret(secret);
		const preview = secret.slice(0, 8);
		const token = `${applicationId.toString()}.${secret}`;
		return {token, hash, preview};
	}
}
