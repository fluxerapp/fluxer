// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomInt, timingSafeEqual} from 'node:crypto';
import type {AdminApiKeyRepository} from '@app/api/admin/repositories/AdminApiKeyRepository';
import type {UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import {Logger} from '@app/api/Logger';
import {requireGrantedAdminACLs} from '@app/api/middleware/AdminMiddleware';
import type {AdminApiKey} from '@app/api/models/AdminApiKey';
import type {StoredSecretVerifier} from '@app/api/utils/StoredSecret';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {AdminApiKeyNotFoundError} from '@fluxer/errors/src/domains/admin/AdminApiKeyNotFoundError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import type {CreateAdminApiKeyRequest, UpdateAdminApiKeyRequest} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import {ms} from 'itty-time';

const ADMIN_KEY_PREFIX = 'fa_';
const RANDOM_KEY_LENGTH = 32;
const CHARSET = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789';
const VERIFIED_KEY_CACHE_TTL_MS = ms('1 minute');
const VERIFIED_KEY_CACHE_MAX_ENTRIES = 1024;
const KEY_FORBIDDEN_ACLS: ReadonlySet<string> = new Set([
	AdminACLs.WILDCARD,
	AdminACLs.ACL_SET_USER,
	AdminACLs.ADMIN_API_KEY_MANAGE,
]);

function keyMaxDays(): number | null {
	const maxDays = Config.adminAccess.apiKeyMaxDays;
	return maxDays > 0 ? maxDays : null;
}

function isServiceKey(keyId: bigint): boolean {
	return Config.adminAccess.serviceApiKeyIds.has(keyId.toString());
}

function assertKeyAclsAllowed(acls: Iterable<string>): void {
	if (keyMaxDays() === null) return;
	for (const acl of acls) {
		if (KEY_FORBIDDEN_ACLS.has(acl)) throw new MissingPermissionsError();
	}
}

function requireApiKeysEnabled(): void {
	if (!Config.adminAccess.apiKeysEnabled) throw new MissingPermissionsError();
}

function keyExpiryDays(requestedDays: number | undefined): number | undefined {
	const maxDays = keyMaxDays();
	if (maxDays === null) return requestedDays;
	if (requestedDays === undefined) return maxDays;
	if (requestedDays > maxDays) {
		throw InputValidationError.fromCode('expires_in_days', ValidationErrorCodes.TOO_LARGE);
	}
	return requestedDays;
}

function keyRefusedReason(apiKey: AdminApiKey): string | null {
	const maxDays = keyMaxDays();
	if (maxDays === null) return null;
	if (Array.from(apiKey.acls).some((acl) => KEY_FORBIDDEN_ACLS.has(acl))) return 'holds a forbidden ACL';
	if (isServiceKey(apiKey.keyId)) return null;
	if (!apiKey.expiresAt) return 'has no expiry';
	if (apiKey.expiresAt.getTime() - apiKey.createdAt.getTime() > maxDays * ms('1 day')) return 'lasts too long';
	return null;
}

interface VerifiedKeyEntry {
	keyHash: string;
	digest: Buffer;
	expiresAtMs: number;
}

interface CreateApiKeyResult {
	key: string;
	apiKey: {
		keyId: string;
		name: string;
		createdAt: Date;
		expiresAt: Date | null;
		acls: Set<string>;
	};
}

export interface AdminApiKeyView {
	keyId: string;
	name: string;
	createdAt: Date;
	lastUsedAt: Date | null;
	expiresAt: Date | null;
	createdById: UserID;
	acls: Set<string>;
}

export type AdminApiKeyOwner = UserID | 'any';

export class AdminApiKeyService {
	private readonly verifiedKeys = new Map<bigint, VerifiedKeyEntry>();

	constructor(
		private readonly adminApiKeyRepository: AdminApiKeyRepository,
		private readonly snowflakeService: ISnowflakeService,
		private readonly storedSecrets: StoredSecretVerifier,
	) {}

	private generateRawKey(keyId: bigint): string {
		const randomChars = Array.from({length: RANDOM_KEY_LENGTH}, () => CHARSET[randomInt(CHARSET.length)]).join('');
		return `${ADMIN_KEY_PREFIX}${keyId.toString()}_${randomChars}`;
	}

	private extractKeyId(rawKey: string): bigint | null {
		if (!rawKey.startsWith(ADMIN_KEY_PREFIX)) {
			return null;
		}
		const remainder = rawKey.slice(ADMIN_KEY_PREFIX.length);
		const underscoreIdx = remainder.indexOf('_');
		if (underscoreIdx <= 0) {
			return null;
		}
		const keyIdStr = remainder.slice(0, underscoreIdx);
		if (!/^\d+$/.test(keyIdStr)) {
			return null;
		}
		try {
			return BigInt(keyIdStr);
		} catch {
			return null;
		}
	}

	async createApiKey(
		request: CreateAdminApiKeyRequest,
		createdBy: UserID,
		creatorAcls?: Set<string>,
	): Promise<CreateApiKeyResult> {
		requireApiKeysEnabled();
		if (request.service) throw InputValidationError.fromCode('service', ValidationErrorCodes.INVALID_FORMAT);
		this.assertGrantableAcls(request.acls, creatorAcls);
		assertKeyAclsAllowed(request.acls);
		const expiresInDays = keyExpiryDays(request.expires_in_days);
		const keyId = await this.snowflakeService.generate();
		const rawKey = this.generateRawKey(keyId);
		const expiresAt = expiresInDays ? new Date(Date.now() + expiresInDays * ms('1 day')) : null;
		const aclsSet = new Set(request.acls);
		const apiKey = await this.adminApiKeyRepository.create(
			{
				name: request.name,
				expiresAt,
				acls: aclsSet,
			},
			createdBy,
			keyId,
			rawKey,
		);
		return {
			key: rawKey,
			apiKey: {
				keyId: apiKey.keyId.toString(),
				name: apiKey.name,
				createdAt: apiKey.createdAt,
				expiresAt: apiKey.expiresAt,
				acls: apiKey.acls,
			},
		};
	}

	async validateApiKey(rawKey: string): Promise<{
		keyId: bigint;
		createdById: UserID;
		acls: Set<string> | null;
	} | null> {
		if (!Config.adminAccess.apiKeysEnabled) return null;
		const keyId = this.extractKeyId(rawKey);
		if (keyId === null) return null;
		const apiKey = await this.adminApiKeyRepository.findById(keyId);
		if (!apiKey) {
			return null;
		}
		if (apiKey.isExpired()) {
			return null;
		}
		const verification = await this.verifyRawKey(apiKey, rawKey);
		if (verification === 'invalid') {
			return null;
		}
		const refusedReason = keyRefusedReason(apiKey);
		if (refusedReason !== null) {
			Logger.warn({key_id: apiKey.keyId.toString(), reason: refusedReason}, 'Admin API key refused by the key limits');
			return null;
		}
		if (verification === 'verified') {
			await this.adminApiKeyRepository.updateLastUsed(apiKey.keyId, apiKey.expiresAt);
		}
		return {
			keyId: apiKey.keyId,
			createdById: apiKey.createdById,
			acls: apiKey.acls,
		};
	}

	private async verifyRawKey(apiKey: AdminApiKey, rawKey: string): Promise<'cached' | 'verified' | 'invalid'> {
		const digest = createHash('sha256').update(rawKey).digest();
		const now = Date.now();
		const cached = this.verifiedKeys.get(apiKey.keyId);
		if (
			cached &&
			cached.expiresAtMs > now &&
			cached.keyHash === apiKey.keyHash &&
			timingSafeEqual(cached.digest, digest)
		) {
			return 'cached';
		}
		const valid = await this.storedSecrets.matches(`admin_api_key:${apiKey.keyId}`, rawKey, apiKey.keyHash);
		if (!valid) {
			return 'invalid';
		}
		this.verifiedKeys.delete(apiKey.keyId);
		if (this.verifiedKeys.size >= VERIFIED_KEY_CACHE_MAX_ENTRIES) {
			const oldestKeyId = this.verifiedKeys.keys().next().value;
			if (oldestKeyId !== undefined) this.verifiedKeys.delete(oldestKeyId);
		}
		this.verifiedKeys.set(apiKey.keyId, {
			keyHash: apiKey.keyHash,
			digest,
			expiresAtMs: now + VERIFIED_KEY_CACHE_TTL_MS,
		});
		return 'verified';
	}

	async listKeys(owner: AdminApiKeyOwner): Promise<Array<AdminApiKeyView>> {
		requireApiKeysEnabled();
		const apiKeys =
			owner === 'any'
				? await this.adminApiKeyRepository.listAll()
				: await this.adminApiKeyRepository.listByCreator(owner);
		return apiKeys.map((key) => this.toView(key));
	}

	async getKey(keyId: bigint, owner: AdminApiKeyOwner): Promise<AdminApiKeyView> {
		requireApiKeysEnabled();
		const apiKey = await this.findOwnedKey(keyId, owner);
		return this.toView(apiKey);
	}

	async updateKey(
		keyId: bigint,
		owner: AdminApiKeyOwner,
		request: UpdateAdminApiKeyRequest,
		creatorAcls?: Set<string>,
	): Promise<AdminApiKeyView> {
		requireApiKeysEnabled();
		const apiKey = await this.findOwnedKey(keyId, owner);
		if (request.acls) {
			this.assertGrantableAcls(request.acls, creatorAcls);
			assertKeyAclsAllowed(request.acls);
		}
		const updated = await this.adminApiKeyRepository.update(apiKey, {
			name: request.name,
			acls: request.acls ? new Set(request.acls) : undefined,
		});
		return this.toView(updated);
	}

	async revokeAllKeysForUser(createdBy: UserID): Promise<void> {
		const apiKeys = await this.adminApiKeyRepository.listByCreator(createdBy);
		for (const apiKey of apiKeys) {
			if (!Config.adminAccess.apiKeysEnabled || !isServiceKey(apiKey.keyId)) {
				await this.adminApiKeyRepository.revoke(apiKey.keyId, createdBy);
			}
		}
	}

	async revokeKey(keyId: bigint, owner: AdminApiKeyOwner): Promise<void> {
		requireApiKeysEnabled();
		const apiKey = await this.findOwnedKey(keyId, owner);
		await this.adminApiKeyRepository.revoke(apiKey.keyId, apiKey.createdById);
	}

	private async findOwnedKey(keyId: bigint, owner: AdminApiKeyOwner): Promise<AdminApiKey> {
		const apiKey = await this.adminApiKeyRepository.findById(keyId);
		if (!apiKey) {
			throw new AdminApiKeyNotFoundError();
		}
		if (owner !== 'any' && apiKey.createdById !== owner) {
			throw new AdminApiKeyNotFoundError();
		}
		return apiKey;
	}

	private assertGrantableAcls(acls: ReadonlyArray<string>, creatorAcls?: Set<string>): void {
		if (creatorAcls) requireGrantedAdminACLs(creatorAcls, acls);
	}

	private toView(apiKey: AdminApiKey): AdminApiKeyView {
		return {
			keyId: apiKey.keyId.toString(),
			name: apiKey.name,
			createdAt: apiKey.createdAt,
			lastUsedAt: apiKey.lastUsedAt,
			expiresAt: apiKey.expiresAt,
			createdById: apiKey.createdById,
			acls: apiKey.acls ?? new Set(),
		};
	}
}
