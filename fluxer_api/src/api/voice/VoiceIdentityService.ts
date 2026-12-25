// SPDX-License-Identifier: AGPL-3.0-or-later

import {timingSafeEqual} from 'node:crypto';
import type {UserID} from '@app/api/BrandedTypes';
import type {VoiceIdentityKeyRow} from '@app/api/database/types/VoiceTypes';
import {Logger} from '@app/api/Logger';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import type {VoiceIdentityKeyRepository} from '@app/api/voice/VoiceIdentityKeyRepository';
import {
	AUTH_SESSION_ID_HASH_BYTES,
	DAVE_KEY_VERSION,
	daveKeyId,
	deriveStaticClientSessionId,
	placeVoiceIdentityKey,
	validateDavePublicKey,
	verifySelfSignature,
} from '@app/api/voice/VoiceIdentityKeys';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {InvalidTokenError} from '@fluxer/errors/src/domains/core/InvalidTokenError';
import {DaveInvalidPublicKeySelfSignatureError} from '@fluxer/errors/src/domains/voice/DaveInvalidPublicKeySelfSignatureError';
import {ms} from 'itty-time';

const DAVE_CDN_DATA_PREFIX = 'data:application/octet-stream;base64,';
const VOICE_IDENTITY_KEY_WRITE_ATTEMPTS = 8;
const LAST_USED_REFRESH_INTERVAL_MS = ms('24 hours');

export interface PublishVoiceIdentityKeyCommand {
	readonly userId: UserID;
	readonly authSessionIdHash: Uint8Array;
	readonly keyVersion: number;
	readonly publicKey: string;
	readonly signature: string;
}

export interface MatchVoiceIdentityKeyQuery {
	readonly userId: UserID;
	readonly keyVersion: number;
	readonly publicKey: string;
}

type AuthSessionReader = Pick<UserRepository, 'getAuthSessionByToken'>;

function decodeCdnData(value: string, field: string): Buffer {
	if (!value.startsWith(DAVE_CDN_DATA_PREFIX)) {
		throw InputValidationError.create(field, `${field} must be application/octet-stream CDN data`);
	}
	const encoded = value.slice(DAVE_CDN_DATA_PREFIX.length);
	const decoded = Buffer.from(encoded, 'base64');
	if (encoded.length === 0 || decoded.toString('base64') !== encoded) {
		throw InputValidationError.create(field, `${field} CDN data must use canonical standard base64`);
	}
	return decoded;
}

function decodePublicKey(value: string): Buffer {
	const publicKey = decodeCdnData(value, 'public_key');
	if (!validateDavePublicKey(publicKey)) {
		throw InputValidationError.create('public_key', 'public_key must be a composite ML-DSA-65 + P-256 key');
	}
	return publicKey;
}

function keysEqual(left: Buffer, right: Buffer): boolean {
	return left.length === right.length && timingSafeEqual(left, right);
}

export class VoiceIdentityService {
	constructor(
		private readonly repository: VoiceIdentityKeyRepository,
		private readonly authSessions: AuthSessionReader,
	) {}

	async publishPublicKey(command: PublishVoiceIdentityKeyCommand): Promise<void> {
		const publicKey = decodePublicKey(command.publicKey);
		const signature = decodeCdnData(command.signature, 'signature');
		const staticClientSessionId = deriveStaticClientSessionId(command.authSessionIdHash);
		if (!verifySelfSignature(staticClientSessionId, publicKey, signature)) {
			throw new DaveInvalidPublicKeySelfSignatureError();
		}
		const now = new Date();
		const row: VoiceIdentityKeyRow = {
			user_id: command.userId,
			slot: 0,
			key_version: command.keyVersion,
			key_id: daveKeyId(publicKey),
			public_key: publicKey,
			static_client_session_id: staticClientSessionId,
			created_at: now,
			last_used_at: now,
		};
		await this.write(row);
		const authSession = await this.authSessions.getAuthSessionByToken(Buffer.from(command.authSessionIdHash));
		if (authSession?.userId === command.userId) return;
		await this.deleteForAuthSessions(command.userId, [command.authSessionIdHash]);
		throw new InvalidTokenError();
	}

	async matchPublicKey(query: MatchVoiceIdentityKeyQuery): Promise<boolean> {
		const publicKey = decodePublicKey(query.publicKey);
		const keyId = daveKeyId(publicKey);
		const rows = await this.repository.list(query.userId);
		return rows.some(
			(row) => row.key_version === query.keyVersion && row.key_id === keyId && keysEqual(row.public_key, publicKey),
		);
	}

	async refreshLastUsed(userId: UserID, authSessionIdHash: Uint8Array, now: Date): Promise<void> {
		const staticClientSessionId = deriveStaticClientSessionId(authSessionIdHash);
		const rows = await this.repository.list(userId);
		const row = rows.find(
			(candidate) =>
				candidate.key_version === DAVE_KEY_VERSION && candidate.static_client_session_id === staticClientSessionId,
		);
		if (!row || now.getTime() - row.last_used_at.getTime() < LAST_USED_REFRESH_INTERVAL_MS) return;
		await this.repository.touch(row, now);
	}

	async deleteForAuthSessions(userId: UserID, authSessionIdHashes: ReadonlyArray<Uint8Array>): Promise<void> {
		const staticClientSessionIds = new Set(
			authSessionIdHashes
				.filter((hash) => hash.byteLength === AUTH_SESSION_ID_HASH_BYTES)
				.map(deriveStaticClientSessionId),
		);
		if (staticClientSessionIds.size === 0) return;
		const rows = await this.repository.list(userId);
		for (const row of rows) {
			if (staticClientSessionIds.has(row.static_client_session_id)) {
				await this.repository.delete(row);
			}
		}
	}

	async deleteAllForUser(userId: UserID): Promise<void> {
		await this.repository.deleteAll(userId);
	}

	private async write(row: VoiceIdentityKeyRow): Promise<void> {
		for (let attempt = 0; attempt < VOICE_IDENTITY_KEY_WRITE_ATTEMPTS; attempt++) {
			const existing = await this.repository.list(row.user_id);
			const placement = placeVoiceIdentityKey(
				existing.map((stored) => ({
					keyVersion: stored.key_version,
					slot: stored.slot,
					staticClientSessionId: stored.static_client_session_id,
					lastUsedAt: stored.last_used_at,
					stored,
				})),
				row.key_version,
				row.static_client_session_id,
			);
			if (placement.kind === 'insert') {
				if (await this.repository.insert({...row, slot: placement.slot})) return;
				continue;
			}
			const stored = placement.existing.stored;
			const next =
				placement.kind === 'replace'
					? {...row, slot: stored.slot, created_at: stored.created_at}
					: {...row, slot: stored.slot};
			if (!(await this.repository.replace(stored, next))) continue;
			if (placement.kind === 'evict') {
				Logger.info(
					{userId: row.user_id.toString(), slot: stored.slot},
					'Evicted the least recently used voice identity key',
				);
			}
			return;
		}
		throw new Error('Voice identity key write kept conflicting with parallel writes');
	}
}
