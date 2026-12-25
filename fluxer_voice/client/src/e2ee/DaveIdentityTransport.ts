// SPDX-License-Identifier: AGPL-3.0-or-later

import {isDAVECompositePublicKey} from './DAVECrypto';
import {DAVE_PERSISTENT_KEY_VERSION} from './DAVEIdentityStore';
import type {DAVEPersistentPublicKey} from './DAVEWASM';

const DATA_URL_PREFIX = 'data:application/octet-stream;base64,';

export interface DAVEPublicKeyUploadBody {
	readonly key_version: number;
	readonly public_key: string;
	readonly signature: string;
}

export interface DAVEPublicKeyMatchBody {
	readonly key_version: number;
	readonly public_key: string;
}

export interface DAVEPublicKeyMatchResult {
	readonly is_match: boolean;
}

export interface DaveIdentityTransport {
	putPublicKeys(body: DAVEPublicKeyUploadBody): Promise<void>;
	matchPublicKey(userId: string, body: DAVEPublicKeyMatchBody): Promise<DAVEPublicKeyMatchResult>;
}

export class DAVEPublicKeyTransportError extends Error {
	constructor(readonly status: number | null) {
		super(
			status == null
				? 'DAVE public-key request failed without a response'
				: `DAVE public-key request failed with HTTP ${status}`,
		);
		this.name = 'DAVEPublicKeyTransportError';
	}
}

export const DAVEPublicKeyFailureClass = Object.freeze({
	RATE_LIMITED: 'rate_limited',
	CLIENT_ERROR: 'client_error',
	SERVER_ERROR: 'server_error',
	NO_RESPONSE: 'no_response',
	LOCAL: 'local',
} as const);

export type DAVEPublicKeyFailureClass = (typeof DAVEPublicKeyFailureClass)[keyof typeof DAVEPublicKeyFailureClass];

function responseStatusOf(error: unknown): number | null {
	if (typeof error !== 'object' || error === null || !('status' in error)) {
		return null;
	}
	const status = error.status;
	return typeof status === 'number' && Number.isInteger(status) ? status : null;
}

const HTTP_TOO_MANY_REQUESTS = 429;
const HTTP_SERVER_ERROR_MIN = 500;

export function davePublicKeyFailureClass(error: unknown): DAVEPublicKeyFailureClass {
	if (!(error instanceof DAVEPublicKeyTransportError)) {
		return DAVEPublicKeyFailureClass.LOCAL;
	}
	if (error.status == null) {
		return DAVEPublicKeyFailureClass.NO_RESPONSE;
	}
	if (error.status === HTTP_TOO_MANY_REQUESTS) {
		return DAVEPublicKeyFailureClass.RATE_LIMITED;
	}
	return error.status >= HTTP_SERVER_ERROR_MIN
		? DAVEPublicKeyFailureClass.SERVER_ERROR
		: DAVEPublicKeyFailureClass.CLIENT_ERROR;
}

export interface DAVEPublicKeyMatchRequest {
	readonly userId: string;
	readonly keyVersion: number;
	readonly publicKey: Uint8Array;
}

function bytesToBase64(bytes: Uint8Array): string {
	let binary = '';
	for (const byte of bytes) {
		binary += String.fromCharCode(byte);
	}
	return btoa(binary);
}

function binaryDataURL(bytes: Uint8Array): string {
	if (bytes.byteLength === 0) {
		throw new Error('DAVE public-key API binary payload must be non-empty');
	}
	return `${DATA_URL_PREFIX}${bytesToBase64(bytes)}`;
}

function requireCompositePublicKey(publicKey: Uint8Array): void {
	if (!isDAVECompositePublicKey(publicKey)) {
		throw new Error('DAVE public-key API requires a composite ML-DSA-65 + P-256 key');
	}
}

function identityCacheKey(identity: DAVEPersistentPublicKey): string {
	return `${identity.keyVersion}:${bytesToBase64(identity.publicKey)}:${bytesToBase64(identity.signature)}`;
}

export class DAVEPublicKeyUploader {
	private uploadedCacheKey: string | null = null;
	private pendingUpload: Promise<void> | null = null;

	constructor(private readonly transport: DaveIdentityTransport) {}

	async upload(identity: DAVEPersistentPublicKey): Promise<void> {
		if (identity.keyVersion !== DAVE_PERSISTENT_KEY_VERSION) {
			throw new Error('DAVE public-key API key version is invalid');
		}
		requireCompositePublicKey(identity.publicKey);
		if (identity.signature.byteLength === 0) {
			throw new Error('DAVE public-key API self-signature must be non-empty');
		}
		const cacheKey = identityCacheKey(identity);
		for (;;) {
			if (this.uploadedCacheKey === cacheKey) {
				return;
			}
			const pending = this.pendingUpload;
			if (pending == null) {
				await this.performUpload(identity, cacheKey);
				return;
			}
			await pending;
		}
	}

	private async performUpload(identity: DAVEPersistentPublicKey, cacheKey: string): Promise<void> {
		const upload = this.transport
			.putPublicKeys({
				key_version: DAVE_PERSISTENT_KEY_VERSION,
				public_key: binaryDataURL(identity.publicKey),
				signature: binaryDataURL(identity.signature),
			})
			.catch((error: unknown) => {
				throw new DAVEPublicKeyTransportError(responseStatusOf(error));
			});
		this.pendingUpload = upload;
		try {
			await upload;
			this.uploadedCacheKey = cacheKey;
		} finally {
			if (this.pendingUpload === upload) {
				this.pendingUpload = null;
			}
		}
	}
}

export async function matchDAVEPublicKey(
	transport: DaveIdentityTransport,
	{userId, keyVersion, publicKey}: DAVEPublicKeyMatchRequest,
): Promise<boolean> {
	if (userId.length === 0 || keyVersion !== DAVE_PERSISTENT_KEY_VERSION) {
		throw new Error('DAVE public-key match identity is invalid');
	}
	requireCompositePublicKey(publicKey);
	const response = await transport.matchPublicKey(userId, {
		key_version: DAVE_PERSISTENT_KEY_VERSION,
		public_key: binaryDataURL(publicKey),
	});
	return response.is_match;
}
