// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import {constantTimeBytesEqual} from './DAVECrypto';
import type {DAVEIdentityStore} from './DAVEIdentityStore';
import {formatPairwiseVerificationCode, generatePairwiseFingerprint} from './DAVEVerification';
import {DAVEPeerVerificationState} from './DAVEVerificationMessages';

export const DAVE_PEER_VERIFICATION_CODE_CACHE_CAPACITY = 256;

export type DAVEAccountKeyMatcher = (keyVersion: number, publicKey: Uint8Array) => Promise<boolean>;

export interface DAVEAccountKeyPublicationRequest {
	readonly identityPublicKey: Uint8Array;
	readonly keyVersion: number;
	readonly matchAccountKey: DAVEAccountKeyMatcher;
}

export interface DAVEPeerVerificationCodeCacheRequest {
	readonly localDAVEUserId: string;
	readonly localIdentityPublicKey: Uint8Array;
	readonly remoteDAVEUserId: string;
	readonly remoteIdentityPublicKey: Uint8Array;
}

export type DAVEPeerVerificationCodeGenerator = (request: DAVEPeerVerificationCodeCacheRequest) => Promise<string>;

export interface DAVEPeerVerificationCodeCacheDependencies {
	readonly capacity: number;
	readonly generateVerificationCode: DAVEPeerVerificationCodeGenerator;
}

export interface DAVEPeerVerificationBuildRequest {
	readonly store: DAVEIdentityStore;
	readonly identityOwnerKey: string;
	readonly identityPublicKey: Uint8Array;
	readonly keyVersion: number;
	readonly matchAccountKey: DAVEAccountKeyMatcher;
	readonly onAccountKeyLookupFailure: (error: unknown) => void;
	readonly participantKey: ParticipantKey;
}

export interface DAVEPeerVerificationBuildResult {
	readonly accountKeyPublished: boolean;
	readonly identityPublicKey: Uint8Array;
	readonly state: DAVEPeerVerificationState;
}

function resolveDAVEPeerVerificationState(
	verifiedPublicKeys: ReadonlyArray<Uint8Array>,
	presentedPublicKey: Uint8Array,
): DAVEPeerVerificationState {
	for (const verifiedPublicKey of verifiedPublicKeys) {
		if (constantTimeBytesEqual(verifiedPublicKey, presentedPublicKey)) {
			return DAVEPeerVerificationState.VERIFIED;
		}
	}
	if (verifiedPublicKeys.length === 0) {
		return DAVEPeerVerificationState.UNVERIFIED;
	}
	return DAVEPeerVerificationState.KEY_CHANGED;
}

async function resolveDAVEAccountKeyPublished(request: DAVEAccountKeyPublicationRequest): Promise<boolean> {
	const publicKey = request.identityPublicKey.slice();
	try {
		return await request.matchAccountKey(request.keyVersion, publicKey);
	} finally {
		publicKey.fill(0);
	}
}

export async function buildDAVEPeerVerification(
	request: DAVEPeerVerificationBuildRequest,
): Promise<DAVEPeerVerificationBuildResult> {
	const verifiedKeys = await request.store.loadVerifiedPeerPublicKeys(
		request.identityOwnerKey,
		request.participantKey.userId,
	);
	let accountKeyPublished = false;
	try {
		accountKeyPublished = await resolveDAVEAccountKeyPublished({
			identityPublicKey: request.identityPublicKey,
			keyVersion: request.keyVersion,
			matchAccountKey: request.matchAccountKey,
		});
	} catch (error) {
		request.onAccountKeyLookupFailure(error);
	}
	return {
		accountKeyPublished,
		identityPublicKey: request.identityPublicKey.slice(),
		state: resolveDAVEPeerVerificationState(verifiedKeys, request.identityPublicKey),
	};
}

interface DAVEPeerVerificationCodeCacheEntry {
	readonly localDAVEUserId: string;
	readonly localIdentityPublicKey: Uint8Array;
	readonly remoteDAVEUserId: string;
	readonly remoteIdentityPublicKey: Uint8Array;
	readonly verificationCode: string;
}

interface DAVEPeerVerificationCodeOperationRequest {
	readonly request: DAVEPeerVerificationCodeCacheRequest;
	readonly existing: DAVEPeerVerificationCodeCacheEntry | null;
	readonly generation: number;
}

interface PendingDAVEPeerVerificationCode extends DAVEPeerVerificationCodeOperationRequest {
	readonly verificationCode: string;
}

interface ActiveDAVEPeerVerificationCodeOperation {
	readonly pending: DAVEPeerVerificationCodeOperationRequest;
	result: Promise<string> | null;
}

export async function generateDAVEPeerVerificationCode(request: DAVEPeerVerificationCodeCacheRequest): Promise<string> {
	const fingerprint = await generatePairwiseFingerprint({
		localPublicKey: request.localIdentityPublicKey,
		localUserId: request.localDAVEUserId,
		remotePublicKey: request.remoteIdentityPublicKey,
		remoteUserId: request.remoteDAVEUserId,
	});
	try {
		return formatPairwiseVerificationCode(fingerprint);
	} finally {
		fingerprint.fill(0);
	}
}

export class DAVEPeerVerificationCodeCache {
	private readonly entries = new Map<string, DAVEPeerVerificationCodeCacheEntry>();
	private activeOperation: ActiveDAVEPeerVerificationCodeOperation | null = null;
	private invalidationGeneration = 0;

	constructor(private readonly dependencies: DAVEPeerVerificationCodeCacheDependencies) {
		if (!Number.isSafeInteger(dependencies.capacity) || dependencies.capacity <= 0) {
			throw new Error('DAVE peer verification code cache capacity must be a positive safe integer');
		}
	}

	resolveVerificationCode(request: DAVEPeerVerificationCodeCacheRequest): Promise<string> {
		const storedEntry = this.entries.get(request.remoteDAVEUserId);
		let existing: DAVEPeerVerificationCodeCacheEntry | null = null;
		if (storedEntry != null) {
			existing = storedEntry;
		}
		const cachedVerificationCode = this.cachedVerificationCode(existing, request);
		if (cachedVerificationCode != null) {
			return Promise.resolve(cachedVerificationCode);
		}
		const activeOperation = this.activeOperation;
		if (activeOperation != null) {
			return this.resolveActiveOperation(activeOperation, request);
		}
		const pending = {
			request: this.cloneRequest(request),
			existing,
			generation: this.invalidationGeneration,
		};
		const operation: ActiveDAVEPeerVerificationCodeOperation = {pending, result: null};
		this.activeOperation = operation;
		const execution = this.generateAndStoreVerificationCode(pending);
		const result = execution.finally(() => this.completeActiveOperation(operation));
		operation.result = result;
		return result;
	}

	private resolveActiveOperation(
		operation: ActiveDAVEPeerVerificationCodeOperation,
		request: DAVEPeerVerificationCodeCacheRequest,
	): Promise<string> {
		if (!this.requestsMatch(operation.pending.request, request)) {
			return Promise.reject(new Error('DAVE peer verification code physical operation is already in progress'));
		}
		const result = operation.result;
		if (result == null) {
			return Promise.reject(new Error('DAVE peer verification code physical operation is starting'));
		}
		return result;
	}

	private async generateAndStoreVerificationCode(pending: DAVEPeerVerificationCodeOperationRequest): Promise<string> {
		const verificationCode = await this.dependencies.generateVerificationCode(pending.request);
		const completed: PendingDAVEPeerVerificationCode = {...pending, verificationCode};
		if (!this.canStoreVerificationCode(completed)) {
			return verificationCode;
		}
		this.storeVerificationCode(completed);
		return verificationCode;
	}

	private completeActiveOperation(operation: ActiveDAVEPeerVerificationCodeOperation): void {
		try {
			if (this.activeOperation !== operation) {
				throw new Error('DAVE peer verification code physical operation ownership changed before settlement');
			}
			this.activeOperation = null;
		} finally {
			this.clearRequest(operation.pending.request);
		}
	}

	private cloneRequest(request: DAVEPeerVerificationCodeCacheRequest): DAVEPeerVerificationCodeCacheRequest {
		return {
			localDAVEUserId: request.localDAVEUserId,
			localIdentityPublicKey: request.localIdentityPublicKey.slice(),
			remoteDAVEUserId: request.remoteDAVEUserId,
			remoteIdentityPublicKey: request.remoteIdentityPublicKey.slice(),
		};
	}

	private clearRequest(request: DAVEPeerVerificationCodeCacheRequest): void {
		request.localIdentityPublicKey.fill(0);
		request.remoteIdentityPublicKey.fill(0);
	}

	private requestsMatch(
		left: DAVEPeerVerificationCodeCacheRequest,
		right: DAVEPeerVerificationCodeCacheRequest,
	): boolean {
		if (left.localDAVEUserId !== right.localDAVEUserId) {
			return false;
		}
		if (left.remoteDAVEUserId !== right.remoteDAVEUserId) {
			return false;
		}
		if (!constantTimeBytesEqual(left.localIdentityPublicKey, right.localIdentityPublicKey)) {
			return false;
		}
		return constantTimeBytesEqual(left.remoteIdentityPublicKey, right.remoteIdentityPublicKey);
	}

	private cachedVerificationCode(
		existing: DAVEPeerVerificationCodeCacheEntry | null,
		request: DAVEPeerVerificationCodeCacheRequest,
	): string | null {
		if (existing == null) {
			return null;
		}
		if (!this.matches(existing, request)) {
			return null;
		}
		return existing.verificationCode;
	}

	private canStoreVerificationCode(pending: PendingDAVEPeerVerificationCode): boolean {
		if (pending.generation !== this.invalidationGeneration) {
			return false;
		}
		const current = this.entries.get(pending.request.remoteDAVEUserId);
		if (current == null) {
			return pending.existing == null;
		}
		return current === pending.existing;
	}

	private storeVerificationCode(pending: PendingDAVEPeerVerificationCode): void {
		const entry = this.createEntry(pending.request, pending.verificationCode);
		if (pending.existing != null) {
			this.deleteOwnedEntry(pending.request.remoteDAVEUserId, pending.existing);
		} else if (this.entries.size >= this.dependencies.capacity) {
			this.evictOldestEntry();
		}
		this.entries.set(pending.request.remoteDAVEUserId, entry);
		if (this.entries.size > this.dependencies.capacity) {
			throw new Error('DAVE peer verification code cache exceeded its capacity');
		}
	}

	delete(remoteDAVEUserId: string): void {
		this.advanceInvalidationGeneration();
		this.deleteEntry(remoteDAVEUserId);
	}

	private deleteEntry(remoteDAVEUserId: string): void {
		const entry = this.entries.get(remoteDAVEUserId);
		if (entry == null) {
			return;
		}
		this.deleteOwnedEntry(remoteDAVEUserId, entry);
	}

	retain(remoteDAVEUserIds: ReadonlySet<string>): void {
		this.advanceInvalidationGeneration();
		for (const remoteDAVEUserId of this.entries.keys()) {
			if (!remoteDAVEUserIds.has(remoteDAVEUserId)) {
				this.deleteEntry(remoteDAVEUserId);
			}
		}
	}

	clear(): void {
		this.advanceInvalidationGeneration();
		for (const entry of this.entries.values()) {
			this.clearEntry(entry);
		}
		this.entries.clear();
	}

	private matches(entry: DAVEPeerVerificationCodeCacheEntry, request: DAVEPeerVerificationCodeCacheRequest): boolean {
		if (entry.localDAVEUserId !== request.localDAVEUserId) {
			return false;
		}
		if (entry.remoteDAVEUserId !== request.remoteDAVEUserId) {
			return false;
		}
		if (!constantTimeBytesEqual(entry.localIdentityPublicKey, request.localIdentityPublicKey)) {
			return false;
		}
		return constantTimeBytesEqual(entry.remoteIdentityPublicKey, request.remoteIdentityPublicKey);
	}

	private createEntry(
		request: DAVEPeerVerificationCodeCacheRequest,
		verificationCode: string,
	): DAVEPeerVerificationCodeCacheEntry {
		return {
			localDAVEUserId: request.localDAVEUserId,
			localIdentityPublicKey: request.localIdentityPublicKey.slice(),
			remoteDAVEUserId: request.remoteDAVEUserId,
			remoteIdentityPublicKey: request.remoteIdentityPublicKey.slice(),
			verificationCode,
		};
	}

	private clearEntry(entry: DAVEPeerVerificationCodeCacheEntry): void {
		entry.localIdentityPublicKey.fill(0);
		entry.remoteIdentityPublicKey.fill(0);
	}

	private deleteOwnedEntry(remoteDAVEUserId: string, entry: DAVEPeerVerificationCodeCacheEntry): void {
		if (!this.entries.delete(remoteDAVEUserId)) {
			throw new Error('DAVE peer verification code cache entry ownership changed before deletion');
		}
		this.clearEntry(entry);
	}

	private evictOldestEntry(): void {
		const oldest = this.entries.entries().next();
		if (oldest.done) {
			throw new Error('DAVE peer verification code cache cannot evict from an empty cache');
		}
		const [remoteDAVEUserId, entry] = oldest.value;
		this.deleteOwnedEntry(remoteDAVEUserId, entry);
	}

	private advanceInvalidationGeneration(): void {
		const nextGeneration = this.invalidationGeneration + 1;
		if (!Number.isSafeInteger(nextGeneration)) {
			throw new Error('DAVE peer verification code cache invalidation generation overflowed');
		}
		this.invalidationGeneration = nextGeneration;
	}
}
