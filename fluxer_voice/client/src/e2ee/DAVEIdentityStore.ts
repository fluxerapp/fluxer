// SPDX-License-Identifier: AGPL-3.0-or-later

import {constantTimeBytesEqual} from './DAVECrypto';
import {isDAVESigningPrivateKey} from './DAVEDeviceSigningKey';
import {requireStoredStaticClientSessionId} from './DAVEIdentity';

class InvalidStoredDAVEPeerTrustError extends Error {
	constructor() {
		super('Stored DAVE peer trust is invalid');
		this.name = 'InvalidStoredDAVEPeerTrustError';
	}
}

class InvalidDAVEPersistentIdentityKeyVersionError extends Error {
	constructor() {
		super('DAVE persistent identity key version is invalid');
		this.name = 'InvalidDAVEPersistentIdentityKeyVersionError';
	}
}

interface InvalidStoredDAVEBytesErrorContext {
	readonly valueContext: string;
}

class InvalidStoredDAVEBytesError extends Error {
	constructor({valueContext}: InvalidStoredDAVEBytesErrorContext) {
		super(`${valueContext} is invalid`);
		this.name = 'InvalidStoredDAVEBytesError';
	}
}

class DAVEIdentityTransactionAbortedError extends Error {
	constructor(label: string) {
		super(`DAVE identity storage ${label} was aborted`);
		this.name = 'DAVEIdentityTransactionAbortedError';
	}
}

class DAVEIdentityTransactionFailedError extends Error {
	constructor(label: string) {
		super(`DAVE identity storage ${label} failed`);
		this.name = 'DAVEIdentityTransactionFailedError';
	}
}

class DAVEIdentityTransactionResultMissingError extends Error {
	constructor(label: string) {
		super(`DAVE identity storage ${label} completed without a result`);
		this.name = 'DAVEIdentityTransactionResultMissingError';
	}
}

const DATABASE_NAME = 'fluxer-voice-e2ee';
const DATABASE_VERSION = 2;
const LOCAL_KEY_STORE = 'localSigningKeys';
const PEER_TRUST_STORE = 'peerTrust';
const DATABASE_OPERATION_TIMEOUT_MS = 5_000;
const IDENTITY_OWNER_KEY_MAX_LENGTH = 4_096;
const PEER_USER_ID_MAX_LENGTH = 20;
const STORED_DAVE_KEY_BYTES_MAX = 2_017;
const VERIFIED_PEER_KEYS_MAX = 16;
const DAVE_IDENTITY_TRANSACTION_COMPLETED = Symbol('DAVEIdentityTransactionCompleted');

export const DAVE_PERSISTENT_KEY_VERSION = 2;

export const DAVEIdentityPersistence = Object.freeze({
	EPHEMERAL: 'ephemeral',
	DEVICE: 'device',
} as const);

export type DAVEIdentityPersistence = (typeof DAVEIdentityPersistence)[keyof typeof DAVEIdentityPersistence];

export interface DAVEIdentityDatabase {
	readonly factory: IDBFactory;
	readonly keyRange: Pick<typeof IDBKeyRange, 'bound'>;
}

export type DAVEIdentityDatabaseProvider = () => DAVEIdentityDatabase | null;

export interface DAVEIdentityStoreOptions {
	readonly persistence?: DAVEIdentityPersistence;
	readonly database: DAVEIdentityDatabaseProvider;
}

interface StoredLocalSigningKey {
	readonly id: string;
	readonly staticClientSessionId: string;
	readonly keyVersion: number;
	readonly privateKey: ArrayBuffer;
}

interface StoredPeerTrust {
	readonly id: string;
	readonly publicKeys: ReadonlyArray<ArrayBuffer>;
}

interface DAVEIdentityIDBTransactionControl<Result> {
	objectStore(name: string): IDBObjectStore;
	setResult(result: Result): void;
	recordFailure(failure: unknown): void;
	abort(failure: unknown): void;
}

interface DAVEIdentityIDBTransactionOperation<Result> {
	readonly database: IDBDatabase;
	readonly stores: string | Array<string>;
	readonly mode: IDBTransactionMode;
	readonly label: string;
	start(control: DAVEIdentityIDBTransactionControl<Result>): void;
}

interface DAVEPersistedIdentityCoordinates {
	readonly staticClientSessionId: string;
	readonly keyVersion: number;
}

export interface LoadOrCreateLocalSigningKeyRequest {
	readonly identityOwnerKey: string;
	readonly staticClientSessionId: string;
	readonly generatedPrivateKey: Uint8Array;
}

export interface AddVerifiedPeerPublicKeyRequest {
	readonly identityOwnerKey: string;
	readonly peerUserId: string;
	readonly publicKey: Uint8Array;
}

class DAVEIdentityStorageTimeoutError extends Error {
	constructor(label: string) {
		super(`DAVE identity storage ${label} exceeded ${DATABASE_OPERATION_TIMEOUT_MS.toString()}ms`);
		this.name = 'DAVEIdentityStorageTimeoutError';
	}
}

function requestFailure(request: IDBRequest, fallbackMessage: string): Error {
	if (request.error != null) {
		return request.error;
	}
	return new Error(fallbackMessage);
}

class DAVEIdentityDatabaseOpenOwner {
	private settled = false;
	private timeoutId: ReturnType<typeof setTimeout> | null = null;

	public await(promise: Promise<IDBDatabase>): Promise<IDBDatabase> {
		return new Promise((resolve, reject) => {
			this.timeoutId = setTimeout(() => this.rejectTimeout(reject), DATABASE_OPERATION_TIMEOUT_MS);
			const settlement = promise.then(
				(database) => this.resolveDatabase(database, resolve),
				(error) => this.rejectError(error, reject),
			);
			settlement.catch((error) => reject(error));
		});
	}

	private rejectTimeout(reject: (reason: unknown) => void): void {
		if (this.settled) return;
		this.settled = true;
		reject(new DAVEIdentityStorageTimeoutError('open'));
	}

	private resolveDatabase(database: IDBDatabase, resolve: (database: IDBDatabase) => void): void {
		if (!this.beginSettlement()) return;
		resolve(database);
	}

	private rejectError(error: unknown, reject: (reason: unknown) => void): void {
		if (!this.beginSettlement()) return;
		reject(error);
	}

	private beginSettlement(): boolean {
		if (this.settled) return false;
		this.settled = true;
		if (this.timeoutId != null) clearTimeout(this.timeoutId);
		return true;
	}
}

function awaitDAVEIdentityDatabaseOpen(promise: Promise<IDBDatabase>): Promise<IDBDatabase> {
	return new DAVEIdentityDatabaseOpenOwner().await(promise);
}

function runDAVEIdentityIDBTransaction<Result>({
	database,
	stores,
	mode,
	label,
	start,
}: DAVEIdentityIDBTransactionOperation<Result>): Promise<Result> {
	return new Promise((resolve, reject) => {
		let transaction: IDBTransaction;
		try {
			transaction = database.transaction(stores, mode);
		} catch (error) {
			reject(error);
			return;
		}

		let settled = false;
		let result: Result;
		let hasResult = false;
		let timeoutId: ReturnType<typeof setTimeout> | null = null;
		const failures: Array<unknown> = [];

		const recordFailure = (failure: unknown): void => {
			if (!failures.includes(failure)) {
				failures.push(failure);
			}
		};

		const finish = (): void => {
			if (settled) {
				return;
			}
			settled = true;
			if (timeoutId != null) {
				clearTimeout(timeoutId);
				timeoutId = null;
			}
			if (failures.length === 1) {
				reject(failures[0]);
				return;
			}
			if (failures.length > 1) {
				reject(new AggregateError(failures, `${label} encountered multiple failures`));
				return;
			}
			if (!hasResult) {
				reject(new DAVEIdentityTransactionResultMissingError(label));
				return;
			}
			resolve(result);
		};

		const abort = (failure: unknown): void => {
			recordFailure(failure);
			try {
				transaction.abort();
			} catch (abortFailure) {
				recordFailure(abortFailure);
				finish();
			}
		};

		transaction.oncomplete = finish;
		transaction.onabort = () => {
			if (failures.length === 0) {
				const transactionError = transaction.error;
				if (transactionError == null) {
					recordFailure(new DAVEIdentityTransactionAbortedError(label));
				} else {
					recordFailure(transactionError);
				}
			}
			finish();
		};
		transaction.onerror = () => {
			if (failures.length === 0) {
				const transactionError = transaction.error;
				if (transactionError == null) {
					recordFailure(new DAVEIdentityTransactionFailedError(label));
				} else {
					recordFailure(transactionError);
				}
			}
		};

		try {
			start({
				objectStore: (name) => transaction.objectStore(name),
				setResult: (nextResult) => {
					result = nextResult;
					hasResult = true;
				},
				recordFailure,
				abort,
			});
		} catch (error) {
			abort(error);
		}

		if (!settled) {
			timeoutId = setTimeout(() => abort(new DAVEIdentityStorageTimeoutError(label)), DATABASE_OPERATION_TIMEOUT_MS);
		}
	});
}

function recreateDatabaseStores(database: IDBDatabase): void {
	if (database.objectStoreNames.contains(LOCAL_KEY_STORE)) {
		database.deleteObjectStore(LOCAL_KEY_STORE);
	}
	if (database.objectStoreNames.contains(PEER_TRUST_STORE)) {
		database.deleteObjectStore(PEER_TRUST_STORE);
	}
	database.createObjectStore(LOCAL_KEY_STORE, {keyPath: 'id'});
	database.createObjectStore(PEER_TRUST_STORE, {keyPath: 'id'});
}

class DAVEIdentityDatabaseOwner {
	private database: IDBDatabase | null = null;
	private openPromise: Promise<IDBDatabase> | null = null;

	constructor(private readonly factory: IDBFactory) {}

	open(): Promise<IDBDatabase> {
		if (this.database != null) {
			return Promise.resolve(this.database);
		}
		if (this.openPromise != null) {
			return awaitDAVEIdentityDatabaseOpen(this.openPromise);
		}
		const openPromise = this.startOpen().finally(() => {
			if (this.openPromise === openPromise) {
				this.openPromise = null;
			}
		});
		this.openPromise = openPromise;
		return awaitDAVEIdentityDatabaseOpen(openPromise);
	}

	private startOpen(): Promise<IDBDatabase> {
		return new Promise((resolve, reject) => {
			const request = this.factory.open(DATABASE_NAME, DATABASE_VERSION);
			let settled = false;
			request.onupgradeneeded = () => recreateDatabaseStores(request.result);
			request.onerror = () => {
				if (settled) {
					return;
				}
				settled = true;
				reject(requestFailure(request, 'Failed to open DAVE identity storage'));
			};
			request.onsuccess = () => {
				if (settled) {
					request.result.close();
					return;
				}
				settled = true;
				this.installDatabase(request.result);
				resolve(request.result);
			};
		});
	}

	private installDatabase(database: IDBDatabase): void {
		this.database = database;
		database.onversionchange = () => {
			database.close();
			this.forgetDatabase(database);
		};
		database.onclose = () => this.forgetDatabase(database);
	}

	private forgetDatabase(database: IDBDatabase): void {
		if (this.database === database) {
			this.database = null;
		}
	}
}

function requireIdentityOwnerKey(identityOwnerKey: string): void {
	if (identityOwnerKey.length === 0 || identityOwnerKey.length > IDENTITY_OWNER_KEY_MAX_LENGTH) {
		throw new Error('DAVE identity owner key is invalid');
	}
}

function requirePeerUserId(peerUserId: string): void {
	if (peerUserId.length === 0 || peerUserId.length > PEER_USER_ID_MAX_LENGTH) {
		throw new Error('DAVE peer verification user identity is invalid');
	}
}

function requireIdentityCoordinates(coordinates: DAVEPersistedIdentityCoordinates): void {
	if (!Number.isSafeInteger(coordinates.keyVersion)) {
		throw new InvalidDAVEPersistentIdentityKeyVersionError();
	}
	if (coordinates.keyVersion <= 0) {
		throw new InvalidDAVEPersistentIdentityKeyVersionError();
	}
	if (coordinates.keyVersion > 0xff) {
		throw new InvalidDAVEPersistentIdentityKeyVersionError();
	}
}

function parseIdentityCoordinates(
	staticClientSessionId: unknown,
	keyVersion: unknown,
): DAVEPersistedIdentityCoordinates {
	const storedStaticClientSessionId = requireStoredStaticClientSessionId(staticClientSessionId);
	if (typeof keyVersion !== 'number') {
		throw new Error('Stored DAVE identity key version is invalid');
	}
	const coordinates = {staticClientSessionId: storedStaticClientSessionId, keyVersion};
	requireIdentityCoordinates(coordinates);
	return coordinates;
}

function peerTrustId(identityOwnerKey: string, peerUserId: string): string {
	return `${identityOwnerKey}\u0000${peerUserId}`;
}

function storedBytes(value: unknown, context: string): Uint8Array {
	if (!(value instanceof ArrayBuffer)) {
		throw new InvalidStoredDAVEBytesError({valueContext: context});
	}
	if (value.byteLength === 0) {
		throw new InvalidStoredDAVEBytesError({valueContext: context});
	}
	if (value.byteLength > STORED_DAVE_KEY_BYTES_MAX) {
		throw new InvalidStoredDAVEBytesError({valueContext: context});
	}
	return new Uint8Array(value.slice(0));
}

function ownedBuffer(bytes: Uint8Array): ArrayBuffer {
	const copy = new Uint8Array(bytes.byteLength);
	copy.set(bytes);
	return copy.buffer;
}

function parseStoredLocalSigningKey(value: unknown, identityOwnerKey: string): StoredLocalSigningKey | null {
	if (value == null) {
		return null;
	}
	if (typeof value !== 'object') {
		throw new Error('Stored DAVE local signing key is invalid');
	}
	const record = value as Record<string, unknown>;
	if (record.id !== identityOwnerKey) {
		throw new Error('Stored DAVE local signing-key owner is invalid');
	}
	const coordinates = parseIdentityCoordinates(record.staticClientSessionId, record.keyVersion);
	return {
		id: identityOwnerKey,
		staticClientSessionId: coordinates.staticClientSessionId,
		keyVersion: coordinates.keyVersion,
		privateKey: ownedBuffer(storedBytes(record.privateKey, 'Stored DAVE local signing key')),
	};
}

function parseStoredPeerPublicKeys(value: unknown): ReadonlyArray<Uint8Array> {
	if (typeof value !== 'object' || value == null) {
		throw new InvalidStoredDAVEPeerTrustError();
	}
	const record = value as Record<string, unknown>;
	if (!Array.isArray(record.publicKeys) || record.publicKeys.length > VERIFIED_PEER_KEYS_MAX) {
		throw new InvalidStoredDAVEPeerTrustError();
	}
	return record.publicKeys.map((key) => storedBytes(key, 'Stored DAVE peer public key'));
}

function signingKeyMatches(key: StoredLocalSigningKey, coordinates: DAVEPersistedIdentityCoordinates): boolean {
	if (key.staticClientSessionId !== coordinates.staticClientSessionId) {
		return false;
	}
	return key.keyVersion === coordinates.keyVersion;
}

function signingKeyRecord(
	identityOwnerKey: string,
	coordinates: DAVEPersistedIdentityCoordinates,
	privateKey: Uint8Array,
): StoredLocalSigningKey {
	return {
		id: identityOwnerKey,
		staticClientSessionId: coordinates.staticClientSessionId,
		keyVersion: coordinates.keyVersion,
		privateKey: ownedBuffer(privateKey),
	};
}

function retainedPeerTrust(id: string, existing: ReadonlyArray<Uint8Array>, publicKey: Uint8Array): StoredPeerTrust {
	const retained = existing.slice(Math.max(0, existing.length - (VERIFIED_PEER_KEYS_MAX - 1)));
	return {id, publicKeys: [...retained.map(ownedBuffer), ownedBuffer(publicKey)]};
}

function requireLocalSigningKeyRequest(request: LoadOrCreateLocalSigningKeyRequest): DAVEPersistedIdentityCoordinates {
	requireIdentityOwnerKey(request.identityOwnerKey);
	const coordinates = {
		staticClientSessionId: requireStoredStaticClientSessionId(request.staticClientSessionId),
		keyVersion: DAVE_PERSISTENT_KEY_VERSION,
	};
	requireIdentityCoordinates(coordinates);
	if (!isDAVESigningPrivateKey(request.generatedPrivateKey)) {
		throw new Error('DAVE generated signing key is invalid');
	}
	return coordinates;
}

function storedLocalSigningKey(privateKey: ArrayBuffer, context: string): Uint8Array {
	const bytes = storedBytes(privateKey, context);
	if (!isDAVESigningPrivateKey(bytes)) {
		bytes.fill(0);
		throw new InvalidStoredDAVEBytesError({valueContext: context});
	}
	return bytes;
}

function requireVerifiedPeerPublicKey(publicKey: Uint8Array): void {
	if (publicKey.byteLength === 0 || publicKey.byteLength > STORED_DAVE_KEY_BYTES_MAX) {
		throw new Error('DAVE peer verification identity is invalid');
	}
}

export class DAVEIdentityStore {
	public readonly persistence: DAVEIdentityPersistence;
	private readonly databaseProvider: DAVEIdentityDatabaseProvider;
	private databaseOwner: DAVEIdentityDatabaseOwner | null = null;
	private keyRange: Pick<typeof IDBKeyRange, 'bound'> | null = null;
	private readonly memoryKeys = new Map<string, StoredLocalSigningKey>();
	private readonly memoryPeerTrust = new Map<string, ReadonlyArray<Uint8Array>>();

	constructor({persistence = DAVEIdentityPersistence.EPHEMERAL, database}: DAVEIdentityStoreOptions) {
		this.persistence = persistence;
		this.databaseProvider = database;
	}

	async loadOrCreateLocalSigningKey(request: LoadOrCreateLocalSigningKeyRequest): Promise<Uint8Array> {
		const coordinates = requireLocalSigningKeyRequest(request);
		if (this.persistence === DAVEIdentityPersistence.EPHEMERAL) {
			return this.loadOrCreateMemorySigningKey(request, coordinates);
		}
		const {identityOwnerKey, generatedPrivateKey} = request;
		const database = await this.openDatabase();
		return runDAVEIdentityIDBTransaction<Uint8Array>({
			database,
			stores: LOCAL_KEY_STORE,
			mode: 'readwrite',
			label: 'local-key transaction',
			start: (control) => {
				const keyStore = control.objectStore(LOCAL_KEY_STORE);
				const keyRequest = keyStore.get(identityOwnerKey);
				keyRequest.onerror = () => {
					control.recordFailure(requestFailure(keyRequest, 'Failed to read DAVE local signing key'));
				};
				keyRequest.onsuccess = () => {
					try {
						const existing = parseStoredLocalSigningKey(keyRequest.result, identityOwnerKey);
						if (existing != null && signingKeyMatches(existing, coordinates)) {
							control.setResult(storedLocalSigningKey(existing.privateKey, 'Stored DAVE local signing key'));
							return;
						}
						const generated = generatedPrivateKey.slice();
						keyStore.put(signingKeyRecord(identityOwnerKey, coordinates, generated));
						control.setResult(generated);
					} catch (error) {
						control.abort(error);
					}
				};
			},
		});
	}

	async loadVerifiedPeerPublicKeys(identityOwnerKey: string, peerUserId: string): Promise<ReadonlyArray<Uint8Array>> {
		requireIdentityOwnerKey(identityOwnerKey);
		requirePeerUserId(peerUserId);
		const id = peerTrustId(identityOwnerKey, peerUserId);
		if (this.persistence === DAVEIdentityPersistence.EPHEMERAL) {
			const stored = this.memoryPeerTrust.get(id);
			if (stored == null) {
				return [];
			}
			return stored.map((key) => key.slice());
		}
		const database = await this.openDatabase();
		return runDAVEIdentityIDBTransaction<ReadonlyArray<Uint8Array>>({
			database,
			stores: PEER_TRUST_STORE,
			mode: 'readonly',
			label: 'peer-trust read',
			start: (control) => {
				const request = control.objectStore(PEER_TRUST_STORE).get(id);
				request.onerror = () => {
					control.recordFailure(requestFailure(request, 'Failed to read DAVE peer trust'));
				};
				request.onsuccess = () => {
					try {
						const value = request.result;
						if (value == null) {
							control.setResult([]);
							return;
						}
						control.setResult(parseStoredPeerPublicKeys(value));
					} catch (error) {
						control.abort(error);
					}
				};
			},
		});
	}

	async addVerifiedPeerPublicKey({
		identityOwnerKey,
		peerUserId,
		publicKey,
	}: AddVerifiedPeerPublicKeyRequest): Promise<void> {
		requireIdentityOwnerKey(identityOwnerKey);
		requirePeerUserId(peerUserId);
		requireVerifiedPeerPublicKey(publicKey);
		const id = peerTrustId(identityOwnerKey, peerUserId);
		if (this.persistence === DAVEIdentityPersistence.EPHEMERAL) {
			this.addMemoryPeerPublicKey(id, publicKey);
			return;
		}
		const database = await this.openDatabase();
		await runDAVEIdentityIDBTransaction<typeof DAVE_IDENTITY_TRANSACTION_COMPLETED>({
			database,
			stores: PEER_TRUST_STORE,
			mode: 'readwrite',
			label: 'peer-trust write',
			start: (control) => {
				const store = control.objectStore(PEER_TRUST_STORE);
				const request = store.get(id);
				request.onerror = () => {
					control.recordFailure(requestFailure(request, 'Failed to read DAVE peer trust'));
				};
				request.onsuccess = () => {
					try {
						const value = request.result;
						let existing: ReadonlyArray<Uint8Array> = [];
						if (value != null) {
							existing = parseStoredPeerPublicKeys(value);
						}
						if (existing.some((key) => constantTimeBytesEqual(key, publicKey))) {
							control.setResult(DAVE_IDENTITY_TRANSACTION_COMPLETED);
							return;
						}
						store.put(retainedPeerTrust(id, existing, publicKey));
						control.setResult(DAVE_IDENTITY_TRANSACTION_COMPLETED);
					} catch (error) {
						control.abort(error);
					}
				};
			},
		});
	}

	async deleteOwnerData(identityOwnerKey: string): Promise<void> {
		requireIdentityOwnerKey(identityOwnerKey);
		this.deleteMemoryOwnerData(identityOwnerKey);
		if (this.persistence === DAVEIdentityPersistence.EPHEMERAL) {
			return;
		}
		const database = await this.openDatabase();
		const keyRange = this.requireKeyRange();
		await runDAVEIdentityIDBTransaction<typeof DAVE_IDENTITY_TRANSACTION_COMPLETED>({
			database,
			stores: [LOCAL_KEY_STORE, PEER_TRUST_STORE],
			mode: 'readwrite',
			label: 'identity-owner deletion',
			start: (control) => {
				control.objectStore(LOCAL_KEY_STORE).delete(identityOwnerKey);
				control
					.objectStore(PEER_TRUST_STORE)
					.delete(keyRange.bound(`${identityOwnerKey}\u0000`, `${identityOwnerKey}\u0001`, false, true));
				control.setResult(DAVE_IDENTITY_TRANSACTION_COMPLETED);
			},
		});
	}

	private loadOrCreateMemorySigningKey(
		{identityOwnerKey, generatedPrivateKey}: LoadOrCreateLocalSigningKeyRequest,
		coordinates: DAVEPersistedIdentityCoordinates,
	): Uint8Array {
		const existing = this.memoryKeys.get(identityOwnerKey);
		if (existing != null && signingKeyMatches(existing, coordinates)) {
			return storedLocalSigningKey(existing.privateKey, 'In-memory DAVE local signing key');
		}
		const generated = generatedPrivateKey.slice();
		this.memoryKeys.set(identityOwnerKey, signingKeyRecord(identityOwnerKey, coordinates, generated));
		return generated;
	}

	private addMemoryPeerPublicKey(id: string, publicKey: Uint8Array): void {
		const existing = this.memoryPeerTrust.get(id) ?? [];
		if (existing.some((key) => constantTimeBytesEqual(key, publicKey))) {
			return;
		}
		const trust = retainedPeerTrust(id, existing, publicKey);
		this.memoryPeerTrust.set(
			id,
			trust.publicKeys.map((key) => new Uint8Array(key)),
		);
	}

	private deleteMemoryOwnerData(identityOwnerKey: string): void {
		const key = this.memoryKeys.get(identityOwnerKey);
		if (key != null) {
			new Uint8Array(key.privateKey).fill(0);
			this.memoryKeys.delete(identityOwnerKey);
		}
		const prefix = `${identityOwnerKey}\u0000`;
		for (const id of [...this.memoryPeerTrust.keys()]) {
			if (id.startsWith(prefix)) {
				this.memoryPeerTrust.delete(id);
			}
		}
	}

	private openDatabase(): Promise<IDBDatabase> {
		if (this.databaseOwner == null) {
			const database = this.databaseProvider();
			if (database == null) {
				return Promise.reject(new Error('IndexedDB is unavailable for DAVE identity storage'));
			}
			this.databaseOwner = new DAVEIdentityDatabaseOwner(database.factory);
			this.keyRange = database.keyRange;
		}
		return this.databaseOwner.open();
	}

	private requireKeyRange(): Pick<typeof IDBKeyRange, 'bound'> {
		if (this.keyRange == null) {
			throw new Error('DAVE identity storage key range is unavailable');
		}
		return this.keyRange;
	}
}
