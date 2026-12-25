// SPDX-License-Identifier: AGPL-3.0-or-later

import DAVEModuleFactory, {
	type Codec as DAVECodecHandle,
	type Decryptor as DAVEDecryptorHandle,
	type MediaType as DAVEMediaTypeHandle,
	type OutboundEncryptor as DAVEOutboundEncryptorHandle,
	type OutboundLane as DAVEOutboundLaneHandle,
	type Session as DAVESessionHandle,
	type SignaturePrivateKey as DAVESignaturePrivateKeyHandle,
	type TransientKeys as DAVETransientKeysHandle,
	type MainModule,
} from '../../wasm/libdave/libdave.js';
import {throwCollectedFailures} from '../internal/AggregateOperations';
import {UINT64_MAX} from '../internal/UnsignedIntegerBounds';
import {QUIC_KEYFRAME_STREAM_LEN_MAX} from '../protocol/VoiceCodecContract.generated';
import {VOICE_DAVE_PROTOCOL_VERSION, VoiceOpcode} from '../protocol/VoiceOpcode.generated';
import {VoiceGatewayFrameBytesMax, voiceClientDAVEPayloadBytesMax} from '../protocol/VoiceProtocol';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {DAVE_PUBLIC_KEY_BYTES} from './DAVECrypto';
import {DAVE_SIGNING_PRIVATE_KEY_BYTES} from './DAVEDeviceSigningKey';
import {DAVE_PERSISTENT_KEY_VERSION, DAVEIdentityPersistence, type DAVEIdentityStore} from './DAVEIdentityStore';

export type DAVEModule = MainModule;

export const DAVEMediaKind = Object.freeze({
	AUDIO: 0,
	VIDEO: 1,
} as const);

export type DAVEMediaKind = (typeof DAVEMediaKind)[keyof typeof DAVEMediaKind];

export const DAVECodecId = Object.freeze({
	OPUS: 1,
	VP8: 2,
	VP9: 3,
	H264: 4,
	H265: 5,
	AV1: 6,
} as const);

export type DAVECodecId = (typeof DAVECodecId)[keyof typeof DAVECodecId];

export interface DAVEKeyRatchet {
	readonly cipherSuite: number;
	readonly baseSecret: Uint8Array;
}

export interface DAVERosterEntry {
	readonly userId: string;
	readonly identity: Uint8Array;
}

export interface DAVEPersistentPublicKey {
	readonly keyVersion: number;
	readonly publicKey: Uint8Array;
	readonly signature: Uint8Array;
}

export interface DAVECommitResult {
	readonly failed: boolean;
	readonly ignored: boolean;
	readonly roster: ReadonlyArray<DAVERosterEntry> | null;
}

export interface DAVEModuleAssets {
	readonly libdaveWasmUrl: string;
}

export interface DAVEModuleLoaderOptions {
	readonly assets: DAVEModuleAssets;
	readonly logger: VoiceClientLogger | null;
}

export interface PrepareDAVELocalIdentityRequest {
	readonly module: DAVEModule;
	readonly store: DAVEIdentityStore;
	readonly identityOwnerKey: string;
	readonly staticClientSessionId: string;
}

export interface CreateDAVESessionRequest {
	readonly module: DAVEModule;
	readonly context: string;
	readonly authSessionId: string;
}

const DAVEWASMLogStream = Object.freeze({
	STDOUT: 'stdout',
	STDERR: 'stderr',
} as const);

type DAVEWASMLogStream = (typeof DAVEWASMLogStream)[keyof typeof DAVEWASMLogStream];

const DAVE_MEDIA_BASE_SECRET_BYTES = 48;
const DAVE_CIPHER_SUITE_ID_MAX = 0xffff;
const DAVE_EPOCH_AUTHENTICATOR_BYTES = 48;
const DAVE_STREAM_PREVIEW_EXPORT_BYTES = 8 + 48;
const DAVE_SIGNATURE_BYTES_MIN = 3_317;
const DAVE_SIGNATURE_BYTES_MAX = 3_381;
const DAVE_TRANSFORM_SUPPLEMENTAL_BYTES_MAX = 83;
const DAVE_FRAME_BUFFER_BYTES_MAX = QUIC_KEYFRAME_STREAM_LEN_MAX + DAVE_TRANSFORM_SUPPLEMENTAL_BYTES_MAX;
const DAVE_FRAME_BUFFER_INITIAL_BYTES = 2_048;
const DAVE_USER_ID_DECIMAL_DIGITS_MAX = 20;
const DAVE_FFI_BUFFER_BYTES_MAX = 16 * 1_024 * 1_024;
const DAVE_WASM_POINTER_BYTES = 4;
const DAVE_ROSTER_ENTRY_ACCOUNTING_BYTES = 8;
const DAVE_USER_ID_DECIMAL_PATTERN = /^(0|[1-9][0-9]*)$/;

function DAVEWASMPrint(logger: VoiceClientLogger | null, stream: DAVEWASMLogStream): (line: string) => void {
	return (line: string): void => {
		if (logger == null || line.length === 0) {
			return;
		}
		if (stream === DAVEWASMLogStream.STDERR) {
			logger.warn('voice.dave_wasm.output_emitted', {stream, lineCodeUnitLength: line.length});
			return;
		}
		logger.debug('voice.dave_wasm.output_emitted', {stream, lineCodeUnitLength: line.length});
	};
}

export class DAVEModuleLoader {
	private pendingModule: Promise<DAVEModule> | null = null;

	constructor(private readonly options: DAVEModuleLoaderOptions) {}

	async load(): Promise<DAVEModule> {
		if (this.pendingModule == null) {
			this.pendingModule = this.createPendingModule();
		}
		return this.pendingModule;
	}

	private async createPendingModule(): Promise<DAVEModule> {
		const {assets, logger} = this.options;
		try {
			return await DAVEModuleFactory({
				locateFile: () => assets.libdaveWasmUrl,
				print: DAVEWASMPrint(logger, DAVEWASMLogStream.STDOUT),
				printErr: DAVEWASMPrint(logger, DAVEWASMLogStream.STDERR),
			});
		} catch (error) {
			this.pendingModule = null;
			throw error;
		}
	}
}

function mediaTypeHandle(module: DAVEModule, kind: DAVEMediaKind): DAVEMediaTypeHandle {
	if (kind === DAVEMediaKind.VIDEO) {
		return module.MediaType.Video;
	}
	if (kind === DAVEMediaKind.AUDIO) {
		return module.MediaType.Audio;
	}
	throw new Error(`Unsupported DAVE media kind: ${String(kind)}`);
}

function outboundLaneHandle(module: DAVEModule, kind: DAVEMediaKind): DAVEOutboundLaneHandle {
	if (kind === DAVEMediaKind.VIDEO) {
		return module.OutboundLane.CameraVideo;
	}
	if (kind === DAVEMediaKind.AUDIO) {
		return module.OutboundLane.Microphone;
	}
	throw new Error(`Unsupported DAVE media kind: ${String(kind)}`);
}

function codecHandle(module: DAVEModule, codec: DAVECodecId): DAVECodecHandle {
	switch (codec) {
		case DAVECodecId.OPUS:
			return module.Codec.Opus;
		case DAVECodecId.VP8:
			return module.Codec.VP8;
		case DAVECodecId.VP9:
			return module.Codec.VP9;
		case DAVECodecId.H264:
			return module.Codec.H264;
		case DAVECodecId.H265:
			return module.Codec.H265;
		case DAVECodecId.AV1:
			return module.Codec.AV1;
		default:
			throw new Error(`Unsupported DAVE codec: ${String(codec)}`);
	}
}

function toNumberArray(bytes: Uint8Array): Array<number> {
	return Array.from(bytes);
}

function ratchetToJS(ratchet: DAVEKeyRatchet): {cipherSuite: number; baseSecret: Array<number>} {
	return {cipherSuite: ratchet.cipherSuite, baseSecret: toNumberArray(ratchet.baseSecret)};
}

function isRecord(value: unknown): value is Record<string, unknown> {
	if (value == null) {
		return false;
	}
	if (Array.isArray(value)) {
		return false;
	}
	if (value instanceof Uint8Array) {
		return false;
	}
	return typeof value === 'object';
}

interface ValidateByteSequenceLengthArgs {
	readonly length: number;
	readonly field: string;
	readonly minimum: number;
	readonly maximum: number;
}

interface ReadWASMBytesRequest {
	readonly value: unknown;
	readonly field: string;
	readonly minimum: number;
	readonly maximum: number;
}

function validateByteSequenceLength({length, field, minimum, maximum}: ValidateByteSequenceLengthArgs): void {
	if (!Number.isSafeInteger(length)) {
		throw new Error(`DAVE ${field} byte length is not a safe integer`);
	}
	if (length < minimum) {
		throw new Error(`DAVE ${field} is shorter than ${minimum} bytes`);
	}
	if (length > maximum) {
		throw new Error(`DAVE ${field} exceeds ${maximum} bytes`);
	}
}

function readWASMBytes({value, field, minimum, maximum}: ReadWASMBytesRequest): Uint8Array {
	if (value instanceof Uint8Array) {
		validateByteSequenceLength({length: value.byteLength, field, minimum, maximum});
		return value.slice();
	}
	if (!Array.isArray(value)) {
		throw new Error(`DAVE ${field} is not a byte sequence`);
	}
	validateByteSequenceLength({length: value.length, field, minimum, maximum});
	const bytes = new Uint8Array(value.length);
	for (let index = 0; index < value.length; index += 1) {
		const byte: unknown = value[index];
		if (typeof byte !== 'number') {
			throw new Error(`DAVE ${field} contains a non-number byte`);
		}
		if (!Number.isSafeInteger(byte)) {
			throw new Error(`DAVE ${field} contains a non-integer byte`);
		}
		if (byte < 0) {
			throw new Error(`DAVE ${field} contains a negative byte`);
		}
		if (byte > 0xff) {
			throw new Error(`DAVE ${field} contains a byte larger than 255`);
		}
		bytes[index] = byte;
	}
	return bytes;
}

function wipeWASMBytes(value: unknown): void {
	if (value instanceof Uint8Array) {
		value.fill(0);
		return;
	}
	if (Array.isArray(value)) {
		value.fill(0);
	}
}

function JSRatchetToDAVE(value: unknown): DAVEKeyRatchet | null {
	if (value == null) {
		return null;
	}
	if (!isRecord(value)) {
		throw new Error('DAVE key ratchet is not an object');
	}
	const cipherSuite = value.cipherSuite;
	if (typeof cipherSuite !== 'number') {
		throw new Error('DAVE key ratchet cipher suite is not a number');
	}
	if (!Number.isSafeInteger(cipherSuite)) {
		throw new Error('DAVE key ratchet cipher suite is not a safe integer');
	}
	if (cipherSuite < 0) {
		throw new Error('DAVE key ratchet cipher suite is negative');
	}
	if (cipherSuite > DAVE_CIPHER_SUITE_ID_MAX) {
		throw new Error('DAVE key ratchet cipher suite exceeds the uint16 range');
	}
	const rawBaseSecret = value.baseSecret;
	try {
		const baseSecret = readWASMBytes({
			value: rawBaseSecret,
			field: 'key ratchet base secret',
			minimum: DAVE_MEDIA_BASE_SECRET_BYTES,
			maximum: DAVE_MEDIA_BASE_SECRET_BYTES,
		});
		return {cipherSuite, baseSecret};
	} finally {
		wipeWASMBytes(rawBaseSecret);
	}
}

export function requireCanonicalDAVEUserId(userId: string): string {
	if (userId.length > DAVE_USER_ID_DECIMAL_DIGITS_MAX || !DAVE_USER_ID_DECIMAL_PATTERN.test(userId)) {
		throw new Error('DAVE user ID must be a canonical unsigned decimal integer');
	}
	if (BigInt(userId) > UINT64_MAX) {
		throw new Error('DAVE user ID exceeds uint64');
	}
	return userId;
}

function addBoundedDAVEFFIBytes(current: number, additional: number, field: string): number {
	if (!Number.isSafeInteger(current)) {
		throw new Error(`DAVE ${field} byte accounting is invalid`);
	}
	if (current < 0) {
		throw new Error(`DAVE ${field} byte accounting is invalid`);
	}
	if (!Number.isSafeInteger(additional)) {
		throw new Error(`DAVE ${field} byte accounting increment is invalid`);
	}
	if (additional < 0) {
		throw new Error(`DAVE ${field} byte accounting increment is invalid`);
	}
	const total = current + additional;
	if (!Number.isSafeInteger(total)) {
		throw new Error(`DAVE ${field} exceeds the FFI byte limit`);
	}
	if (total > DAVE_FFI_BUFFER_BYTES_MAX) {
		throw new Error(`DAVE ${field} exceeds the FFI byte limit`);
	}
	return total;
}

function recognizedUserIdsToJS(recognizedUserIds: ReadonlySet<string>): Array<string> {
	let ffiBytes = addBoundedDAVEFFIBytes(
		0,
		recognizedUserIds.size * DAVE_WASM_POINTER_BYTES,
		'recognized participant input',
	);
	const validated: Array<string> = [];
	for (const userId of recognizedUserIds) {
		requireCanonicalDAVEUserId(userId);
		ffiBytes = addBoundedDAVEFFIBytes(ffiBytes, userId.length + 1, 'recognized participant input');
		validated.push(userId);
	}
	return validated;
}

function rosterFromJS(value: unknown): ReadonlyArray<DAVERosterEntry> | null {
	if (value == null) {
		return null;
	}
	if (!isRecord(value)) {
		throw new Error('DAVE roster update is not an object');
	}
	const entries: Array<DAVERosterEntry> = [];
	let outputBytes = 0;
	for (const userId in value) {
		if (!Object.hasOwn(value, userId)) {
			continue;
		}
		requireCanonicalDAVEUserId(userId);
		const identity = readWASMBytes({
			value: value[userId],
			field: 'roster identity',
			minimum: 0,
			maximum: DAVE_PUBLIC_KEY_BYTES,
		});
		outputBytes = addBoundedDAVEFFIBytes(
			outputBytes,
			DAVE_ROSTER_ENTRY_ACCOUNTING_BYTES + userId.length + identity.byteLength,
			'roster output',
		);
		if (identity.byteLength !== 0 && identity.byteLength !== DAVE_PUBLIC_KEY_BYTES) {
			throw new Error('DAVE roster identity has an invalid byte length');
		}
		entries.push(Object.freeze({userId, identity}));
	}
	return Object.freeze(entries);
}

function parsePersistentPublicKey(value: unknown): DAVEPersistentPublicKey {
	if (!isRecord(value)) {
		throw new Error('DAVE persistent identity is not an object');
	}
	if (value.keyVersion !== DAVE_PERSISTENT_KEY_VERSION) {
		throw new Error('DAVE persistent identity key version is invalid');
	}
	const publicKey = readWASMBytes({
		value: value.publicKey,
		field: 'persistent identity public key',
		minimum: DAVE_PUBLIC_KEY_BYTES,
		maximum: DAVE_PUBLIC_KEY_BYTES,
	});
	const signature = readWASMBytes({
		value: value.signature,
		field: 'persistent identity self-signature',
		minimum: DAVE_SIGNATURE_BYTES_MIN,
		maximum: DAVE_SIGNATURE_BYTES_MAX,
	});
	return Object.freeze({keyVersion: DAVE_PERSISTENT_KEY_VERSION, publicKey, signature});
}

function validateControlPayload(payload: Uint8Array, field: string, maximum: number): void {
	validateByteSequenceLength({
		length: payload.byteLength,
		field,
		minimum: 1,
		maximum,
	});
}

export function requireDAVEProtocolVersion(module: DAVEModule): number {
	const maxSupportedProtocolVersion = module.MaxSupportedProtocolVersion();
	if (maxSupportedProtocolVersion !== VOICE_DAVE_PROTOCOL_VERSION) {
		throw new Error(
			`DAVE library protocol version mismatch: expected ${VOICE_DAVE_PROTOCOL_VERSION}, received ${maxSupportedProtocolVersion}`,
		);
	}
	return maxSupportedProtocolVersion;
}

export class DAVELocalIdentity {
	private released = false;

	private constructor(
		private readonly transientKeys: DAVETransientKeysHandle,
		public readonly persistentPublicKey: DAVEPersistentPublicKey | null,
	) {}

	static async prepare({
		module,
		store,
		identityOwnerKey,
		staticClientSessionId,
	}: PrepareDAVELocalIdentityRequest): Promise<DAVELocalIdentity> {
		const protocolVersion = requireDAVEProtocolVersion(module);
		const transientKeys = new module.TransientKeys();
		try {
			const generatedPrivateKey = readWASMBytes({
				value: transientKeys.GetTransientPrivateKeyBytes(protocolVersion),
				field: 'generated signing private key',
				minimum: DAVE_SIGNING_PRIVATE_KEY_BYTES,
				maximum: DAVE_SIGNING_PRIVATE_KEY_BYTES,
			});
			let privateKey: Uint8Array;
			try {
				privateKey = await store.loadOrCreateLocalSigningKey({
					identityOwnerKey,
					staticClientSessionId,
					generatedPrivateKey,
				});
			} finally {
				generatedPrivateKey.fill(0);
			}
			const privateKeyArray = toNumberArray(privateKey);
			privateKey.fill(0);
			try {
				if (!transientKeys.SetTransientPrivateKey(protocolVersion, privateKeyArray)) {
					throw new Error('DAVE signing key is invalid');
				}
			} finally {
				privateKeyArray.fill(0);
			}
			let persistentPublicKey: DAVEPersistentPublicKey | null = null;
			if (store.persistence === DAVEIdentityPersistence.DEVICE) {
				persistentPublicKey = parsePersistentPublicKey(
					transientKeys.GetTransientPersistentPublicKey(protocolVersion, staticClientSessionId),
				);
			}
			return new DAVELocalIdentity(transientKeys, persistentPublicKey);
		} catch (error) {
			transientKeys.delete();
			throw error;
		}
	}

	signatureKey(protocolVersion: number): DAVESignaturePrivateKeyHandle {
		this.requireLive();
		const signatureKey = this.transientKeys.GetTransientPrivateKey(protocolVersion);
		if (signatureKey == null) {
			throw new Error(`DAVE identity for protocol version ${protocolVersion} has no signing key`);
		}
		return signatureKey;
	}

	identityPublicKey(protocolVersion: number): Uint8Array {
		this.requireLive();
		return readWASMBytes({
			value: this.transientKeys.GetTransientPublicKey(protocolVersion),
			field: 'signing public key',
			minimum: DAVE_PUBLIC_KEY_BYTES,
			maximum: DAVE_PUBLIC_KEY_BYTES,
		});
	}

	free(): void {
		if (this.released) {
			return;
		}
		this.released = true;
		const failures: Array<unknown> = [];
		try {
			this.transientKeys.Clear();
		} catch (error) {
			failures.push(error);
		}
		try {
			this.transientKeys.delete();
		} catch (error) {
			failures.push(error);
		}
		throwCollectedFailures({failures, message: 'DAVE identity release failed'});
	}

	private requireLive(): void {
		if (this.released) {
			throw new Error('DAVE identity was used after release');
		}
	}
}

export class DAVESession {
	private readonly handle: DAVESessionHandle;

	constructor({module, context, authSessionId}: CreateDAVESessionRequest) {
		if (authSessionId.length === 0) {
			throw new Error('DAVE auth session identity must be non-empty');
		}
		this.handle = new module.Session(context, authSessionId, () => {});
	}

	init(protocolVersion: number, groupId: bigint, selfUserId: string, identity: DAVELocalIdentity): void {
		requireCanonicalDAVEUserId(selfUserId);
		if (groupId < 0n || groupId > UINT64_MAX) {
			throw new Error('DAVE group ID exceeds uint64');
		}
		const signatureKey = identity.signatureKey(protocolVersion);
		try {
			this.handle.Init(protocolVersion, groupId, selfUserId, signatureKey);
		} finally {
			signatureKey.delete();
		}
	}

	getProtocolVersion(): number {
		return this.handle.GetProtocolVersion();
	}

	setExternalSender(externalSenderPackage: Uint8Array): void {
		validateControlPayload(externalSenderPackage, 'external sender package', VoiceGatewayFrameBytesMax.DEFAULT);
		this.handle.SetExternalSender(toNumberArray(externalSenderPackage));
	}

	getMarshalledKeyPackage(): Uint8Array {
		return readWASMBytes({
			value: this.handle.GetMarshalledKeyPackage(),
			field: 'marshalled key package',
			minimum: 1,
			maximum: voiceClientDAVEPayloadBytesMax(VoiceOpcode.MLS_KEY_PACKAGE),
		});
	}

	processProposals(proposals: Uint8Array, recognizedUserIds: ReadonlySet<string>): Uint8Array | null {
		validateControlPayload(proposals, 'proposal payload', VoiceGatewayFrameBytesMax.MLS_INPUT);
		const result: unknown = this.handle.ProcessProposals(
			toNumberArray(proposals),
			recognizedUserIdsToJS(recognizedUserIds),
		);
		if (result == null) {
			return null;
		}
		return readWASMBytes({
			value: result,
			field: 'commit welcome',
			minimum: 1,
			maximum: voiceClientDAVEPayloadBytesMax(VoiceOpcode.MLS_COMMIT_WELCOME),
		});
	}

	processCommit(commit: Uint8Array): DAVECommitResult {
		validateControlPayload(commit, 'commit payload', VoiceGatewayFrameBytesMax.MLS);
		const result: unknown = this.handle.ProcessCommit(toNumberArray(commit));
		if (!isRecord(result)) {
			throw new Error('DAVE commit result is not an object');
		}
		if (typeof result.failed !== 'boolean') {
			throw new Error('DAVE commit result has an invalid failed flag');
		}
		if (typeof result.ignored !== 'boolean') {
			throw new Error('DAVE commit result has an invalid ignored flag');
		}
		return {failed: result.failed, ignored: result.ignored, roster: rosterFromJS(result.rosterUpdate)};
	}

	processWelcome(welcome: Uint8Array, recognizedUserIds: ReadonlySet<string>): ReadonlyArray<DAVERosterEntry> | null {
		validateControlPayload(welcome, 'welcome payload', VoiceGatewayFrameBytesMax.MLS);
		return rosterFromJS(this.handle.ProcessWelcome(toNumberArray(welcome), recognizedUserIdsToJS(recognizedUserIds)));
	}

	getKeyRatchet(userId: string): DAVEKeyRatchet | null {
		return JSRatchetToDAVE(this.handle.GetKeyRatchet(userId));
	}

	getLastEpochAuthenticator(): Uint8Array {
		return readWASMBytes({
			value: this.handle.GetLastEpochAuthenticator(),
			field: 'epoch authenticator',
			minimum: DAVE_EPOCH_AUTHENTICATOR_BYTES,
			maximum: DAVE_EPOCH_AUTHENTICATOR_BYTES,
		});
	}

	getStreamPreviewSecret(): Uint8Array {
		return readWASMBytes({
			value: this.handle.GetStreamPreviewSecret(),
			field: 'stream preview secret',
			minimum: DAVE_STREAM_PREVIEW_EXPORT_BYTES,
			maximum: DAVE_STREAM_PREVIEW_EXPORT_BYTES,
		});
	}

	free(): void {
		const failures: Array<unknown> = [];
		try {
			this.handle.Reset();
		} catch (error) {
			failures.push(error);
		}
		try {
			this.handle.delete();
		} catch (error) {
			failures.push(error);
		}
		throwCollectedFailures({failures, message: 'DAVE session release failed'});
	}
}

function processedFrameLength(codec: DAVECodecId, frame: Uint8Array): number {
	if (codec !== DAVECodecId.H264 && codec !== DAVECodecId.H265) {
		return frame.byteLength;
	}
	let length = frame.byteLength;
	for (let i = frame.indexOf(1, 2); i >= 0; i = frame.indexOf(1, i + 1)) {
		if (frame[i - 1] === 0 && frame[i - 2] === 0 && (i === 2 || frame[i - 3] !== 0)) {
			length++;
		}
	}
	return length;
}

function validateFrameByteLength(frame: Uint8Array): void {
	if (frame.byteLength === 0) {
		throw new RangeError('DAVE media frame must not be empty');
	}
	if (frame.byteLength > QUIC_KEYFRAME_STREAM_LEN_MAX) {
		throw new RangeError(`DAVE media frame exceeds ${QUIC_KEYFRAME_STREAM_LEN_MAX} bytes`);
	}
}

function validateFrameBufferCapacity(requiredCapacity: number, frameByteLength: number): void {
	if (!Number.isSafeInteger(requiredCapacity)) {
		throw new RangeError('DAVE frame buffer capacity is not a safe integer');
	}
	if (requiredCapacity < frameByteLength) {
		throw new RangeError('DAVE frame buffer capacity is smaller than the input frame');
	}
	if (requiredCapacity > DAVE_FRAME_BUFFER_BYTES_MAX) {
		throw new RangeError(`DAVE frame buffer capacity exceeds ${DAVE_FRAME_BUFFER_BYTES_MAX} bytes`);
	}
}

class DAVEFrameBuffer {
	private pointerValue = 0;
	private capacityValue = 0;
	private released = false;

	constructor(private readonly module: DAVEModule) {}

	prepare(frame: Uint8Array, requiredCapacity: number): void {
		if (this.released) {
			throw new Error('DAVE frame buffer was used after release');
		}
		validateFrameByteLength(frame);
		validateFrameBufferCapacity(requiredCapacity, frame.byteLength);
		this.ensureCapacity(requiredCapacity);
		this.module.HEAPU8.set(frame, this.pointerValue);
	}

	pointer(): number {
		if (this.pointerValue === 0) {
			throw new Error('DAVE frame buffer has not been allocated');
		}
		return this.pointerValue;
	}

	capacity(): number {
		if (this.capacityValue === 0) {
			throw new Error('DAVE frame buffer has no capacity');
		}
		return this.capacityValue;
	}

	copyWrittenBytesInto(written: number, out: Uint8Array): number {
		if (!Number.isSafeInteger(written)) {
			throw new Error('DAVE transform returned a non-integer byte count');
		}
		if (written <= 0) {
			throw new Error('DAVE transform returned a non-positive byte count');
		}
		if (written > this.capacityValue) {
			throw new Error('DAVE transform wrote beyond its frame buffer capacity');
		}
		if (written > out.byteLength) {
			throw new Error('DAVE transform wrote beyond its output capacity');
		}
		out.set(this.module.HEAPU8.subarray(this.pointerValue, this.pointerValue + written));
		return written;
	}

	release(): void {
		if (this.released) {
			return;
		}
		this.released = true;
		if (this.pointerValue === 0) {
			return;
		}
		this.module.HEAPU8.fill(0, this.pointerValue, this.pointerValue + this.capacityValue);
		this.module._free(this.pointerValue);
		this.pointerValue = 0;
		this.capacityValue = 0;
	}

	private ensureCapacity(requiredCapacity: number): void {
		if (this.capacityValue >= requiredCapacity) {
			return;
		}
		let replacementCapacity = this.capacityValue;
		if (replacementCapacity === 0) {
			replacementCapacity = DAVE_FRAME_BUFFER_INITIAL_BYTES;
		}
		while (replacementCapacity < requiredCapacity) {
			replacementCapacity = Math.min(replacementCapacity * 2, DAVE_FRAME_BUFFER_BYTES_MAX);
		}
		const replacementPointer = this.module._malloc(replacementCapacity);
		if (replacementPointer === 0) {
			throw new Error(`DAVE failed to allocate a ${replacementCapacity}-byte frame buffer`);
		}
		if (this.pointerValue !== 0) {
			this.module.HEAPU8.fill(0, this.pointerValue, this.pointerValue + this.capacityValue);
			this.module._free(this.pointerValue);
		}
		this.pointerValue = replacementPointer;
		this.capacityValue = replacementCapacity;
	}
}

export class DAVEEncryptor {
	private readonly handle: DAVEOutboundEncryptorHandle;
	private readonly frameBuffer: DAVEFrameBuffer;

	constructor(private readonly module: DAVEModule) {
		this.handle = new module.OutboundEncryptor();
		this.frameBuffer = new DAVEFrameBuffer(module);
	}

	setKeyRatchet(ratchet: DAVEKeyRatchet): boolean {
		const JS = ratchetToJS(ratchet);
		try {
			return this.handle.SetKeyRatchet(JS);
		} finally {
			JS.baseSecret.fill(0);
		}
	}

	encrypt(kind: DAVEMediaKind, SSRC: number, codec: DAVECodecId, frame: Uint8Array, out: Uint8Array): number {
		const mediaType = mediaTypeHandle(this.module, kind);
		const lane = outboundLaneHandle(this.module, kind);
		const codecValue = codecHandle(this.module, codec);
		validateFrameByteLength(frame);
		const maximumCiphertextBytes = this.handle.GetMaxCiphertextByteSize(mediaType, processedFrameLength(codec, frame));
		validateFrameBufferCapacity(maximumCiphertextBytes, frame.byteLength);
		if (maximumCiphertextBytes > out.byteLength) {
			return -maximumCiphertextBytes;
		}
		this.frameBuffer.prepare(frame, maximumCiphertextBytes);
		const written = this.handle.Encrypt(
			lane,
			codecValue,
			SSRC,
			this.frameBuffer.pointer(),
			frame.byteLength,
			this.frameBuffer.capacity(),
		);
		if (written === 0) {
			return 0;
		}
		return this.frameBuffer.copyWrittenBytesInto(written, out);
	}

	free(): void {
		const failures: Array<unknown> = [];
		try {
			this.handle.delete();
		} catch (error) {
			failures.push(error);
		}
		try {
			this.frameBuffer.release();
		} catch (error) {
			failures.push(error);
		}
		throwCollectedFailures({failures, message: 'DAVE encryptor release failed'});
	}
}

export class DAVEDecryptor {
	private readonly handle: DAVEDecryptorHandle;
	private readonly frameBuffer: DAVEFrameBuffer;

	constructor(private readonly module: DAVEModule) {
		this.handle = new module.Decryptor();
		this.frameBuffer = new DAVEFrameBuffer(module);
	}

	transitionToKeyRatchet(ratchet: DAVEKeyRatchet): void {
		const JS = ratchetToJS(ratchet);
		try {
			this.handle.TransitionToKeyRatchet(JS);
		} finally {
			JS.baseSecret.fill(0);
		}
	}

	decrypt(kind: DAVEMediaKind, frame: Uint8Array, out: Uint8Array): number {
		const mediaType = mediaTypeHandle(this.module, kind);
		validateFrameByteLength(frame);
		const maximumPlaintextBytes = this.handle.GetMaxPlaintextByteSize(mediaType, frame.byteLength);
		validateFrameBufferCapacity(maximumPlaintextBytes, frame.byteLength);
		if (maximumPlaintextBytes > out.byteLength) {
			return -maximumPlaintextBytes;
		}
		this.frameBuffer.prepare(frame, maximumPlaintextBytes);
		const written = this.handle.Decrypt(
			mediaType,
			this.frameBuffer.pointer(),
			frame.byteLength,
			this.frameBuffer.capacity(),
		);
		if (written === 0) {
			return 0;
		}
		return this.frameBuffer.copyWrittenBytesInto(written, out);
	}

	free(): void {
		const failures: Array<unknown> = [];
		try {
			this.handle.delete();
		} catch (error) {
			failures.push(error);
		}
		try {
			this.frameBuffer.release();
		} catch (error) {
			failures.push(error);
		}
		throwCollectedFailures({failures, message: 'DAVE decryptor release failed'});
	}
}
