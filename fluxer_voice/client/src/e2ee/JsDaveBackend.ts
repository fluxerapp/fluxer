// SPDX-License-Identifier: AGPL-3.0-or-later

import {throwCollectedFailures} from '../internal/AggregateOperations';
import {UINT32_MAX} from '../internal/UnsignedIntegerBounds';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {constantTimeBytesEqual} from './DAVECrypto';
import {requireDAVEConnectionId} from './DAVEIdentity';
import {
	type DAVECodecId,
	DAVEDecryptor,
	DAVEEncryptor,
	type DAVEKeyRatchet,
	type DAVELocalIdentity,
	DAVEMediaKind,
	type DAVEModule,
	type DAVERosterEntry,
	DAVESession,
	requireCanonicalDAVEUserId,
	requireDAVEProtocolVersion,
} from './DAVEWASM';

export const DAVE_SESSION_CONTEXT = 'fluxervoice';

export const DAVECommitOutcome = Object.freeze({
	APPLIED: 0,
	IGNORED: 1,
	FAILED: 2,
} as const);

export type DAVECommitOutcome = (typeof DAVECommitOutcome)[keyof typeof DAVECommitOutcome];

export interface JsDaveMlsOptions {
	readonly module: DAVEModule;
	readonly identity: DAVELocalIdentity;
	readonly identityHandle: number;
	readonly userId: string;
	readonly connectionId: string;
	readonly logger: VoiceClientLogger | null;
	readonly onAbort: (report: string) => void;
}

function userIdText(userId: bigint): string {
	return requireCanonicalDAVEUserId(userId.toString());
}

interface SenderDecryptors {
	readonly audio: DAVEDecryptor;
	readonly video: DAVEDecryptor;
}

function freeSenderDecryptors(decryptors: SenderDecryptors, failures: Array<unknown>): void {
	for (const decryptor of [decryptors.audio, decryptors.video]) {
		try {
			decryptor.free();
		} catch (error) {
			failures.push(error);
		}
	}
}

function requireSsrc(ssrc: number): number {
	if (!Number.isInteger(ssrc) || ssrc < 0 || ssrc > UINT32_MAX) {
		throw new Error('DAVE SSRC exceeds uint32');
	}
	return ssrc;
}

const KEY_RATCHET_SECRET_BYTES = 48;
const KEY_RATCHET_SUITE_BYTES = 2;

function encodeKeyRatchet(ratchet: DAVEKeyRatchet): Uint8Array {
	if (!Number.isInteger(ratchet.cipherSuite) || ratchet.cipherSuite < 0 || ratchet.cipherSuite > 0xffff) {
		throw new Error('DAVE key ratchet cipher suite exceeds uint16');
	}
	if (ratchet.baseSecret.byteLength !== KEY_RATCHET_SECRET_BYTES) {
		throw new Error('DAVE key ratchet base secret has the wrong length');
	}
	const out = new Uint8Array(KEY_RATCHET_SUITE_BYTES + KEY_RATCHET_SECRET_BYTES);
	new DataView(out.buffer).setUint16(0, ratchet.cipherSuite, true);
	out.set(ratchet.baseSecret, KEY_RATCHET_SUITE_BYTES);
	return out;
}

function keyRatchet(cipherSuite: number, baseSecret: Uint8Array): DAVEKeyRatchet {
	if (baseSecret.byteLength !== KEY_RATCHET_SECRET_BYTES) {
		throw new Error('DAVE key ratchet base secret has the wrong length');
	}
	return {cipherSuite, baseSecret: baseSecret.slice()};
}

export class JsDaveMls {
	private readonly module: DAVEModule;
	private readonly identity: DAVELocalIdentity;
	private readonly identityHandle: number;
	private readonly logger: VoiceClientLogger | null;
	private readonly onAbort: (report: string) => void;
	private readonly session: DAVESession;
	private readonly roster = new Map<string, Uint8Array>();
	private selfUserId: string | null = null;
	private released = false;
	private aborted = false;

	constructor(options: JsDaveMlsOptions) {
		requireDAVEConnectionId(options.connectionId, options.userId);
		requireDAVEProtocolVersion(options.module);
		if (
			!Number.isInteger(options.identityHandle) ||
			options.identityHandle < 0 ||
			options.identityHandle > UINT32_MAX
		) {
			throw new Error('DAVE identity handle exceeds uint32');
		}
		this.module = options.module;
		this.identity = options.identity;
		this.identityHandle = options.identityHandle;
		this.logger = options.logger;
		this.onAbort = options.onAbort;
		this.session = new DAVESession({
			module: options.module,
			context: DAVE_SESSION_CONTEXT,
			authSessionId: options.connectionId,
		});
	}

	protocol_version(): number {
		return this.guard('protocol_version', 0, () => requireDAVEProtocolVersion(this.module));
	}

	init(version: number, groupId: bigint, selfUserId: string, identity: number): boolean {
		return this.guard('init', false, () => {
			if (identity !== this.identityHandle) {
				throw new Error('DAVE identity handle is unknown');
			}
			this.session.init(version, groupId, selfUserId, this.identity);
			this.selfUserId = selfUserId;
			this.clearRoster();
			return true;
		});
	}

	set_external_sender(externalSenderPackage: Uint8Array): boolean {
		return this.guard('set_external_sender', false, () => {
			this.session.setExternalSender(externalSenderPackage);
			return true;
		});
	}

	process_proposals(proposals: Uint8Array, roster: BigUint64Array): Uint8Array | null {
		return this.guard('process_proposals', null, () => {
			const commitWelcome = this.session.processProposals(proposals, this.recognizedUserIds(roster));
			if (commitWelcome == null) {
				return new Uint8Array(0);
			}
			return commitWelcome;
		});
	}

	process_commit(commit: Uint8Array): DAVECommitOutcome {
		return this.guard('process_commit', DAVECommitOutcome.FAILED, () => {
			const result = this.session.processCommit(commit);
			if (result.failed) {
				return DAVECommitOutcome.FAILED;
			}
			if (result.ignored) {
				return DAVECommitOutcome.IGNORED;
			}
			if (result.roster != null) {
				this.applyRoster(result.roster);
			}
			return DAVECommitOutcome.APPLIED;
		});
	}

	process_welcome(welcome: Uint8Array, roster: BigUint64Array): boolean {
		return this.guard('process_welcome', false, () => {
			const rosterUpdate = this.session.processWelcome(welcome, this.recognizedUserIds(roster));
			if (rosterUpdate == null) {
				return false;
			}
			this.clearRoster();
			this.applyRoster(rosterUpdate);
			return true;
		});
	}

	key_package(): Uint8Array | null {
		return this.guard('key_package', null, () => this.session.getMarshalledKeyPackage());
	}

	epoch_authenticator(): Uint8Array | null {
		return this.guard('epoch_authenticator', null, () => this.session.getLastEpochAuthenticator());
	}

	stream_preview_secret(): Uint8Array | null {
		return this.guard('stream_preview_secret', null, () => this.session.getStreamPreviewSecret());
	}

	peer_public_key(userId: bigint): Uint8Array | null {
		return this.guard('peer_public_key', null, () => {
			const identity = this.roster.get(userIdText(userId));
			if (identity == null) {
				return null;
			}
			return identity.slice();
		});
	}

	key_ratchet(userId: bigint): Uint8Array | null {
		return this.guard('key_ratchet', null, () => {
			const ratchet = this.session.getKeyRatchet(userIdText(userId));
			if (ratchet == null) {
				return null;
			}
			try {
				return encodeKeyRatchet(ratchet);
			} finally {
				ratchet.baseSecret.fill(0);
			}
		});
	}

	members(): BigUint64Array {
		return this.guard('members', new BigUint64Array(0), () =>
			BigUint64Array.from([...this.roster.keys()].map((userId) => BigInt(userId))),
		);
	}

	free(): void {
		if (this.released) {
			return;
		}
		this.released = true;
		this.clearRoster();
		if (!this.aborted) {
			this.session.free();
		}
	}

	private guard<Result>(operation: string, failure: Result, run: () => Result): Result {
		if (this.released || this.aborted) {
			return failure;
		}
		try {
			return run();
		} catch (error) {
			this.logger?.warn('voice.dave_backend.call_failed', {
				operation,
				errorName: error instanceof Error ? error.name : typeof error,
			});
			if (error instanceof WebAssembly.RuntimeError) {
				this.aborted = true;
				this.onAbort(`libdave aborted in ${operation}: ${error.message}`);
			}
			return failure;
		}
	}

	private recognizedUserIds(roster: BigUint64Array): Set<string> {
		if (this.selfUserId == null) {
			throw new Error('DAVE backend is not initialised');
		}
		const recognized = new Set<string>();
		for (const userId of roster) {
			recognized.add(userIdText(userId));
		}
		recognized.add(this.selfUserId);
		return recognized;
	}

	private clearRoster(): void {
		for (const identity of this.roster.values()) {
			identity.fill(0);
		}
		this.roster.clear();
	}

	private applyRoster(entries: ReadonlyArray<DAVERosterEntry>): void {
		for (const entry of entries) {
			const previous = this.roster.get(entry.userId);
			if (entry.identity.byteLength === 0) {
				previous?.fill(0);
				this.roster.delete(entry.userId);
				continue;
			}
			if (previous != null && constantTimeBytesEqual(previous, entry.identity)) {
				continue;
			}
			previous?.fill(0);
			this.roster.set(entry.userId, entry.identity.slice());
		}
	}
}

export class JsDaveCipher {
	private readonly encryptor: DAVEEncryptor;
	private readonly decryptors = new Map<bigint, SenderDecryptors>();
	private released = false;

	constructor(
		private readonly module: DAVEModule,
		private readonly logger: VoiceClientLogger | null,
	) {
		this.encryptor = new DAVEEncryptor(module);
	}

	set_send_ratchet(cipherSuite: number, baseSecret: Uint8Array): boolean {
		return this.guard('set_send_ratchet', false, () => {
			const ratchet = keyRatchet(cipherSuite, baseSecret);
			try {
				return this.encryptor.setKeyRatchet(ratchet);
			} finally {
				ratchet.baseSecret.fill(0);
			}
		});
	}

	transition_recv(userId: bigint, transitionId: number, cipherSuite: number, baseSecret: Uint8Array): void {
		this.guard('transition_recv', undefined, () => {
			if (!Number.isInteger(transitionId) || transitionId < 0 || transitionId > 0xffff) {
				throw new Error('DAVE transition id exceeds uint16');
			}
			userIdText(userId);
			const ratchet = keyRatchet(cipherSuite, baseSecret);
			try {
				const decryptors = this.decryptorsFor(userId);
				decryptors.audio.transitionToKeyRatchet(ratchet);
				decryptors.video.transitionToKeyRatchet(ratchet);
			} finally {
				ratchet.baseSecret.fill(0);
			}
		});
	}

	retain_senders(members: BigUint64Array): void {
		this.guard('retain_senders', undefined, () => {
			const kept = new Set<bigint>();
			for (const userId of members) {
				userIdText(userId);
				kept.add(userId);
			}
			for (const userId of [...this.decryptors.keys()]) {
				if (!kept.has(userId)) {
					this.releaseDecryptors(userId);
				}
			}
		});
	}

	assign_ssrc_codec(ssrc: number, _codec: DAVECodecId): boolean {
		return this.guard('assign_ssrc_codec', false, () => {
			requireSsrc(ssrc);
			return true;
		});
	}

	encrypt(media: DAVEMediaKind, ssrc: number, codec: DAVECodecId, frame: Uint8Array, out: Uint8Array): number {
		if (this.released) {
			return 0;
		}
		try {
			return this.encryptor.encrypt(media, requireSsrc(ssrc), codec, frame, out);
		} catch (error) {
			this.warnFailed('encrypt', error);
			return 0;
		}
	}

	decrypt(userId: bigint, media: DAVEMediaKind, frame: Uint8Array, out: Uint8Array): number {
		if (this.released) {
			return 0;
		}
		const decryptors = this.decryptors.get(userId);
		if (decryptors == null) {
			return 0;
		}
		try {
			if (media === DAVEMediaKind.AUDIO) {
				return decryptors.audio.decrypt(media, frame, out);
			}
			return decryptors.video.decrypt(media, frame, out);
		} catch (error) {
			this.warnFailed('decrypt', error);
			return 0;
		}
	}

	free(): void {
		if (this.released) {
			return;
		}
		this.released = true;
		const failures: Array<unknown> = [];
		for (const decryptors of this.decryptors.values()) {
			freeSenderDecryptors(decryptors, failures);
		}
		this.decryptors.clear();
		try {
			this.encryptor.free();
		} catch (error) {
			failures.push(error);
		}
		throwCollectedFailures({failures, message: 'DAVE cipher release failed'});
	}

	private guard<Result>(operation: string, failure: Result, run: () => Result): Result {
		if (this.released) {
			return failure;
		}
		try {
			return run();
		} catch (error) {
			this.warnFailed(operation, error);
			return failure;
		}
	}

	private warnFailed(operation: string, error: unknown): void {
		this.logger?.warn('voice.dave_backend.call_failed', {
			operation,
			errorName: error instanceof Error ? error.name : typeof error,
		});
	}

	private decryptorsFor(userId: bigint): SenderDecryptors {
		const existing = this.decryptors.get(userId);
		if (existing != null) {
			return existing;
		}
		const audio = new DAVEDecryptor(this.module);
		let video: DAVEDecryptor;
		try {
			video = new DAVEDecryptor(this.module);
		} catch (error) {
			audio.free();
			throw error;
		}
		const decryptors = {audio, video};
		this.decryptors.set(userId, decryptors);
		return decryptors;
	}

	private releaseDecryptors(userId: bigint): void {
		const decryptors = this.decryptors.get(userId);
		if (decryptors == null) {
			return;
		}
		this.decryptors.delete(userId);
		const failures: Array<unknown> = [];
		freeSenderDecryptors(decryptors, failures);
		throwCollectedFailures({failures, message: 'DAVE decryptor release failed'});
	}
}
