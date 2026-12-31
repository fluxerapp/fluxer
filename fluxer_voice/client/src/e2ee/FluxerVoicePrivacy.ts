// SPDX-License-Identifier: AGPL-3.0-or-later

import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import {type FluxerVoiceParticipant, participantKeyId} from '../session/FluxerVoiceRoster';
import type {FluxerVoiceStreamTarget} from '../session/FluxerVoiceStreamWatch';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {constantTimeBytesEqual} from './DAVECrypto';
import {generateDAVESigningPrivateKey} from './DAVEDeviceSigningKey';
import {DAVEIdentityPersistence, type DAVEIdentityStore} from './DAVEIdentityStore';
import {generateDAVEPeerVerificationCode} from './DAVEPeerVerificationCache';
import {formatGroupSafetyCode} from './DAVEVerification';
import {StreamPreviewKeys} from './StreamPreviewKeys';

export interface FluxerVoicePrivacyPeer {
	readonly key: ParticipantKey;
	readonly verificationCode: string | null;
	readonly verified: boolean;
}

export const FluxerVoicePrivacyStreamState = Object.freeze({
	NOT_WATCHING: 'notWatching',
	SECURING: 'securing',
	KEYED: 'keyed',
} as const);

export type FluxerVoicePrivacyStreamState =
	(typeof FluxerVoicePrivacyStreamState)[keyof typeof FluxerVoicePrivacyStreamState];

export interface FluxerVoicePrivacyStream {
	readonly key: ParticipantKey;
	readonly own: boolean;
	readonly state: FluxerVoicePrivacyStreamState;
	readonly privacyCode: string | null;
}

export interface FluxerVoicePrivacySnapshot {
	readonly keyed: boolean;
	readonly alone: boolean;
	readonly privacyCode: string | null;
	readonly streams: ReadonlyArray<FluxerVoicePrivacyStream>;
	readonly peers: ReadonlyArray<FluxerVoicePrivacyPeer>;
}

export interface FluxerVoicePrivacySource {
	readonly participants: ReadonlyArray<FluxerVoiceParticipant>;
	on(event: 'media', listener: (media: object | null) => void): unknown;
	on(event: 'sendMedia', listener: (media: object | null) => void): unknown;
	on(event: 'epochAuthenticator', listener: (bytes: Uint8Array) => void): unknown;
	on(
		event: 'streamPreviewSecret',
		listener: (epoch: bigint, secret: Uint8Array, membersAdded: boolean) => void,
	): unknown;
	on(event: 'localIdentity', listener: (publicKey: Uint8Array) => void): unknown;
	on(event: 'peerIdentity', listener: (key: ParticipantKey, publicKey: Uint8Array) => void): unknown;
	on(event: 'participantUpdated', listener: (participant: FluxerVoiceParticipant) => void): unknown;
	on(event: 'participantLeft', listener: (participant: FluxerVoiceParticipant) => void): unknown;
	on(event: 'closed', listener: () => void): unknown;
}

export interface FluxerVoicePrivacyStreamSession {
	on(event: 'media', listener: (media: object | null) => void): unknown;
	on(event: 'epochAuthenticator', listener: (bytes: Uint8Array) => void): unknown;
	on(event: 'closed', listener: () => void): unknown;
}

export interface FluxerVoicePrivacyStreams {
	listed(): ReadonlyArray<FluxerVoiceStreamTarget>;
	subscribe(listener: () => void): () => void;
}

interface StreamLinkEntry {
	keyed: boolean;
	code: string | null;
}

export interface FluxerVoicePrivacyOptions {
	readonly localKey: ParticipantKey;
	readonly identityOwnerKey: string;
	readonly store: DAVEIdentityStore;
	readonly logger: VoiceClientLogger;
}

interface PeerEntry {
	readonly key: ParticipantKey;
	readonly publicKey: Uint8Array;
	verificationCode: string | null;
	verified: boolean | null;
	codeFailed: boolean;
}

const EMPTY_SNAPSHOT: FluxerVoicePrivacySnapshot = Object.freeze({
	keyed: false,
	alone: false,
	privacyCode: null,
	streams: [],
	peers: [],
});

function compareKeys(left: ParticipantKey, right: ParticipantKey): number {
	if (left.userId !== right.userId) {
		return left.userId < right.userId ? -1 : 1;
	}
	if (left.sessionId === right.sessionId) {
		return 0;
	}
	return left.sessionId < right.sessionId ? -1 : 1;
}

export class FluxerVoicePrivacy {
	readonly streamPreviews = new StreamPreviewKeys();
	private snapshotValue: FluxerVoicePrivacySnapshot = EMPTY_SNAPSHOT;
	private readonly listeners = new Set<() => void>();
	private readonly peers = new Map<string, PeerEntry>();
	private readonly codeDemand = new Map<string, number>();
	private keyed = false;
	private sending = false;
	private privacyCode: string | null = null;
	private readonly streamLinks = new Map<string, StreamLinkEntry>();
	private streams: FluxerVoicePrivacyStreams | null = null;
	private unsubscribeStreams: (() => void) | null = null;
	private source: FluxerVoicePrivacySource | null = null;
	private localPublicKey: Uint8Array | null = null;
	private refreshing = false;
	private closed = false;

	constructor(private readonly options: FluxerVoicePrivacyOptions) {}

	get snapshot(): FluxerVoicePrivacySnapshot {
		return this.snapshotValue;
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	attach(source: FluxerVoicePrivacySource): void {
		this.source = source;
		source.on('media', (media) => this.setKeyed(media != null));
		source.on('sendMedia', (media) => this.setSending(media != null));
		source.on('epochAuthenticator', (bytes) => this.setEpochAuthenticator(bytes));
		source.on('streamPreviewSecret', (epoch, secret) => {
			if (!this.closed) {
				this.streamPreviews.add(epoch, secret);
			}
		});
		source.on('localIdentity', (publicKey) => this.setLocalIdentity(publicKey));
		source.on('peerIdentity', (key, publicKey) => this.setPeerIdentity(key, publicKey));
		source.on('participantUpdated', () => this.publish());
		source.on('participantLeft', (participant) => this.removePeer(participant.key));
		source.on('closed', () => this.close());
	}

	attachStreams(streams: FluxerVoicePrivacyStreams): void {
		this.unsubscribeStreams?.();
		this.streams = streams;
		this.unsubscribeStreams = streams.subscribe(() => this.publish());
		this.publish();
	}

	attachStream(session: FluxerVoicePrivacyStreamSession, streamKey: string): void {
		if (this.closed) {
			return;
		}
		const entry: StreamLinkEntry = {keyed: false, code: null};
		this.streamLinks.set(streamKey, entry);
		const current = (): boolean => !this.closed && this.streamLinks.get(streamKey) === entry;
		session.on('media', (media) => {
			if (current()) {
				entry.keyed = media != null;
				this.publish();
			}
		});
		session.on('epochAuthenticator', (bytes) => {
			if (current()) {
				entry.code = this.safetyCode(bytes);
				this.publish();
			}
		});
		session.on('closed', () => {
			if (current()) {
				this.streamLinks.delete(streamKey);
				this.publish();
			}
		});
		this.publish();
	}

	requestCode(key: ParticipantKey): () => void {
		if (this.closed) {
			return () => {};
		}
		const id = participantKeyId(key);
		this.codeDemand.set(id, (this.codeDemand.get(id) ?? 0) + 1);
		this.refresh();
		let released = false;
		return () => {
			if (released || this.closed) {
				return;
			}
			released = true;
			const remaining = (this.codeDemand.get(id) ?? 0) - 1;
			if (remaining > 0) {
				this.codeDemand.set(id, remaining);
			} else {
				this.codeDemand.delete(id);
			}
		};
	}

	async markVerified(key: ParticipantKey): Promise<void> {
		const entry = this.peers.get(participantKeyId(key));
		if (entry == null || this.closed) {
			throw new Error('Voice privacy peer is not in the call');
		}
		if (entry.verificationCode == null) {
			throw new Error('Voice privacy peer has no verification code for its current key');
		}
		const peerUserId = entry.key.userId;
		const publicKey = entry.publicKey.slice();
		try {
			await this.options.store.addVerifiedPeerPublicKey({
				identityOwnerKey: this.options.identityOwnerKey,
				peerUserId,
				publicKey,
			});
			for (const peer of this.peers.values()) {
				if (peer.key.userId === peerUserId && constantTimeBytesEqual(peer.publicKey, publicKey)) {
					peer.verified = true;
				}
			}
		} finally {
			publicKey.fill(0);
		}
		this.publish();
	}

	async deviceSigningKey(staticClientSessionId: string): Promise<Uint8Array> {
		if (this.options.store.persistence !== DAVEIdentityPersistence.DEVICE) {
			throw new Error('The voice privacy store does not keep a device DAVE identity');
		}
		const generatedPrivateKey = await generateDAVESigningPrivateKey();
		try {
			return await this.options.store.loadOrCreateLocalSigningKey({
				identityOwnerKey: this.options.identityOwnerKey,
				staticClientSessionId,
				generatedPrivateKey,
			});
		} finally {
			generatedPrivateKey.fill(0);
		}
	}

	private setKeyed(keyed: boolean): void {
		if (this.closed) {
			return;
		}
		this.keyed = keyed;
		this.publish();
	}

	private setSending(sending: boolean): void {
		if (this.closed) {
			return;
		}
		this.sending = sending;
		this.publish();
	}

	private isAlone(): boolean {
		return this.sending && this.source != null && this.source.participants.length === 0;
	}

	private setEpochAuthenticator(bytes: Uint8Array): void {
		if (this.closed) {
			return;
		}
		this.privacyCode = this.safetyCode(bytes);
		this.publish();
	}

	private safetyCode(bytes: Uint8Array): string | null {
		try {
			return formatGroupSafetyCode(bytes);
		} catch (error) {
			this.options.logger.warn('voice.fluxer_voice_privacy_code.rejected', {
				errorType: getErrorDiagnosticType(error),
			});
			return null;
		}
	}

	private streamRows(): ReadonlyArray<FluxerVoicePrivacyStream> {
		const streams = this.source == null ? [] : (this.streams?.listed() ?? []);
		return [...streams]
			.sort((left, right) => Number(right.own) - Number(left.own) || compareKeys(left.owner, right.owner))
			.map((target) => this.streamRow(target));
	}

	private streamRow(target: FluxerVoiceStreamTarget): FluxerVoicePrivacyStream {
		const entry = target.connection == null ? null : (this.streamLinks.get(target.streamKey) ?? null);
		if (entry == null) {
			return Object.freeze({
				key: target.owner,
				own: target.own,
				state: FluxerVoicePrivacyStreamState.NOT_WATCHING,
				privacyCode: null,
			});
		}
		const code = entry.keyed ? entry.code : null;
		return Object.freeze({
			key: target.owner,
			own: target.own,
			state: code == null ? FluxerVoicePrivacyStreamState.SECURING : FluxerVoicePrivacyStreamState.KEYED,
			privacyCode: code,
		});
	}

	private setLocalIdentity(publicKey: Uint8Array): void {
		if (this.closed) {
			return;
		}
		if (this.localPublicKey != null && constantTimeBytesEqual(this.localPublicKey, publicKey)) {
			return;
		}
		this.localPublicKey?.fill(0);
		this.localPublicKey = publicKey.slice();
		for (const entry of this.peers.values()) {
			entry.verificationCode = null;
			entry.codeFailed = false;
		}
		this.publish();
		this.refresh();
	}

	private setPeerIdentity(key: ParticipantKey, publicKey: Uint8Array): void {
		if (
			this.closed ||
			(key.userId === this.options.localKey.userId && key.sessionId === this.options.localKey.sessionId)
		) {
			return;
		}
		const id = participantKeyId(key);
		const existing = this.peers.get(id);
		if (existing != null && constantTimeBytesEqual(existing.publicKey, publicKey)) {
			return;
		}
		existing?.publicKey.fill(0);
		this.peers.set(id, {key, publicKey: publicKey.slice(), verificationCode: null, verified: null, codeFailed: false});
		this.publish();
		this.refresh();
	}

	private removePeer(key: ParticipantKey): void {
		const id = participantKeyId(key);
		const entry = this.peers.get(id);
		if (this.closed) {
			return;
		}
		if (entry == null) {
			this.publish();
			return;
		}
		this.peers.delete(id);
		entry.publicKey.fill(0);
		this.publish();
	}

	private close(): void {
		if (this.closed) {
			return;
		}
		this.closed = true;
		this.codeDemand.clear();
		for (const entry of this.peers.values()) {
			entry.publicKey.fill(0);
		}
		this.peers.clear();
		this.localPublicKey?.fill(0);
		this.localPublicKey = null;
		this.keyed = false;
		this.sending = false;
		this.privacyCode = null;
		this.streamPreviews.clear();
		this.streamLinks.clear();
		this.unsubscribeStreams?.();
		this.unsubscribeStreams = null;
		this.streams = null;
		this.source = null;
		this.snapshotValue = EMPTY_SNAPSHOT;
		this.notify();
		this.listeners.clear();
	}

	private refresh(): void {
		if (this.refreshing || this.closed) {
			return;
		}
		this.refreshing = true;
		void this.drain();
	}

	private async drain(): Promise<void> {
		try {
			for (;;) {
				const entry = this.nextPendingEntry();
				if (entry == null || this.closed) {
					return;
				}
				if (entry.verified == null) {
					await this.resolveVerified(entry);
				} else {
					await this.resolveCode(entry);
				}
				this.publish();
			}
		} finally {
			this.refreshing = false;
		}
	}

	private nextPendingEntry(): PeerEntry | null {
		for (const entry of this.peers.values()) {
			if (entry.verified == null) {
				return entry;
			}
			if (
				this.localPublicKey != null &&
				entry.verificationCode == null &&
				!entry.codeFailed &&
				this.codeDemand.has(participantKeyId(entry.key))
			) {
				return entry;
			}
		}
		return null;
	}

	private async resolveVerified(entry: PeerEntry): Promise<void> {
		let verified = false;
		try {
			const keys = await this.options.store.loadVerifiedPeerPublicKeys(this.options.identityOwnerKey, entry.key.userId);
			verified = keys.some((key) => constantTimeBytesEqual(key, entry.publicKey));
		} catch (error) {
			this.options.logger.warn('voice.fluxer_voice_peer_trust.read_failed', {errorType: getErrorDiagnosticType(error)});
		}
		if (this.isCurrent(entry)) {
			entry.verified = verified;
		}
	}

	private async resolveCode(entry: PeerEntry): Promise<void> {
		const localPublicKey = this.localPublicKey;
		if (localPublicKey == null) {
			return;
		}
		try {
			const code = await generateDAVEPeerVerificationCode({
				localDAVEUserId: this.options.localKey.userId,
				localIdentityPublicKey: localPublicKey,
				remoteDAVEUserId: entry.key.userId,
				remoteIdentityPublicKey: entry.publicKey,
			});
			if (this.isCurrent(entry) && this.localPublicKey === localPublicKey) {
				entry.verificationCode = code;
			}
		} catch (error) {
			this.options.logger.warn('voice.fluxer_voice_verification_code.failed', {
				errorType: getErrorDiagnosticType(error),
			});
			if (this.isCurrent(entry) && this.localPublicKey === localPublicKey) {
				entry.codeFailed = true;
			}
		}
	}

	private isCurrent(entry: PeerEntry): boolean {
		return !this.closed && this.peers.get(participantKeyId(entry.key)) === entry;
	}

	private publish(): void {
		if (this.closed) {
			return;
		}
		const peers = [...this.peers.values()]
			.sort((left, right) => compareKeys(left.key, right.key))
			.map((entry) =>
				Object.freeze({
					key: entry.key,
					verificationCode: entry.verificationCode,
					verified: entry.verified === true,
				}),
			);
		this.snapshotValue = Object.freeze({
			keyed: this.keyed,
			alone: this.isAlone(),
			privacyCode: this.privacyCode,
			streams: Object.freeze(this.streamRows()),
			peers: Object.freeze(peers),
		});
		this.notify();
	}

	private notify(): void {
		for (const listener of [...this.listeners]) {
			listener();
		}
	}
}
