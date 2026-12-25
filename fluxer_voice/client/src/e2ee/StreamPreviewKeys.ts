// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	parseStreamPreviewEnvelope,
	STREAM_PREVIEW_E2EE_NONCE_BYTES,
	STREAM_PREVIEW_E2EE_TAG_BYTES,
	type StreamPreviewBinding,
	type StreamPreviewOpener,
	writeStreamPreviewHeader,
} from '../policy/StreamPreviewPolicy';

export const STREAM_PREVIEW_SECRET_BYTES = 48;
export const STREAM_PREVIEW_EPOCHS_KEPT = 4;

const KEY_LABEL = new TextEncoder().encode('Fluxer DAVE v2 Stream Preview key');
const FIELD_BYTES_MAX = 0xffff;

interface EpochSecret {
	readonly epoch: bigint;
	readonly secret: Uint8Array<ArrayBuffer>;
}

export interface StreamPreviewCrypto {
	readonly subtle: SubtleCrypto;
	readonly randomBytes: (length: number) => Uint8Array<ArrayBuffer>;
}

const WEB_CRYPTO: StreamPreviewCrypto = {
	get subtle() {
		return globalThis.crypto.subtle;
	},
	randomBytes: (length) => globalThis.crypto.getRandomValues(new Uint8Array(length)),
};

function concat(parts: ReadonlyArray<Uint8Array>): Uint8Array<ArrayBuffer> {
	const out = new Uint8Array(parts.reduce((total, part) => total + part.byteLength, 0));
	let offset = 0;
	for (const part of parts) {
		out.set(part, offset);
		offset += part.byteLength;
	}
	return out;
}

function field(value: string): Uint8Array<ArrayBuffer> {
	const bytes = new TextEncoder().encode(value);
	if (bytes.byteLength > FIELD_BYTES_MAX) {
		throw new Error('Stream preview binding field is too long');
	}
	const out = new Uint8Array(2 + bytes.byteLength);
	new DataView(out.buffer).setUint16(0, bytes.byteLength, false);
	out.set(bytes, 2);
	return out;
}

function epochBytes(epoch: bigint): Uint8Array<ArrayBuffer> {
	const out = new Uint8Array(8);
	new DataView(out.buffer).setBigUint64(0, epoch, false);
	return out;
}

function associatedData(header: Uint8Array, binding: StreamPreviewBinding): Uint8Array<ArrayBuffer> {
	return concat([header, field(binding.channelId), field(binding.streamKey), field(binding.uploaderUserId)]);
}

export class StreamPreviewKeys implements StreamPreviewOpener {
	private readonly epochs: Array<EpochSecret> = [];
	private readonly listeners = new Set<() => void>();
	private joinsValue = 0;

	constructor(private readonly crypto: StreamPreviewCrypto = WEB_CRYPTO) {}

	get currentEpoch(): bigint | null {
		return this.epochs.at(-1)?.epoch ?? null;
	}

	get joins(): number {
		return this.joinsValue;
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	add(epoch: bigint, secret: Uint8Array, membersAdded: boolean): void {
		if (secret.byteLength !== STREAM_PREVIEW_SECRET_BYTES || epoch < 0n || epoch >= 1n << 64n) {
			return;
		}
		if (membersAdded) {
			this.joinsValue += 1;
		}
		const current = this.currentEpoch;
		if (current !== null && epoch <= current) {
			this.forgetFrom(epoch);
		}
		this.epochs.push({epoch, secret: secret.slice()});
		while (this.epochs.length > STREAM_PREVIEW_EPOCHS_KEPT) {
			this.epochs.shift()?.secret.fill(0);
		}
		this.notify();
	}

	clear(): void {
		if (this.epochs.length === 0) {
			return;
		}
		this.forgetFrom(0n);
		this.notify();
	}

	async seal(
		binding: StreamPreviewBinding,
		plaintext: Uint8Array<ArrayBuffer>,
	): Promise<Uint8Array<ArrayBuffer> | null> {
		const current = this.epochs.at(-1);
		if (current === undefined) {
			return null;
		}
		const nonce = this.crypto.randomBytes(STREAM_PREVIEW_E2EE_NONCE_BYTES);
		const header = writeStreamPreviewHeader(current.epoch, nonce);
		const key = await this.deriveKey(current, binding.streamKey);
		const ciphertext = await this.crypto.subtle.encrypt(
			{
				name: 'AES-GCM',
				iv: nonce,
				additionalData: associatedData(header, binding),
				tagLength: STREAM_PREVIEW_E2EE_TAG_BYTES * 8,
			},
			key,
			plaintext,
		);
		return concat([header, new Uint8Array(ciphertext)]);
	}

	async open(binding: StreamPreviewBinding, envelope: Uint8Array): Promise<Uint8Array<ArrayBuffer> | null> {
		const parsed = parseStreamPreviewEnvelope(envelope);
		if (parsed === null) {
			return null;
		}
		const entry = this.epochs.find((candidate) => candidate.epoch === parsed.epoch);
		if (entry === undefined) {
			return null;
		}
		try {
			const key = await this.deriveKey(entry, binding.streamKey);
			const plaintext = await this.crypto.subtle.decrypt(
				{
					name: 'AES-GCM',
					iv: parsed.nonce,
					additionalData: associatedData(parsed.header, binding),
					tagLength: STREAM_PREVIEW_E2EE_TAG_BYTES * 8,
				},
				key,
				parsed.ciphertext,
			);
			return new Uint8Array(plaintext);
		} catch {
			return null;
		}
	}

	private async deriveKey(entry: EpochSecret, streamKey: string): Promise<CryptoKey> {
		const base = await this.crypto.subtle.importKey('raw', entry.secret, 'HKDF', false, ['deriveKey']);
		return this.crypto.subtle.deriveKey(
			{
				name: 'HKDF',
				hash: 'SHA-384',
				salt: new Uint8Array(0),
				info: concat([KEY_LABEL, epochBytes(entry.epoch), field(streamKey)]),
			},
			base,
			{name: 'AES-GCM', length: 256},
			false,
			['encrypt', 'decrypt'],
		);
	}

	private forgetFrom(epoch: bigint): void {
		for (let index = this.epochs.length - 1; index >= 0; index -= 1) {
			const entry = this.epochs[index];
			if (entry !== undefined && entry.epoch >= epoch) {
				entry.secret.fill(0);
				this.epochs.splice(index, 1);
			}
		}
	}

	private notify(): void {
		for (const listener of this.listeners) {
			listener();
		}
	}
}
