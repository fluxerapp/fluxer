// SPDX-License-Identifier: AGPL-3.0-or-later

export const STREAM_PREVIEW_E2EE_CONTENT_TYPE = 'application/vnd.fluxer.stream-preview';
export const STREAM_PREVIEW_E2EE_MAGIC: Readonly<Uint8Array> = Uint8Array.of(0x46, 0x58, 0x53, 0x50);
export const STREAM_PREVIEW_E2EE_VERSION = 1;
export const STREAM_PREVIEW_E2EE_NONCE_BYTES = 12;
export const STREAM_PREVIEW_E2EE_TAG_BYTES = 16;
export const STREAM_PREVIEW_E2EE_HEADER_BYTES =
	STREAM_PREVIEW_E2EE_MAGIC.byteLength + 1 + 8 + STREAM_PREVIEW_E2EE_NONCE_BYTES;

const EPOCH_OFFSET = STREAM_PREVIEW_E2EE_MAGIC.byteLength + 1;
const NONCE_OFFSET = EPOCH_OFFSET + 8;

export interface StreamPreviewBinding {
	readonly channelId: string;
	readonly streamKey: string;
	readonly uploaderUserId: string;
}

export interface StreamPreviewEnvelope {
	readonly epoch: bigint;
	readonly header: Uint8Array<ArrayBuffer>;
	readonly nonce: Uint8Array<ArrayBuffer>;
	readonly ciphertext: Uint8Array<ArrayBuffer>;
}

export interface StreamPreviewOpener {
	open(binding: StreamPreviewBinding, envelope: Uint8Array): Promise<Uint8Array<ArrayBuffer> | null>;
}

export type StreamPreviewView =
	| {readonly kind: 'image'; readonly bytes: Uint8Array<ArrayBuffer>}
	| {readonly kind: 'locked'};

const LOCKED: StreamPreviewView = Object.freeze({kind: 'locked'});

export function isStreamPreviewE2EEContentType(contentType: string | null | undefined): boolean {
	const mediaType = contentType?.split(';', 1)[0]?.trim().toLowerCase();
	return mediaType === STREAM_PREVIEW_E2EE_CONTENT_TYPE;
}

export function writeStreamPreviewHeader(epoch: bigint, nonce: Uint8Array): Uint8Array<ArrayBuffer> {
	const header = new Uint8Array(STREAM_PREVIEW_E2EE_HEADER_BYTES);
	header.set(STREAM_PREVIEW_E2EE_MAGIC, 0);
	header[STREAM_PREVIEW_E2EE_MAGIC.byteLength] = STREAM_PREVIEW_E2EE_VERSION;
	new DataView(header.buffer).setBigUint64(EPOCH_OFFSET, epoch, false);
	header.set(nonce, NONCE_OFFSET);
	return header;
}

export function parseStreamPreviewEnvelope(bytes: Uint8Array): StreamPreviewEnvelope | null {
	if (bytes.byteLength <= STREAM_PREVIEW_E2EE_HEADER_BYTES + STREAM_PREVIEW_E2EE_TAG_BYTES) {
		return null;
	}
	for (let index = 0; index < STREAM_PREVIEW_E2EE_MAGIC.byteLength; index += 1) {
		if (bytes[index] !== STREAM_PREVIEW_E2EE_MAGIC[index]) {
			return null;
		}
	}
	if (bytes[STREAM_PREVIEW_E2EE_MAGIC.byteLength] !== STREAM_PREVIEW_E2EE_VERSION) {
		return null;
	}
	const header = bytes.slice(0, STREAM_PREVIEW_E2EE_HEADER_BYTES);
	return {
		epoch: new DataView(header.buffer).getBigUint64(EPOCH_OFFSET, false),
		header,
		nonce: header.slice(NONCE_OFFSET),
		ciphertext: bytes.slice(STREAM_PREVIEW_E2EE_HEADER_BYTES),
	};
}

export async function viewStreamPreview(params: {
	readonly contentType: string | null | undefined;
	readonly body: Uint8Array<ArrayBuffer>;
	readonly opener: StreamPreviewOpener | null;
	readonly binding: StreamPreviewBinding | null;
}): Promise<StreamPreviewView> {
	if (!isStreamPreviewE2EEContentType(params.contentType)) {
		return {kind: 'image', bytes: params.body};
	}
	if (params.opener === null || params.binding === null) {
		return LOCKED;
	}
	const opened = await params.opener.open(params.binding, params.body);
	return opened === null ? LOCKED : {kind: 'image', bytes: opened};
}
