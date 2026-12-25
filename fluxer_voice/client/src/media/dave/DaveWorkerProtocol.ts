// SPDX-License-Identifier: AGPL-3.0-or-later

import type {DAVEIdentityPersistence} from '../../e2ee/DAVEIdentityStore';
import type {DAVEPersistentPublicKey} from '../../e2ee/DAVEWASM';

export const DaveWorkerRequestKind = Object.freeze({
	INIT: 'init',
	PREPARE_IDENTITY: 'prepareIdentity',
	FREE_IDENTITY: 'freeIdentity',
	OPEN_GROUP: 'openGroup',
	JOB: 'job',
	CLOSE_GROUP: 'closeGroup',
} as const);

export const DaveWorkerReplyKind = Object.freeze({
	READY: 'ready',
	INIT_FAILED: 'initFailed',
	IDENTITY: 'identity',
	IDENTITY_FAILED: 'identityFailed',
	EFFECTS: 'effects',
	GROUP_LOST: 'groupLost',
	PANICKED: 'panicked',
} as const);

export interface DaveWorkerAssets {
	readonly libfluxvoiceUrl: string;
	readonly libdaveUrl: string;
}

export type DaveWorkerRequest =
	| {readonly kind: typeof DaveWorkerRequestKind.INIT; readonly assets: DaveWorkerAssets}
	| {
			readonly kind: typeof DaveWorkerRequestKind.PREPARE_IDENTITY;
			readonly identity: number;
			readonly identityOwnerKey: string;
			readonly persistence: DAVEIdentityPersistence;
			readonly staticClientSessionId: string | null;
	  }
	| {readonly kind: typeof DaveWorkerRequestKind.FREE_IDENTITY; readonly identity: number}
	| {
			readonly kind: typeof DaveWorkerRequestKind.OPEN_GROUP;
			readonly group: number;
			readonly identity: number;
			readonly identityHandle: number;
			readonly selfDaveUserId: bigint;
			readonly userId: string;
			readonly connectionId: string;
	  }
	| {readonly kind: typeof DaveWorkerRequestKind.JOB; readonly group: number; readonly job: Uint8Array}
	| {readonly kind: typeof DaveWorkerRequestKind.CLOSE_GROUP; readonly group: number};

export type DaveWorkerReply =
	| {readonly kind: typeof DaveWorkerReplyKind.READY}
	| {readonly kind: typeof DaveWorkerReplyKind.INIT_FAILED; readonly message: string}
	| {
			readonly kind: typeof DaveWorkerReplyKind.IDENTITY;
			readonly identity: number;
			readonly publicKey: Uint8Array;
			readonly persistentPublicKey: DAVEPersistentPublicKey | null;
	  }
	| {readonly kind: typeof DaveWorkerReplyKind.IDENTITY_FAILED; readonly identity: number; readonly message: string}
	| {readonly kind: typeof DaveWorkerReplyKind.EFFECTS; readonly group: number; readonly effects: Uint8Array}
	| {readonly kind: typeof DaveWorkerReplyKind.GROUP_LOST; readonly group: number; readonly message: string}
	| {readonly kind: typeof DaveWorkerReplyKind.PANICKED; readonly report: string};

export interface DaveWorkerSink<Message> {
	postMessage(message: Message): void;
}
