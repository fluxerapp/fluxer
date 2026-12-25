// SPDX-License-Identifier: AGPL-3.0-or-later

import type {DAVEPersistentPublicKey} from '../../e2ee/DAVEWASM';
import type {ClientCoreIdentityRequest} from '../core/ClientCoreBinding';
import {
	type DaveWorkerAssets,
	type DaveWorkerReply,
	DaveWorkerReplyKind,
	type DaveWorkerRequest,
	DaveWorkerRequestKind,
	type DaveWorkerSink,
} from './DaveWorkerProtocol';

interface DaveWorkerIdentity {
	readonly identity: number;
	readonly publicKey: Uint8Array;
	readonly persistentPublicKey: DAVEPersistentPublicKey | null;
}

interface DaveGroupOptions {
	readonly identity: number;
	readonly identityHandle: number;
	readonly selfDaveUserId: bigint;
	readonly userId: string;
	readonly connectionId: string;
	readonly onEffects: (effects: Uint8Array) => void;
	readonly onLost: (reason: string) => void;
}

interface PendingIdentity {
	readonly resolve: (identity: DaveWorkerIdentity) => void;
	readonly reject: (error: Error) => void;
}

interface OpenGroup {
	readonly onEffects: (effects: Uint8Array) => void;
	readonly onLost: (reason: string) => void;
}

export interface DaveWorkerPort extends DaveWorkerSink<DaveWorkerRequest> {
	terminate(): void;
}

interface PendingReady {
	readonly resolve: () => void;
	readonly reject: (error: Error) => void;
}

const ID_MAX = 0x7fff_ffff;

function nextId(id: number): number {
	return id === ID_MAX ? 1 : id + 1;
}

export class DaveWorkerClient {
	private readonly identities = new Map<number, PendingIdentity>();
	private readonly groups = new Map<number, OpenGroup>();
	private readonly readies: Array<PendingReady> = [];
	private nextIdentity = 1;
	private nextGroup = 1;
	private lostReason: string | null = null;

	constructor(private readonly port: DaveWorkerPort) {}

	get lost(): boolean {
		return this.lostReason != null;
	}

	init(assets: DaveWorkerAssets): Promise<void> {
		if (this.lostReason != null) {
			return Promise.reject(new Error(this.lostReason));
		}
		return new Promise((resolve, reject) => {
			this.readies.push({resolve, reject});
			this.post({kind: DaveWorkerRequestKind.INIT, assets});
		});
	}

	prepareIdentity(request: ClientCoreIdentityRequest): Promise<DaveWorkerIdentity> {
		if (this.lostReason != null) {
			return Promise.reject(new Error(this.lostReason));
		}
		const identity = this.nextIdentity;
		this.nextIdentity = nextId(identity);
		return new Promise((resolve, reject) => {
			this.identities.set(identity, {resolve, reject});
			this.post({
				kind: DaveWorkerRequestKind.PREPARE_IDENTITY,
				identity,
				identityOwnerKey: request.identityOwnerKey,
				persistence: request.persistence,
				staticClientSessionId: request.staticClientSessionId,
			});
		});
	}

	freeIdentity(identity: number): void {
		this.post({kind: DaveWorkerRequestKind.FREE_IDENTITY, identity});
	}

	openGroup(options: DaveGroupOptions): number {
		if (this.lostReason != null) {
			throw new Error(this.lostReason);
		}
		const group = this.nextGroup;
		this.nextGroup = nextId(group);
		this.groups.set(group, {onEffects: options.onEffects, onLost: options.onLost});
		this.post({
			kind: DaveWorkerRequestKind.OPEN_GROUP,
			group,
			identity: options.identity,
			identityHandle: options.identityHandle,
			selfDaveUserId: options.selfDaveUserId,
			userId: options.userId,
			connectionId: options.connectionId,
		});
		return group;
	}

	job(group: number, job: Uint8Array): void {
		if (this.groups.has(group)) {
			this.post({kind: DaveWorkerRequestKind.JOB, group, job});
		}
	}

	closeGroup(group: number): void {
		if (this.groups.delete(group)) {
			this.post({kind: DaveWorkerRequestKind.CLOSE_GROUP, group});
		}
	}

	receive(reply: DaveWorkerReply): void {
		switch (reply.kind) {
			case DaveWorkerReplyKind.READY:
				this.readies.shift()?.resolve();
				return;
			case DaveWorkerReplyKind.INIT_FAILED:
				this.readies.shift()?.reject(new Error(`DAVE worker failed to start: ${reply.message}`));
				return;
			case DaveWorkerReplyKind.IDENTITY: {
				const pending = this.identities.get(reply.identity);
				this.identities.delete(reply.identity);
				pending?.resolve({
					identity: reply.identity,
					publicKey: reply.publicKey,
					persistentPublicKey: reply.persistentPublicKey,
				});
				return;
			}
			case DaveWorkerReplyKind.IDENTITY_FAILED: {
				const pending = this.identities.get(reply.identity);
				this.identities.delete(reply.identity);
				pending?.reject(new Error(reply.message));
				return;
			}
			case DaveWorkerReplyKind.EFFECTS:
				this.groups.get(reply.group)?.onEffects(reply.effects);
				return;
			case DaveWorkerReplyKind.GROUP_LOST:
				this.loseGroup(reply.group, `DAVE worker lost the group: ${reply.message}`);
				return;
			case DaveWorkerReplyKind.PANICKED:
				this.workerLost(`DAVE worker panicked: ${reply.report}`);
				return;
		}
	}

	workerLost(reason: string): void {
		if (this.lostReason != null) {
			return;
		}
		this.lostReason = reason;
		this.port.terminate();
		for (const pending of this.readies.splice(0)) {
			pending.reject(new Error(reason));
		}
		for (const [identity, pending] of [...this.identities]) {
			this.identities.delete(identity);
			pending.reject(new Error(reason));
		}
		for (const group of [...this.groups.keys()]) {
			this.loseGroup(group, reason);
		}
	}

	private loseGroup(group: number, reason: string): void {
		const open = this.groups.get(group);
		if (open == null) {
			return;
		}
		this.groups.delete(group);
		open.onLost(reason);
	}

	private post(request: DaveWorkerRequest): void {
		if (this.lostReason == null) {
			this.port.postMessage(request);
		}
	}
}
