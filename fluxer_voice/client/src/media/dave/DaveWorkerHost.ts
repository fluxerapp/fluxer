// SPDX-License-Identifier: AGPL-3.0-or-later

import {type DAVEIdentityDatabase, DAVEIdentityStore} from '../../e2ee/DAVEIdentityStore';
import {DAVELocalIdentity, type DAVEModule, requireDAVEProtocolVersion} from '../../e2ee/DAVEWASM';
import {JsDaveMls} from '../../e2ee/JsDaveBackend';
import {
	type DaveWorkerAssets,
	type DaveWorkerReply,
	DaveWorkerReplyKind,
	type DaveWorkerRequest,
	DaveWorkerRequestKind,
	type DaveWorkerSink,
} from './DaveWorkerProtocol';

interface DaveGroupRunner {
	run(job: Uint8Array): Uint8Array;
	free(): void;
}

interface DaveWorkerModules {
	readonly dave: DAVEModule;
	createGroup(selfDaveUserId: bigint, identityHandle: number, mls: JsDaveMls): DaveGroupRunner;
}

interface DaveWorkerHostOptions {
	readonly sink: DaveWorkerSink<DaveWorkerReply>;
	readonly load: (assets: DaveWorkerAssets) => Promise<DaveWorkerModules>;
	readonly identityDatabase: () => DAVEIdentityDatabase | null;
}

export function workerIdentityDatabase(): DAVEIdentityDatabase | null {
	if (typeof indexedDB === 'undefined' || typeof IDBKeyRange === 'undefined') {
		return null;
	}
	return {factory: indexedDB, keyRange: IDBKeyRange};
}

function errorMessage(error: unknown): string {
	return error instanceof Error ? error.message : String(error);
}

export class DaveWorkerHost {
	private modules: DaveWorkerModules | null = null;
	private readonly identities = new Map<number, DAVELocalIdentity>();
	private readonly groups = new Map<number, DaveGroupRunner>();
	private readonly queue: Array<DaveWorkerRequest> = [];
	private busy = false;
	private panic: string | null = null;

	constructor(private readonly options: DaveWorkerHostOptions) {}

	receive(request: DaveWorkerRequest): void {
		if (this.panic != null) {
			return;
		}
		this.queue.push(request);
		this.drain();
	}

	panicked(report: string): void {
		if (this.panic != null) {
			return;
		}
		this.panic = report;
		this.queue.length = 0;
		this.post({kind: DaveWorkerReplyKind.PANICKED, report});
	}

	private drain(): void {
		while (!this.busy && this.panic == null) {
			const request = this.queue.shift();
			if (request == null) {
				return;
			}
			const pending = this.handle(request);
			if (pending != null) {
				this.busy = true;
				void pending.finally(() => {
					this.busy = false;
					this.drain();
				});
			}
		}
	}

	private handle(request: DaveWorkerRequest): Promise<void> | null {
		switch (request.kind) {
			case DaveWorkerRequestKind.INIT:
				return this.init(request.assets);
			case DaveWorkerRequestKind.PREPARE_IDENTITY:
				return this.prepareIdentity(request);
			case DaveWorkerRequestKind.FREE_IDENTITY:
				this.identities.get(request.identity)?.free();
				this.identities.delete(request.identity);
				return null;
			case DaveWorkerRequestKind.OPEN_GROUP:
				this.openGroup(request);
				return null;
			case DaveWorkerRequestKind.JOB:
				this.runJob(request.group, request.job);
				return null;
			case DaveWorkerRequestKind.CLOSE_GROUP:
				this.closeGroup(request.group);
				return null;
		}
	}

	private async init(assets: DaveWorkerAssets): Promise<void> {
		if (this.modules != null) {
			this.post({kind: DaveWorkerReplyKind.READY});
			return;
		}
		try {
			this.modules = await this.options.load(assets);
			requireDAVEProtocolVersion(this.modules.dave);
			this.post({kind: DaveWorkerReplyKind.READY});
		} catch (error) {
			this.modules = null;
			this.post({kind: DaveWorkerReplyKind.INIT_FAILED, message: errorMessage(error)});
		}
	}

	private async prepareIdentity(
		request: Extract<DaveWorkerRequest, {readonly kind: typeof DaveWorkerRequestKind.PREPARE_IDENTITY}>,
	): Promise<void> {
		const modules = this.modules;
		if (modules == null || this.identities.has(request.identity)) {
			this.post({
				kind: DaveWorkerReplyKind.IDENTITY_FAILED,
				identity: request.identity,
				message: 'DAVE worker cannot prepare this identity',
			});
			return;
		}
		let local: DAVELocalIdentity;
		try {
			local = await DAVELocalIdentity.prepare({
				module: modules.dave,
				store: new DAVEIdentityStore({persistence: request.persistence, database: this.options.identityDatabase}),
				identityOwnerKey: request.identityOwnerKey,
				staticClientSessionId: request.staticClientSessionId ?? crypto.randomUUID(),
			});
		} catch (error) {
			if (!this.trapped('prepare_identity', error)) {
				this.post({
					kind: DaveWorkerReplyKind.IDENTITY_FAILED,
					identity: request.identity,
					message: errorMessage(error),
				});
			}
			return;
		}
		let publicKey: Uint8Array;
		try {
			publicKey = local.identityPublicKey(requireDAVEProtocolVersion(modules.dave));
		} catch (error) {
			if (this.trapped('identity_public_key', error)) {
				return;
			}
			local.free();
			this.post({kind: DaveWorkerReplyKind.IDENTITY_FAILED, identity: request.identity, message: errorMessage(error)});
			return;
		}
		this.identities.set(request.identity, local);
		this.post({
			kind: DaveWorkerReplyKind.IDENTITY,
			identity: request.identity,
			publicKey,
			persistentPublicKey: local.persistentPublicKey,
		});
	}

	private openGroup(
		request: Extract<DaveWorkerRequest, {readonly kind: typeof DaveWorkerRequestKind.OPEN_GROUP}>,
	): void {
		const modules = this.modules;
		const identity = this.identities.get(request.identity);
		if (modules == null || identity == null || this.groups.has(request.group)) {
			this.loseGroup(request.group, 'DAVE worker cannot open this group');
			return;
		}
		let mls: JsDaveMls;
		try {
			mls = new JsDaveMls({
				module: modules.dave,
				identity,
				identityHandle: request.identityHandle,
				userId: request.userId,
				connectionId: request.connectionId,
				logger: null,
				onAbort: (report) => this.panicked(report),
			});
		} catch (error) {
			if (!this.trapped('open_group', error)) {
				this.loseGroup(request.group, errorMessage(error));
			}
			return;
		}
		try {
			this.groups.set(request.group, modules.createGroup(request.selfDaveUserId, request.identityHandle, mls));
		} catch (error) {
			if (!this.trapped('create_group', error)) {
				mls.free();
				this.loseGroup(request.group, errorMessage(error));
			}
		}
	}

	private runJob(group: number, job: Uint8Array): void {
		const runner = this.groups.get(group);
		if (runner == null) {
			return;
		}
		let effects: Uint8Array;
		try {
			effects = runner.run(job);
		} catch (error) {
			if (!this.trapped('group_run', error)) {
				this.closeGroup(group);
				this.loseGroup(group, errorMessage(error));
			}
			return;
		}
		if (this.panic == null) {
			this.post({kind: DaveWorkerReplyKind.EFFECTS, group, effects});
		}
	}

	private closeGroup(group: number): void {
		const runner = this.groups.get(group);
		if (runner == null) {
			return;
		}
		this.groups.delete(group);
		runner.free();
	}

	private trapped(operation: string, error: unknown): boolean {
		if (error instanceof WebAssembly.RuntimeError) {
			this.panicked(`${operation} trapped: ${errorMessage(error)}`);
		}
		return this.panic != null;
	}

	private loseGroup(group: number, message: string): void {
		this.post({kind: DaveWorkerReplyKind.GROUP_LOST, group, message});
	}

	private post(reply: DaveWorkerReply): void {
		this.options.sink.postMessage(reply);
	}
}
