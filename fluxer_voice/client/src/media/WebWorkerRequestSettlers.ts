// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import type {TimeoutScheduler} from './PromiseTimeout';

export const WEB_WORKER_CONNECT_TIMEOUT_MS = 30_000;

interface VoidSettler {
	readonly resolve: () => void;
	readonly reject: (error: Error) => void;
	readonly timeout: number;
}

export class WebWorkerRequestSettlers {
	private connect: VoidSettler | null = null;

	constructor(private readonly scheduler: TimeoutScheduler) {}

	public createConnectPromise(): Promise<void> {
		invariant(this.connect == null, 'WebTransport worker connection allows one pending request');
		return new Promise<void>((resolve, reject) => {
			const timeout = this.scheduler.setTimeout(
				() => this.settleConnect(new Error('WebTransport media connection timed out')),
				WEB_WORKER_CONNECT_TIMEOUT_MS,
			);
			this.connect = {resolve, reject, timeout};
		});
	}

	public settleConnect(error: Error | null): void {
		const settler = this.connect;
		if (settler == null) {
			return;
		}
		this.connect = null;
		this.scheduler.clearTimeout(settler.timeout);
		if (error == null) {
			settler.resolve();
		} else {
			settler.reject(error);
		}
	}
}
