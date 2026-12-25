// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ClientCoreAssets} from '../core/ClientCoreBinding';
import {DaveWorkerClient} from './DaveWorkerClient';
import type {DaveWorkerReply} from './DaveWorkerProtocol';

export async function startDaveWorker(assets: ClientCoreAssets): Promise<DaveWorkerClient> {
	const worker = new Worker(
		new URL(/* webpackChunkName: "fluxer-voice-dave.worker" */ './dave.worker.ts', import.meta.url),
		{type: 'module'},
	);
	const client = new DaveWorkerClient(worker);
	worker.addEventListener('message', (event: MessageEvent<DaveWorkerReply>) => client.receive(event.data));
	worker.addEventListener('error', (event: ErrorEvent) => {
		client.workerLost(`DAVE worker failed: ${event.message} at ${event.filename}:${event.lineno}:${event.colno}`);
	});
	try {
		await client.init({libfluxvoiceUrl: assets.libfluxvoiceUrl, libdaveUrl: assets.libdaveUrl});
	} catch (error) {
		worker.terminate();
		throw error;
	}
	return client;
}
