// SPDX-License-Identifier: AGPL-3.0-or-later

import initLibfluxvoice, {DaveGroupHost, set_panic_reporter} from '../../../generated/libfluxvoice/libfluxvoice';
import {DAVEModuleLoader} from '../../e2ee/DAVEWASM';
import {DaveWorkerHost, workerIdentityDatabase} from './DaveWorkerHost';
import type {DaveWorkerRequest} from './DaveWorkerProtocol';

const workerScope = globalThis as unknown as DedicatedWorkerGlobalScope;

const host = new DaveWorkerHost({
	sink: {postMessage: (reply) => workerScope.postMessage(reply)},
	identityDatabase: workerIdentityDatabase,
	load: async (assets) => {
		const [, dave] = await Promise.all([
			initLibfluxvoice({module_or_path: assets.libfluxvoiceUrl}),
			new DAVEModuleLoader({assets: {libdaveWasmUrl: assets.libdaveUrl}, logger: null}).load(),
		]);
		set_panic_reporter((report: string) => host.panicked(report));
		return {
			dave,
			createGroup: (selfDaveUserId, identityHandle, mls) => new DaveGroupHost(selfDaveUserId, identityHandle, mls),
		};
	},
});

workerScope.addEventListener('message', (event: MessageEvent<DaveWorkerRequest>) => {
	host.receive(event.data);
});
