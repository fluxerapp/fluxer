// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {getFluxerVoiceRemovalOutbox} from '@app/api/middleware/ServiceRegistry';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

const LOCK_KEY = 'voice:fv:remove:lock';
const LOCK_TTL_SECONDS = 300;

const retryFluxerVoiceRemovalsTask: WorkerTaskHandler = async (_payload, helpers) => {
	const outbox = getFluxerVoiceRemovalOutbox();
	if (outbox === null) {
		return;
	}
	const {kvClient} = getWorkerDependencies();
	const lockToken = randomUUID();
	if (!(await kvClient.acquireLock(LOCK_KEY, lockToken, LOCK_TTL_SECONDS))) {
		helpers.logger.debug('fluxer_voice removal retry already running elsewhere');
		return;
	}
	try {
		const result = await outbox.retryDue();
		if (result.removed > 0 || result.retried > 0 || result.dropped > 0) {
			helpers.logger.info(result, 'fluxer_voice removal retry finished');
		}
	} finally {
		await kvClient.releaseLock(LOCK_KEY, lockToken);
	}
};

export default retryFluxerVoiceRemovalsTask;
