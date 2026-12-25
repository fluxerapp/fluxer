// SPDX-License-Identifier: AGPL-3.0-or-later

import {getVoiceQosService} from '@app/api/voice/qos/VoiceQosRuntime';
import {runWithVoiceQosLock} from '@app/api/voice/qos/VoiceQosTaskLock';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

const LOCK_KEY = 'voice:fv:qos:reconcile:lock';
const LOCK_TTL_SECONDS = 120;

const reconcileVoiceQosTask: WorkerTaskHandler = async (_payload, helpers) => {
	const qos = getVoiceQosService();
	if (qos === null) return;
	const {kvClient} = getWorkerDependencies();
	const outcome = await runWithVoiceQosLock(kvClient, LOCK_KEY, LOCK_TTL_SECONDS, () => qos.reconcile());
	if (!outcome.ran) {
		helpers.logger.debug('fluxer_voice qos reconcile already running elsewhere');
		return;
	}
	const result = outcome.value;
	if (result.drift > 0 || result.nodePolicies > 0 || result.rooms > 0 || result.unreachable > 0) {
		helpers.logger.info(result, 'fluxer_voice qos reconcile finished');
	}
};

export default reconcileVoiceQosTask;
