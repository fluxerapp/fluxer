// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import {registerDeferredMetrics} from '@app/api/voice/DeferredMetrics';
import {onFluxerVoiceActive, watchFluxerVoiceActivation} from '@app/api/voice/FluxerVoiceActivation';
import {getVoiceOpsService} from '@app/api/voice/ops/VoiceOpsRuntime';
import {getVoiceQosService} from '@app/api/voice/qos/VoiceQosRuntime';

export function startFluxerVoiceRuntimesWhenActive(): () => void {
	const stopListening = onFluxerVoiceActive(() => {
		registerDeferredMetrics();
		getVoiceQosService();
		getVoiceOpsService();
	});
	const stopWatching = watchFluxerVoiceActivation(
		async () => (await getInstanceConfigRepository().getFluxerVoiceConfig()).enabled,
		(error) => Logger.warn({error}, 'fluxer_voice activation check failed'),
	);
	return () => {
		stopWatching();
		stopListening();
	};
}
