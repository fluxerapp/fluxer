// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {
	VoiceFluxerVoiceServerCheckRequest,
	VoiceFluxerVoiceServerCheckResponse,
} from '@fluxer/schema/src/domains/voice/VoiceFluxerVoiceServerCheckSchemas';

type FluxerVoiceServerCheckStatus = VoiceFluxerVoiceServerCheckResponse['status'] | 'unanswered';

const logger = new Logger('FluxerVoiceServerCheck');

export async function checkFluxerVoiceServer(
	connectionId: string,
	endpoint: string,
	timeoutMs: number,
): Promise<FluxerVoiceServerCheckStatus> {
	const body: VoiceFluxerVoiceServerCheckRequest = {connection_id: connectionId, endpoint};
	try {
		const reply = await http.post<Partial<VoiceFluxerVoiceServerCheckResponse>>(
			Endpoints.VOICE_FLUXER_VOICE_SERVER_CHECKS,
			{body, timeoutMs, retries: 0, mode: 'silent'},
		);
		const status = reply.ok ? reply.body.status : undefined;
		return status === 'up' || status === 'down' ? status : 'unknown';
	} catch (error) {
		logger.debug('The fluxer_voice server check did not answer', {error});
		return 'unanswered';
	}
}
