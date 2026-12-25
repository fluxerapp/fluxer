// SPDX-License-Identifier: AGPL-3.0-or-later

import {createNamedStringLiteralUnion, createStringType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const VoiceFluxerVoiceServerCheckRequest = z.object({
	connection_id: createStringType(1, 128).describe(
		'The voice connection whose server is checked, as given in its join grant. It must come from a Fluxer voice server grant given to the caller',
	),
	endpoint: createStringType(1, 512).describe(
		'The voice server endpoint the connection or one of its Go Live stream connections is resuming to. It must be the server the connection was placed on or last joined, or a server it was given a stream connection on',
	),
});

export type VoiceFluxerVoiceServerCheckRequest = z.infer<typeof VoiceFluxerVoiceServerCheckRequest>;

export const VoiceFluxerVoiceServerCheckStatus = createNamedStringLiteralUnion(
	[
		['up', 'up', 'The voice server answered its health check'],
		['down', 'down', 'The voice server is down, so a rejoin is placed on another voice server'],
		['unknown', 'unknown', 'The health of the voice server could not be read'],
	],
	'Health of the voice server',
);

export const VoiceFluxerVoiceServerCheckResponse = z.object({
	status: VoiceFluxerVoiceServerCheckStatus,
});

export type VoiceFluxerVoiceServerCheckResponse = z.infer<typeof VoiceFluxerVoiceServerCheckResponse>;
