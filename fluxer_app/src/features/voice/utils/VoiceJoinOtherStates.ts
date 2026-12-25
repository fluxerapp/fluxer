// SPDX-License-Identifier: AGPL-3.0-or-later

import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';

interface VoiceJoinOtherStatesScope {
	readonly localConnectionId: string | null;
	readonly ownStaleConnectionIds: ReadonlyArray<string>;
	readonly switchedUserId: string | null;
}

export function voiceJoinOtherStates(
	states: Readonly<Record<string, NormalizedVoiceState>>,
	scope: VoiceJoinOtherStatesScope,
): Array<NormalizedVoiceState> {
	const result: Array<NormalizedVoiceState> = [];
	for (const voiceState of Object.values(states)) {
		if (voiceState.connection_id === scope.localConnectionId) continue;
		if (scope.ownStaleConnectionIds.includes(voiceState.connection_id)) continue;
		if (scope.switchedUserId !== null && voiceState.user_id === scope.switchedUserId) continue;
		result.push(voiceState);
	}
	return result;
}
