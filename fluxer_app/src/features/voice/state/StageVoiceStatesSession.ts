// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import {toStoredStageVoiceState} from '@app/features/voice/utils/StageUtils';
import {observable, runInAction} from 'mobx';

const served = observable.box(false);

export function isStageVoiceStatesSession(): boolean {
	return served.get();
}

export function setStageVoiceStatesSession(next: boolean): void {
	if (served.get() === next) return;
	runInAction(() => served.set(next));
}

export function storedStageVoiceState<T extends VoiceState>(
	voiceState: T,
	currentUserId: string | null | undefined,
): T {
	return served.get() ? voiceState : toStoredStageVoiceState(voiceState, currentUserId);
}
