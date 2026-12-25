// SPDX-License-Identifier: AGPL-3.0-or-later

export type ScreenShareKeybindStep = 'stop' | 'open-picker' | 'none';

export interface ScreenShareKeybindState {
	connected: boolean;
	sharing: boolean;
	canStream: boolean;
}

export function resolveScreenShareKeybindStep(state: ScreenShareKeybindState): ScreenShareKeybindStep {
	if (!state.connected) return 'none';
	if (state.sharing) return 'stop';
	return state.canStream ? 'open-picker' : 'none';
}
