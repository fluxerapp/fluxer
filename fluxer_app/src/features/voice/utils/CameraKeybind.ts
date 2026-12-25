// SPDX-License-Identifier: AGPL-3.0-or-later

export type CameraKeybindStep = 'disable' | 'enable' | 'none';

export interface CameraKeybindState {
	connected: boolean;
	cameraOn: boolean;
	canStream: boolean;
	participantLimitReached: boolean;
	userCapBlocked: boolean;
}

export function resolveCameraKeybindStep(state: CameraKeybindState): CameraKeybindStep {
	if (state.cameraOn) return 'disable';
	if (!state.connected || !state.canStream) return 'none';
	if (state.participantLimitReached || state.userCapBlocked) return 'none';
	return 'enable';
}
