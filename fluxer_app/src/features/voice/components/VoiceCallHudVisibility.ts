// SPDX-License-Identifier: AGPL-3.0-or-later

export const VOICE_HUD_IDLE_TIMEOUT_MS = 2500;

export interface VoiceHudFocus {
	within: boolean;
	visible: boolean;
}

export const VOICE_HUD_NO_FOCUS: VoiceHudFocus = {within: false, visible: false};

export interface VoiceHudInputs {
	pointerActive: boolean;
	pinned: boolean;
	keyboardMode: boolean;
	focus: VoiceHudFocus;
}

export function isVoiceHudVisible({pointerActive, pinned, keyboardMode, focus}: VoiceHudInputs): boolean {
	if (pointerActive || pinned) return true;
	return focus.visible || (keyboardMode && focus.within);
}
