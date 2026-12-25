// SPDX-License-Identifier: AGPL-3.0-or-later

export const STAGE_FOCUS_HANDOFF_TTL_MS = 2000;

interface PendingStageFocus {
	readonly channelId: string;
	readonly at: number;
}

let pending: PendingStageFocus | null = null;

export function requestVoiceStageFocus(channelId: string, at: number = performance.now()): void {
	pending = {channelId, at};
}

export function consumeVoiceStageFocus(channelId: string, now: number = performance.now()): boolean {
	const request = pending;
	if (request === null) return false;
	if (now - request.at > STAGE_FOCUS_HANDOFF_TTL_MS) {
		pending = null;
		return false;
	}
	if (request.channelId !== channelId) return false;
	pending = null;
	return true;
}
