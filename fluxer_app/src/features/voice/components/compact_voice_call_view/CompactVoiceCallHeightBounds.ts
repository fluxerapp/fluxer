// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	COMPACT_VOICE_CALL_HEIGHT_MAX,
	COMPACT_VOICE_CALL_HEIGHT_MIN,
} from '@app/features/voice/state/CompactVoiceCallHeight';

export const COMPACT_HEIGHT_MIN = COMPACT_VOICE_CALL_HEIGHT_MIN;
const COMPACT_HEIGHT_CHAT_AREA_RESERVATION = 220;
export const COMPACT_HEIGHT_MESSAGES_SLIVER = 56;

export function getCompactHeightMax(compactHeightMin: number, remScale: number): number {
	const viewportLimitedMax = Math.round(window.innerHeight - COMPACT_HEIGHT_CHAT_AREA_RESERVATION * remScale);
	return Math.max(compactHeightMin, Math.min(viewportLimitedMax, Math.round(COMPACT_VOICE_CALL_HEIGHT_MAX * remScale)));
}

export function resolveCompactHeightMaxFromLayout({
	compactHeightMin,
	availableSpan,
	chatReservation,
	remScale,
}: {
	compactHeightMin: number;
	availableSpan: number;
	chatReservation: number;
	remScale: number;
}): number {
	const limited = Math.round(availableSpan - chatReservation);
	return Math.max(compactHeightMin, Math.min(limited, Math.round(COMPACT_VOICE_CALL_HEIGHT_MAX * remScale)));
}
