// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceConnectionQuality} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import VoiceConnectionQualityHold from '@app/features/voice/state/VoiceConnectionQualityHold';
import {useEffect} from 'react';

export function useVoiceConnectionQualityHold(
	key: string | null,
	live: VoiceConnectionQuality | null,
	signalLive: boolean,
): VoiceConnectionQuality | null {
	const level = live?.level ?? null;
	const cause = live?.cause ?? null;
	const pingMs = live?.pingMs ?? null;
	const lossPercent = live?.lossPercent ?? null;
	useEffect(() => (key === null ? undefined : VoiceConnectionQualityHold.retain(key)), [key]);
	useEffect(() => {
		if (key === null || level === null || pingMs === null) return;
		VoiceConnectionQualityHold.track(key, {level, cause, pingMs, lossPercent});
	}, [key, level, cause, pingMs, lossPercent]);
	const reading = pingMs !== null;
	useEffect(() => {
		if (key !== null && !reading) VoiceConnectionQualityHold.markLost(key);
	}, [key, reading]);
	if (signalLive && live === null) return VoiceConnectionQualityHold.withoutReading(key);
	return VoiceConnectionQualityHold.apply(key, live);
}
