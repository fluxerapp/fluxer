// SPDX-License-Identifier: AGPL-3.0-or-later

import VoiceCallViewPresence from '@app/features/voice/state/VoiceCallViewPresence';
import {useEffect} from 'react';

export function useVoiceCallViewPresence(channelId: string, showsVideo: boolean): void {
	useEffect(() => {
		if (!showsVideo) return;
		VoiceCallViewPresence.enter(channelId);
		return () => VoiceCallViewPresence.leave(channelId);
	}, [channelId, showsVideo]);
}
