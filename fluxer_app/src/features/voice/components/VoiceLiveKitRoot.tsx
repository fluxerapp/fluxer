// SPDX-License-Identifier: AGPL-3.0-or-later

import {VoiceRoomContext} from '@app/features/voice/components/VoiceRoomContext';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {observer} from 'mobx-react-lite';
import type React from 'react';

interface VoiceLiveKitRootProps {
	children: React.ReactNode;
	'data-flx'?: string;
}

const VoiceRoomAudioSlot = observer(function VoiceRoomAudioSlot() {
	const runtime = VoiceRuntime.module;
	if (runtime === null) return null;
	return <runtime.VoiceRoomAudio room={VoiceRuntime.room} data-flx="voice.voice-live-kit-root.voice-room-audio" />;
});

export const VoiceLiveKitRoot = observer(function VoiceLiveKitRoot({children}: VoiceLiveKitRootProps) {
	return (
		<VoiceRoomContext.Provider value={VoiceRuntime.room ?? undefined}>
			{children}
			<VoiceRoomAudioSlot data-flx="voice.voice-live-kit-root.voice-room-audio-slot" />
		</VoiceRoomContext.Provider>
	);
});
