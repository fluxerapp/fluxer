// SPDX-License-Identifier: AGPL-3.0-or-later

import {RoomContext} from '@app/features/voice/call/CallHooks';
import {useMaybeVoiceRoom} from '@app/features/voice/components/VoiceRoomContext';
import {LiveKitRoomScope} from '@app/features/voice/engine/livekit/LiveKitCallComponents';
import type React from 'react';

function VoiceRoomScope({children}: {children: React.ReactNode}): React.ReactElement {
	const room = useMaybeVoiceRoom();
	return (
		<RoomContext.Provider value={room}>
			<LiveKitRoomScope room={room} data-flx="voice.voice-room-scope.voice-room-scope.live-kit-room-scope">
				{children}
			</LiveKitRoomScope>
		</RoomContext.Provider>
	);
}

export function withVoiceRoomScope<P extends object>(Component: React.ComponentType<P>): React.FC<P> {
	function ScopedToVoiceRoom(props: P): React.ReactElement {
		return (
			<VoiceRoomScope data-flx="voice.voice-room-scope.scoped-to-voice-room.voice-room-scope">
				<Component data-flx="voice.voice-room-scope.scoped-to-voice-room.component" {...props} />
			</VoiceRoomScope>
		);
	}
	return ScopedToVoiceRoom;
}
