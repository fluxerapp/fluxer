// SPDX-License-Identifier: AGPL-3.0-or-later

import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import ContextMenuState, {isContextMenuNodeTarget} from '@app/features/ui/state/ContextMenu';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import Users from '@app/features/user/state/Users';
import {LazyVoiceDetailsPopout} from '@app/features/voice/components/LazyVoiceComponents';
import {fluxerVoicePrivacy} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import type {ParticipantKey} from '@fluxer/voice_client';

const VOICE_STREAM_PRIVACY_POPOUT_KEY = 'voice-stream-privacy-code';

export function canShowVoiceStreamPrivacyCode(): boolean {
	return !MobileLayout.isMobileLayout() && fluxerVoicePrivacy(VoiceRuntime.room) !== null;
}

export function ownVoiceStreamKey(): ParticipantKey | null {
	const userId = Users.currentUserId;
	const connectionId = VoiceRuntime.connectionId;
	return userId === null || connectionId === null ? null : {userId, sessionId: connectionId};
}

export function openVoiceStreamPrivacyCodeFromMenu(stream: ParticipantKey, onCloseMenu: () => void): void {
	const target = ContextMenuState.contextMenu?.target.target ?? null;
	onCloseMenu();
	if (!isContextMenuNodeTarget(target) || !target.isConnected) {
		return;
	}
	PopoutCommands.open({
		key: VOICE_STREAM_PRIVACY_POPOUT_KEY,
		position: 'top',
		target,
		offsetMainAxis: 8,
		render: ({onClose}) => (
			<LazyVoiceDetailsPopout
				onClose={onClose}
				openOnPrivacy
				focusStream={stream}
				data-flx="voice.voice-stream-privacy-code.voice-details-popout"
			/>
		),
	});
}
