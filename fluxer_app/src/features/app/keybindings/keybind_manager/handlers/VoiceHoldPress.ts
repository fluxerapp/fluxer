// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HoldAction} from '@app/features/app/keybindings/utils/RuntimeKeybinds';

export type VoiceHoldDeafenedBy = 'moderator' | 'self';

export interface VoiceHoldPressHost {
	inCall(): boolean;
	callConnectionId(): string | null;
	isPushToTalkEffective(): boolean;
	deafenedBy(): VoiceHoldDeafenedBy | null;
	showDeafenedNotice(by: VoiceHoldDeafenedBy): void;
	pressHoldSource(action: HoldAction, sourceId: string): boolean;
	applyPushToTalkHold(held: boolean): void;
	applyPushToMuteHold(held: boolean): void;
}

export function createOncePerCallNotice(callConnectionId: () => string | null): (show: () => void) => void {
	let noticedConnectionId: string | null = null;
	return (show) => {
		const connectionId = callConnectionId();
		if (connectionId === null || connectionId === noticedConnectionId) return;
		noticedConnectionId = connectionId;
		show();
	};
}

export function createVoiceHoldPress(host: VoiceHoldPressHost): (action: HoldAction, sourceId: string) => void {
	const noticeOncePerCall = createOncePerCallNotice(() => host.callConnectionId());
	const noticeDeafenedOncePerCall = () => {
		const by = host.deafenedBy();
		if (by !== null) noticeOncePerCall(() => host.showDeafenedNotice(by));
	};
	return (action, sourceId) => {
		if (!host.inCall()) return;
		switch (action) {
			case 'voice_push_to_talk':
			case 'voice_push_to_talk_priority':
				if (!host.isPushToTalkEffective()) return;
				noticeDeafenedOncePerCall();
				if (host.pressHoldSource(action, sourceId)) host.applyPushToTalkHold(true);
				return;
			case 'voice_push_to_mute':
				if (host.isPushToTalkEffective()) return;
				if (host.pressHoldSource(action, sourceId)) host.applyPushToMuteHold(true);
				return;
			case 'voice_priority_vad':
				if (host.isPushToTalkEffective()) return;
				host.pressHoldSource(action, sourceId);
				return;
		}
	};
}
