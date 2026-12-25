// SPDX-License-Identifier: AGPL-3.0-or-later

import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {VoicePresentationAnnouncer} from '@app/features/voice/presentation/VoicePresentationAnnouncer';

const readPresentation = () => VoiceRuntime.presentation;

export function VoiceCallAnnouncer() {
	return <VoicePresentationAnnouncer read={readPresentation} data-flx="voice.voice-call-announcer.announcer" />;
}
