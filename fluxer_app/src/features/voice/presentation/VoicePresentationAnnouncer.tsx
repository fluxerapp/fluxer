// SPDX-License-Identifier: AGPL-3.0-or-later

import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {selectVoiceConnectionFailedStatus} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {
	VOICE_CONNECTION_CONNECTED_DESCRIPTOR,
	VOICE_CONNECTION_CONNECTING_DESCRIPTOR,
	VOICE_CONNECTION_FAILED_STATUS_DESCRIPTORS,
	VOICE_CONNECTION_RECONNECTING_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import type {VoiceAnnouncement, VoicePresentation} from '@app/features/voice/presentation/VoicePresentation';
import styles from '@app/features/voice/presentation/VoicePresentationAnnouncer.module.css';
import type {MessageDescriptor} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {useEffect, useRef} from 'react';

const ANNOUNCEMENT_DESCRIPTORS: Record<Exclude<VoiceAnnouncement, 'failed'>, MessageDescriptor> = {
	connecting: VOICE_CONNECTION_CONNECTING_DESCRIPTOR,
	reconnecting: VOICE_CONNECTION_RECONNECTING_DESCRIPTOR,
	connected: VOICE_CONNECTION_CONNECTED_DESCRIPTOR,
};

function announcementDescriptor(
	announce: VoiceAnnouncement,
	failureReason: VoicePresentation['failureReason'],
): MessageDescriptor {
	if (announce === 'failed') {
		return VOICE_CONNECTION_FAILED_STATUS_DESCRIPTORS[selectVoiceConnectionFailedStatus(failureReason)];
	}
	return ANNOUNCEMENT_DESCRIPTORS[announce];
}

interface VoicePresentationAnnouncerProps {
	readonly read: () => VoicePresentation;
}

export function VoicePresentationAnnouncer({read}: VoicePresentationAnnouncerProps) {
	const {i18n} = useLingui();
	const region = useRef<HTMLSpanElement>(null);
	useEffect(
		() =>
			safeReaction(read, (presentation, previous) => {
				const element = region.current;
				if (element === null) return;
				if (presentation.phase === 'idle') {
					element.textContent = '';
					return;
				}
				if (presentation.announce === null || presentation.announceSeq === previous.announceSeq) return;
				element.textContent = i18n._(announcementDescriptor(presentation.announce, presentation.failureReason));
			}),
		[read, i18n],
	);
	return (
		<span
			ref={region}
			className={styles.announcer}
			role="status"
			aria-live="polite"
			aria-atomic="true"
			data-flx="voice.presentation.voice-presentation-announcer"
		/>
	);
}
