// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/VoiceStateIcons.module.css';
import {CAMERA_ON_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {HeadphonesSlashIcon} from '@app/features/ui/components/icons/HeadphonesSlashIcon';
import {LiveBadge} from '@app/features/ui/components/LiveBadge';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {
	getVoiceDeafenedByModeratorsStatusLabel,
	getVoiceDeafenedStatusLabel,
	getVoiceNoSpeakPermissionLabel,
	VOICE_MUTED_BY_MODERATORS_DESCRIPTOR,
	VOICE_MUTED_FOR_YOU_DESCRIPTOR,
	VOICE_PRIORITY_SPEAKING_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {MegaphoneSimpleIcon, MicrophoneSlashIcon, VideoCameraIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

const MUTED_DESCRIPTOR = msg({
	message: 'Muted',
	context: 'microphone-state',
	comment: 'Short label in the app layout voice state icons.',
});

interface Props {
	isSelfMuted: boolean;
	isSelfDeafened: boolean;
	isGuildMuted: boolean;
	isGuildDeafened: boolean;
	isPermissionMuted?: boolean;
	isLocallyMuted?: boolean;
	isCurrentUser?: boolean;
	isCameraOn?: boolean;
	isScreenSharing?: boolean;
	isPrioritySpeaker?: boolean;
	className?: string;
}

export const VoiceStateIcons = observer(
	({
		isSelfMuted,
		isSelfDeafened,
		isGuildMuted,
		isGuildDeafened,
		isPermissionMuted = false,
		isLocallyMuted = false,
		isCurrentUser = false,
		isCameraOn,
		isScreenSharing,
		isPrioritySpeaker = false,
		className,
	}: Props) => {
		const {i18n} = useLingui();
		let muteLabel: string;
		if (isGuildMuted) {
			muteLabel = i18n._(VOICE_MUTED_BY_MODERATORS_DESCRIPTOR);
		} else if (isPermissionMuted) {
			muteLabel = getVoiceNoSpeakPermissionLabel(i18n, isCurrentUser);
		} else if (isLocallyMuted) {
			muteLabel = i18n._(VOICE_MUTED_FOR_YOU_DESCRIPTOR);
		} else {
			muteLabel = i18n._(MUTED_DESCRIPTOR);
		}
		const muteClassName =
			isGuildMuted || isPermissionMuted || isLocallyMuted ? styles.iconGuildAction : styles.iconMuted;
		const deafenLabel = isGuildDeafened
			? getVoiceDeafenedByModeratorsStatusLabel(i18n, isCurrentUser)
			: getVoiceDeafenedStatusLabel(i18n, isCurrentUser);
		return (
			<div className={clsx(styles.container, className)} data-flx="app.voice-state-icons.container">
				{isPrioritySpeaker && (
					<Tooltip text={i18n._(VOICE_PRIORITY_SPEAKING_DESCRIPTOR)} data-flx="app.voice-state-icons.priority-tooltip">
						<span
							role="img"
							aria-label={i18n._(VOICE_PRIORITY_SPEAKING_DESCRIPTOR)}
							className={clsx(styles.icon, styles.iconPriority)}
							data-flx="app.voice-state-icons.priority-icon-slot"
						>
							<MegaphoneSimpleIcon
								weight="fill"
								aria-hidden={true}
								className={clsx(styles.icon, styles.iconPriority)}
								data-flx="app.voice-state-icons.priority-icon"
							/>
						</span>
					</Tooltip>
				)}
				{isCameraOn && (
					<Tooltip text={i18n._(CAMERA_ON_DESCRIPTOR)} data-flx="app.voice-state-icons.tooltip">
						<VideoCameraIcon
							weight="fill"
							className={clsx(styles.icon, styles.iconMuted)}
							data-flx="app.voice-state-icons.icon"
						/>
					</Tooltip>
				)}
				{(isGuildMuted || isPermissionMuted || isLocallyMuted || isSelfMuted) && (
					<Tooltip text={muteLabel} data-flx="app.voice-state-icons.tooltip--2">
						<MicrophoneSlashIcon
							weight="fill"
							className={clsx(styles.icon, muteClassName)}
							data-flx="app.voice-state-icons.icon--2"
						/>
					</Tooltip>
				)}
				{(isGuildDeafened || isSelfDeafened) && (
					<Tooltip text={deafenLabel} data-flx="app.voice-state-icons.tooltip--3">
						<HeadphonesSlashIcon
							weight="fill"
							className={clsx(styles.icon, isGuildDeafened ? styles.iconGuildAction : styles.iconMuted)}
							data-flx="app.voice-state-icons.icon--3"
						/>
					</Tooltip>
				)}
				{isScreenSharing && <LiveBadge data-flx="app.voice-state-icons.live-badge" />}
			</div>
		);
	},
);
