// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import styles from '@app/features/voice/components/VoiceConnectionStatus.module.css';
import {WaveformIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';

export function openAudioProcessingModal(): void {
	void import('@app/features/voice/components/voice_connection_status/AudioProcessingModal').then(
		({AudioProcessingModal}) => {
			ModalCommands.push(
				modal(() => (
					<AudioProcessingModal data-flx="voice.voice-connection-status.open-noise-suppression-modal.audio-processing-modal" />
				)),
			);
		},
	);
}

interface AudioProcessingButtonProps {
	active: boolean;
	label: string;
	onClick: () => void;
	pressed?: boolean;
}

export function AudioProcessingButton({active, label, onClick, pressed}: AudioProcessingButtonProps) {
	return (
		<Tooltip text={label} data-flx="voice.voice-connection-status.audio-processing-button.tooltip">
			<FocusRing offset={-2} data-flx="voice.voice-connection-status.audio-processing-button.focus-ring">
				<button
					type="button"
					className={clsx(styles.controlButton, active && styles.selected)}
					onClick={onClick}
					aria-label={label}
					aria-pressed={pressed}
					data-flx="voice.voice-connection-status.audio-processing-button.control-button.click"
				>
					<WaveformIcon
						weight="bold"
						className={styles.icon}
						data-flx="voice.voice-connection-status.audio-processing-button.icon"
					/>
				</button>
			</FocusRing>
		</Tooltip>
	);
}
