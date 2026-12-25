// SPDX-License-Identifier: AGPL-3.0-or-later

import {TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import styles from '@app/features/voice/components/stage/VoiceStage.module.css';
import {
	VOICE_CONNECTION_CONNECTING_DESCRIPTOR,
	VOICE_CONNECTION_FAILED_DESCRIPTOR,
	VOICE_CONNECTION_RECONNECTING_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {selectVoiceStagePhaseFor} from '@app/features/voice/engine/VoiceStageSelectors';
import type {VoiceStageStatus} from '@app/features/voice/presentation/VoiceStagePhase';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useCallback} from 'react';

interface VoiceStageStatusLineProps {
	guildId: string | null;
	channelId: string;
	className?: string;
}

export const VoiceStageStatusLineView = function VoiceStageStatusLineView({
	status,
	onRetry,
	className,
}: {
	status: VoiceStageStatus;
	onRetry: () => void;
	className?: string;
}) {
	const {i18n} = useLingui();
	let text = '';
	if (status === 'connecting') text = i18n._(VOICE_CONNECTION_CONNECTING_DESCRIPTOR);
	else if (status === 'reconnecting') text = i18n._(VOICE_CONNECTION_RECONNECTING_DESCRIPTOR);
	else if (status === 'failed') text = i18n._(VOICE_CONNECTION_FAILED_DESCRIPTOR);
	return (
		<span
			className={clsx(styles.statusLine, status === 'failed' && styles.statusLineFailed, className)}
			data-voice-stage-status={status}
			data-flx="voice.stage.voice-stage-status-line"
		>
			{text}
			{status === 'failed' && (
				<FocusRing offset={-2} data-flx="voice.stage.voice-stage-status-line.focus-ring">
					<button
						type="button"
						className={styles.statusRetry}
						onClick={onRetry}
						data-flx="voice.stage.voice-stage-status-line.button.retry"
					>
						{i18n._(TRY_AGAIN_DESCRIPTOR)}
					</button>
				</FocusRing>
			)}
		</span>
	);
};

export const VoiceStageStatusLine = observer(function VoiceStageStatusLine({
	guildId,
	channelId,
	className,
}: VoiceStageStatusLineProps) {
	const phase = selectVoiceStagePhaseFor(guildId, channelId);
	const handleRetry = useCallback(() => {
		void VoiceRuntime.retryFailedVoiceConnection();
	}, []);
	return (
		<VoiceStageStatusLineView
			status={phase.status}
			onRetry={handleRetry}
			className={className}
			data-flx="voice.stage.voice-stage-status-line.view"
		/>
	);
});
