// SPDX-License-Identifier: AGPL-3.0-or-later

import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import styles from '@app/features/voice/components/popout/PoppedOutBar.module.css';
import {
	CALL_POPPED_OUT_DESCRIPTOR,
	FOCUS_WINDOW_DESCRIPTOR,
	STAGE_POPPED_OUT_DESCRIPTOR,
} from '@app/features/voice/components/popout/PoppedOutOverlay';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import PopoutWindowManager, {getVoiceCallPopoutKey} from '@app/features/voice/state/PopoutWindowManager';
import {POP_BACK_IN_DESCRIPTOR} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {ArrowSquareOutIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

export const PoppedOutBar = observer(function PoppedOutBar({channelId, stage}: {channelId: string; stage: boolean}) {
	const {i18n} = useLingui();
	const popoutKey = getVoiceCallPopoutKey(channelId);
	return (
		<div
			className={styles.bar}
			data-jump-section={isFluxerVoiceSwitchOn() ? 'call' : undefined}
			data-flx="voice.popped-out-bar.bar"
		>
			<div className={styles.status} role="status" data-flx="voice.popped-out-bar.status">
				<ArrowSquareOutIcon
					size={remFromPx(18)}
					weight="bold"
					className={styles.icon}
					aria-hidden={true}
					data-flx="voice.popped-out-bar.arrow-square-out-icon"
				/>
				<span className={styles.message} data-flx="voice.popped-out-bar.message">
					{i18n._(stage ? STAGE_POPPED_OUT_DESCRIPTOR : CALL_POPPED_OUT_DESCRIPTOR)}
				</span>
			</div>
			<div className={styles.actions} data-flx="voice.popped-out-bar.actions">
				<Button
					variant="secondary"
					compact
					fitContent
					onClick={() => PopoutWindowManager.close(popoutKey)}
					data-flx="voice.popped-out-bar.button.pop-back-in"
				>
					{i18n._(POP_BACK_IN_DESCRIPTOR)}
				</Button>
				<Button
					variant="primary"
					compact
					fitContent
					onClick={() => PopoutWindowManager.focus(popoutKey)}
					data-flx="voice.popped-out-bar.button.focus-window"
				>
					{i18n._(FOCUS_WINDOW_DESCRIPTOR)}
				</Button>
			</div>
		</div>
	);
});
