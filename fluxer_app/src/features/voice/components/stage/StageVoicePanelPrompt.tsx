// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {openAudience, StageInvitePrompt} from '@app/features/voice/components/stage/StageBar';
import styles from '@app/features/voice/components/stage/StageVoicePanelPrompt.module.css';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import StageChannels from '@app/features/voice/state/StageChannels';
import {STAGE_REQUEST_COUNT_DESCRIPTOR} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, canModerateStage, resolveStageRole} from '@app/features/voice/utils/StageUtils';
import {useLingui} from '@lingui/react/macro';
import {HandPalmIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

export const StageVoicePanelPrompt = observer(function StageVoicePanelPrompt({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? '';
	const localState = VoiceRuntime.getCurrentUserVoiceState(guildId);
	const role = resolveStageRole(localState?.channel_id === channel.id ? localState : null);
	const handlesRequests = canModerateStage(channel) || canManageStageSpeakers(channel);
	const requestCount = handlesRequests ? StageChannels.getCounts(channel.id).requestCount : 0;
	const hidden = StageChannels.isBarShown(channel.id);
	const showInvite = role === 'invited' && !hidden;
	const showRequests = requestCount > 0 && !hidden;
	return (
		<div role="status" className={styles.prompt} data-flx="voice.stage-voice-panel-prompt.prompt">
			{showInvite && <StageInvitePrompt channel={channel} data-flx="voice.stage-voice-panel-prompt.invite" />}
			{showRequests && (
				<FocusRing offset={-2} data-flx="voice.stage-voice-panel-prompt.focus-ring">
					<button
						type="button"
						className={styles.requests}
						onClick={() => openAudience(channel)}
						data-flx="voice.stage-voice-panel-prompt.button.requests"
					>
						<HandPalmIcon
							className={styles.requestsIcon}
							weight="bold"
							aria-hidden={true}
							data-flx="voice.stage-voice-panel-prompt.requests-icon"
						/>
						{i18n._(STAGE_REQUEST_COUNT_DESCRIPTOR, {count: requestCount})}
					</button>
				</FocusRing>
			)}
		</div>
	);
});
