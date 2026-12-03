// SPDX-License-Identifier: AGPL-3.0-or-later

import {Nagbar} from '@app/features/app/components/layout/Nagbar';
import {NagbarButton} from '@app/features/app/components/layout/NagbarButton';
import {NagbarContent} from '@app/features/app/components/layout/NagbarContent';
import {NAGBAR_TONES, NagbarToneKind} from '@app/features/app/components/layout/NagbarTones';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {
	ACCEPT_INVITE_DESCRIPTOR,
	DECLINE_INVITE_DESCRIPTOR,
	INVITED_NOTICE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {isStageChannelId, resolveStageRole} from '@app/features/voice/utils/StageUtils';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';

export function useStageSpeakerInvite(): {guildId: string; channelId: string} | null {
	useVoiceRuntimeVersion();
	const guildId = VoiceRuntime.guildId;
	const channelId = VoiceRuntime.channelId;
	if (!guildId || !channelId || !isStageChannelId(channelId)) return null;
	const voiceState = VoiceRuntime.getCurrentUserVoiceState(guildId);
	if (voiceState?.channel_id !== channelId || resolveStageRole(voiceState) !== 'invited') return null;
	return {guildId, channelId};
}

export const StageSpeakerInviteNagbar = observer(({isMobile}: {isMobile: boolean}) => {
	const {i18n} = useLingui();
	const invite = useStageSpeakerInvite();
	const [pending, setPending] = useState(false);
	if (!invite) return null;
	const respond = (action: (guildId: string, channelId: string) => Promise<boolean>) => {
		setPending(true);
		void action(invite.guildId, invite.channelId).finally(() => setPending(false));
	};
	return (
		<Nagbar
			isMobile={isMobile}
			backgroundColor={NAGBAR_TONES[NagbarToneKind.VOICE].backgroundColor}
			textColor={NAGBAR_TONES[NagbarToneKind.VOICE].textColor}
			data-flx="app.app-layout.nagbars.stage-speaker-invite-nagbar.nagbar"
		>
			<NagbarContent
				isMobile={isMobile}
				message={i18n._(INVITED_NOTICE_DESCRIPTOR)}
				actions={
					<>
						<NagbarButton
							isMobile={isMobile}
							onClick={() => respond(StageCommands.acceptSpeakerInvite)}
							disabled={pending}
							data-flx="app.app-layout.nagbars.stage-speaker-invite-nagbar.nagbar-button.accept"
						>
							{i18n._(ACCEPT_INVITE_DESCRIPTOR)}
						</NagbarButton>
						<NagbarButton
							isMobile={isMobile}
							variant="inverted-outline"
							onClick={() => respond(StageCommands.declineSpeakerInvite)}
							disabled={pending}
							data-flx="app.app-layout.nagbars.stage-speaker-invite-nagbar.nagbar-button.decline"
						>
							{i18n._(DECLINE_INVITE_DESCRIPTOR)}
						</NagbarButton>
					</>
				}
				data-flx="app.app-layout.nagbars.stage-speaker-invite-nagbar.nagbar-content"
			/>
		</Nagbar>
	);
});
