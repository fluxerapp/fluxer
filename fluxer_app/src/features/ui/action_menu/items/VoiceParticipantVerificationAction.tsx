// SPDX-License-Identifier: AGPL-3.0-or-later

import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {openVoiceVerificationCodeModal} from '@app/features/voice/components/modals/VoiceVerificationCodeModal';
import {VERIFY_ENCRYPTION_DESCRIPTOR} from '@app/features/voice/e2ee/DAVEVerificationMessages';
import {useFluxerVoiceCallPeer} from '@app/features/voice/hooks/useFluxerVoicePrivacy';
import {useLingui} from '@lingui/react/macro';
import {ShieldCheckIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

interface VoiceParticipantVerificationActionProps {
	userId: string;
	connectionId?: string;
	displayName: string;
	onClose: () => void;
}

export const VoiceParticipantVerificationAction = observer(function VoiceParticipantVerificationAction({
	userId,
	connectionId,
	displayName,
	onClose,
}: VoiceParticipantVerificationActionProps) {
	const {i18n} = useLingui();
	const callPeer = useFluxerVoiceCallPeer(userId, connectionId);
	if (callPeer === null) {
		return null;
	}
	return (
		<MenuItem
			icon={
				<ShieldCheckIcon
					size={remFromPx(16)}
					weight="fill"
					data-flx="ui.action-menu.items.voice-participant-verification-action.shield-check-icon"
				/>
			}
			onClick={() => {
				onClose();
				openVoiceVerificationCodeModal({
					privacy: callPeer.privacy,
					participantKey: callPeer.peer.key,
					displayName,
				});
			}}
			data-flx="ui.action-menu.items.voice-participant-verification-action.menu-item.verify-encryption"
		>
			{i18n._(VERIFY_ENCRYPTION_DESCRIPTOR)}
		</MenuItem>
	);
});
