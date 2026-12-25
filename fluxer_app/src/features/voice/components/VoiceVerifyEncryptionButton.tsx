// SPDX-License-Identifier: AGPL-3.0-or-later

import {Button} from '@app/features/ui/button/Button';
import {openVoiceVerificationCodeModal} from '@app/features/voice/components/modals/VoiceVerificationCodeModal';
import styles from '@app/features/voice/components/VoiceVerifyEncryptionButton.module.css';
import {VERIFY_ENCRYPTION_DESCRIPTOR} from '@app/features/voice/e2ee/DAVEVerificationMessages';
import {useFluxerVoiceCallPeer} from '@app/features/voice/hooks/useFluxerVoicePrivacy';
import {useLingui} from '@lingui/react/macro';
import {ShieldCheckIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

interface VoiceVerifyEncryptionButtonProps {
	userId: string;
	displayName: string;
	onOpen: () => void;
}

export const VoiceVerifyEncryptionButton = observer(function VoiceVerifyEncryptionButton({
	userId,
	displayName,
	onOpen,
}: VoiceVerifyEncryptionButtonProps) {
	const {i18n} = useLingui();
	const callPeer = useFluxerVoiceCallPeer(userId);
	if (callPeer === null) {
		return null;
	}
	return (
		<div className={styles.container} data-flx="voice.voice-verify-encryption-button.container">
			<Button
				small
				fitContainer
				variant="secondary"
				leftIcon={<ShieldCheckIcon weight="fill" data-flx="voice.voice-verify-encryption-button.shield-check-icon" />}
				onClick={() => {
					onOpen();
					openVoiceVerificationCodeModal({privacy: callPeer.privacy, participantKey: callPeer.peer.key, displayName});
				}}
				data-flx="voice.voice-verify-encryption-button.button.verify-encryption"
			>
				{i18n._(VERIFY_ENCRYPTION_DESCRIPTOR)}
			</Button>
		</div>
	);
});
