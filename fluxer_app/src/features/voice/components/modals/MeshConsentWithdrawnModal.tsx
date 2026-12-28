// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {leaveVoiceChannelAsUser} from '@app/features/voice/commands/VoiceLeaveCommands';
import VoiceP2pConsent from '@app/features/voice/state/VoiceP2pConsent';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useRef} from 'react';

const STAY_DESCRIPTOR = msg({
	message: 'Stay',
	comment:
		'Button on the dialog shown after turning off direct connections in a peer-to-peer channel. Keeps the user in the channel without audio or video.',
});

const TURN_BACK_ON_DESCRIPTOR = msg({
	message: 'Turn direct connections back on',
	comment:
		'Button on the dialog shown after turning off direct connections in a peer-to-peer channel. Restores direct connections so the user hears people again.',
});

const LEAVE_DESCRIPTOR = msg({
	message: 'Leave channel',
	comment:
		'Button on the dialog shown after turning off direct connections in a peer-to-peer channel. Leaves the voice channel.',
});

export const MeshConsentWithdrawnModal = observer(({channelId}: {channelId: string}) => {
	const {i18n} = useLingui();
	const initialFocusRef = useRef<HTMLButtonElement | null>(null);
	const handleStay = () => {
		ModalCommands.pop();
	};
	const handleRestore = () => {
		VoiceP2pConsent.agree(channelId);
		ModalCommands.pop();
	};
	const handleLeave = () => {
		ModalCommands.pop();
		leaveVoiceChannelAsUser();
	};
	return (
		<Modal.Root
			size="small"
			centered
			initialFocusRef={initialFocusRef}
			data-flx="voice.mesh-consent-withdrawn-modal.modal-root"
		>
			<Modal.Header
				title={<Trans>You can't hear anyone right now</Trans>}
				data-flx="voice.mesh-consent-withdrawn-modal.modal-header"
			/>
			<Modal.Content data-flx="voice.mesh-consent-withdrawn-modal.modal-content">
				<Modal.ContentLayout data-flx="voice.mesh-consent-withdrawn-modal.modal-content-layout">
					<Modal.Description data-flx="voice.mesh-consent-withdrawn-modal.description">
						<Trans>
							This channel connects people directly. With direct connections off, you stay in the channel but nobody can
							hear or see you, and you can't hear or see them, until you turn direct connections back on or leave.
						</Trans>
					</Modal.Description>
				</Modal.ContentLayout>
			</Modal.Content>
			<Modal.Footer data-flx="voice.mesh-consent-withdrawn-modal.modal-footer">
				<Button variant="secondary" onClick={handleStay} data-flx="voice.mesh-consent-withdrawn-modal.button.stay">
					{i18n._(STAY_DESCRIPTOR)}
				</Button>
				<Button
					variant="secondary"
					onClick={handleRestore}
					data-flx="voice.mesh-consent-withdrawn-modal.button.restore"
				>
					{i18n._(TURN_BACK_ON_DESCRIPTOR)}
				</Button>
				<Button
					variant="danger"
					onClick={handleLeave}
					ref={initialFocusRef}
					data-flx="voice.mesh-consent-withdrawn-modal.button.leave"
				>
					{i18n._(LEAVE_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});
