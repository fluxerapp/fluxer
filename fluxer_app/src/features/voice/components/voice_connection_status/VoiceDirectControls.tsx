// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {
	VOICE_DIRECT_CONNECTION_HINT_DESCRIPTOR,
	VOICE_DIRECT_CONNECTION_LABEL_DESCRIPTOR,
	VOICE_DIRECT_RELAY_ONLY_HINT_DESCRIPTOR,
	VOICE_DIRECT_RELAY_ONLY_LABEL_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import styles from '@app/features/voice/components/voice_connection_status/VoiceDirectControls.module.css';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {useFluxerVoiceDirect} from '@app/features/voice/hooks/useFluxerVoicePrivacy';
import VoiceP2pConsent from '@app/features/voice/state/VoiceP2pConsent';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

function setDirectConsent(channelId: string, consent: boolean, mesh: boolean): void {
	if (consent) {
		VoiceP2pConsent.agree(channelId);
		return;
	}
	VoiceP2pConsent.revoke(channelId);
	if (!mesh) return;
	void import('@app/features/voice/components/modals/MeshConsentWithdrawnModal').then(({MeshConsentWithdrawnModal}) => {
		ModalCommands.push(
			modal(() => (
				<MeshConsentWithdrawnModal
					channelId={channelId}
					data-flx="voice.voice-direct-controls.set-direct-consent.mesh-consent-withdrawn-modal"
				/>
			)),
		);
	});
}

export const VoiceDirectControls = observer(function VoiceDirectControls() {
	const {i18n} = useLingui();
	const direct = useFluxerVoiceDirect();
	const channelId = VoiceRuntime.channelId;
	if (direct === null || direct.notice === 'web' || channelId === null) return null;
	return (
		<div className={styles.controls} data-flx="voice.voice-direct-controls.controls">
			<Switch
				label={i18n._(VOICE_DIRECT_CONNECTION_LABEL_DESCRIPTOR)}
				description={i18n._(VOICE_DIRECT_CONNECTION_HINT_DESCRIPTOR)}
				value={VoiceP2pConsent.isAgreed(channelId)}
				onChange={(value) => setDirectConsent(channelId, value, direct.mode === 'mesh')}
				compact
				data-flx="voice.voice-direct-controls.switch.consent"
			/>
			<Switch
				label={i18n._(VOICE_DIRECT_RELAY_ONLY_LABEL_DESCRIPTOR)}
				description={i18n._(VOICE_DIRECT_RELAY_ONLY_HINT_DESCRIPTOR)}
				value={VoiceP2pConsent.relayOnly}
				onChange={(value) => VoiceP2pConsent.setRelayOnly(value)}
				compact
				data-flx="voice.voice-direct-controls.switch.relay-only"
			/>
		</div>
	);
});
