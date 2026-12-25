// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import VoiceSavedIdentity from '@app/features/voice/state/VoiceSavedIdentity';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const SAVED_IDENTITY_DESCRIPTOR = msg({
	message: 'Use a saved identity on this device',
	comment:
		'Privacy > Voice encryption: switch. When on, this device keeps one encryption identity across calls, so verification codes stay the same from call to call.',
});
const SAVED_IDENTITY_DESCRIPTION_DESCRIPTOR = msg({
	message:
		"Keeps your verification codes the same between calls. This device's public key is stored with {productName}.",
	comment:
		'Privacy > Voice encryption: description under the saved identity switch. productName is the name of the service the app is signed in to.',
});

export const VoiceEncryptionTabContent: React.FC = observer(() => {
	const {i18n} = useLingui();
	return (
		<Switch
			label={i18n._(SAVED_IDENTITY_DESCRIPTOR)}
			description={i18n._(SAVED_IDENTITY_DESCRIPTION_DESCRIPTOR, {productName: RuntimeConfig.productName})}
			value={VoiceSavedIdentity.enabled}
			onChange={VoiceSavedIdentity.setEnabled}
			data-flx="user.privacy-safety-tab.voice-encryption-tab.switch.saved-identity"
		/>
	);
});
