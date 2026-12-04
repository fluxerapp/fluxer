// SPDX-License-Identifier: AGPL-3.0-or-later

import {Nagbar} from '@app/features/app/components/layout/Nagbar';
import {NagbarButton} from '@app/features/app/components/layout/NagbarButton';
import {NagbarContent} from '@app/features/app/components/layout/NagbarContent';
import {NAGBAR_TONES, NagbarToneKind} from '@app/features/app/components/layout/NagbarTones';
import {
	APP_STORE_NAME,
	APP_STORE_URL,
	GOOGLE_PLAY_NAME,
	GOOGLE_PLAY_URL,
} from '@app/features/app/config/I18nDisplayConstants';
import * as NagbarCommands from '@app/features/ui/commands/NagbarCommands';
import {openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

const MOBILE_APP_MESSAGE_DESCRIPTOR = msg({
	message: 'You can get the Fluxer app for iPhone, iPad and Android on the {appStore} and {googlePlay}.',
	comment:
		'Nagbar body shown on every device, telling people that the Fluxer app for phones and tablets can be installed from the App Store and Google Play. Two buttons with the store names follow it. {appStore} is the store brand name App Store and {googlePlay} is the store brand name Google Play, both must stay as is. Keep Fluxer, iPhone, iPad and Android untranslated. Keep the tone calm and plain.',
});

export const MobileAppNagbar = observer(({isMobile}: {isMobile: boolean}) => {
	const {i18n} = useLingui();
	const handleDismiss = () => {
		NagbarCommands.dismissNagbar('mobileAppDismissed');
	};
	const openStore = (url: string) => {
		handleDismiss();
		openExternalUrl(url);
	};
	return (
		<Nagbar
			isMobile={isMobile}
			backgroundColor={NAGBAR_TONES[NagbarToneKind.BRAND].backgroundColor}
			textColor={NAGBAR_TONES[NagbarToneKind.BRAND].textColor}
			dismissible
			onDismiss={handleDismiss}
			data-flx="app.app-layout.nagbars.mobile-app-nagbar.nagbar"
		>
			<NagbarContent
				isMobile={isMobile}
				onDismiss={handleDismiss}
				message={i18n._(MOBILE_APP_MESSAGE_DESCRIPTOR, {appStore: APP_STORE_NAME, googlePlay: GOOGLE_PLAY_NAME})}
				actions={
					<>
						<NagbarButton
							isMobile={isMobile}
							onClick={() => openStore(APP_STORE_URL)}
							data-flx="app.app-layout.nagbars.mobile-app-nagbar.nagbar-button.open-app-store"
						>
							{APP_STORE_NAME}
						</NagbarButton>
						<NagbarButton
							isMobile={isMobile}
							onClick={() => openStore(GOOGLE_PLAY_URL)}
							data-flx="app.app-layout.nagbars.mobile-app-nagbar.nagbar-button.open-google-play"
						>
							{GOOGLE_PLAY_NAME}
						</NagbarButton>
					</>
				}
				data-flx="app.app-layout.nagbars.mobile-app-nagbar.nagbar-content"
			/>
		</Nagbar>
	);
});
