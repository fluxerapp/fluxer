// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	getMobileAppNagbarDismissedKey,
	MobileAppNagbarVariant,
	resolveMobileAppNagbarVariant,
} from '@app/features/app/components/layout/app_layout/nagbars/MobileAppNagbarVariant';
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

const ANDROID_APP_MESSAGE_DESCRIPTOR = msg({
	message: 'You can get the Fluxer app for Android on {googlePlay} and chat from your phone.',
	comment:
		'Nagbar body telling people that the Fluxer app for Android phones can be installed from Google Play. {googlePlay} is the store brand name Google Play and must stay as is. Keep Fluxer and Android untranslated. Keep the tone calm and plain.',
});
const ANDROID_APP_BUTTON_DESCRIPTOR = msg({
	message: 'Get it on {googlePlay}',
	comment:
		'Button in the Android app nagbar that opens the Fluxer listing on Google Play. {googlePlay} is the store brand name Google Play and must stay as is. Use the wording Google Play uses for its own "Get it on Google Play" badge in this language when one exists. Keep it short.',
});
const IOS_APP_MESSAGE_DESCRIPTOR = msg({
	message: 'You can get the Fluxer app for iPhone and iPad on the {appStore}.',
	comment:
		'Nagbar body shown in a web browser on an iPhone or iPad, telling people that the Fluxer app can be installed from the App Store. {appStore} is the store brand name App Store and must stay as is. Keep Fluxer, iPhone and iPad untranslated. Keep the tone calm and plain.',
});
const IOS_APP_BUTTON_DESCRIPTOR = msg({
	message: 'Download on the {appStore}',
	comment:
		'Button in the iPhone and iPad app nagbar that opens the Fluxer listing on the App Store. {appStore} is the store brand name App Store and must stay as is. Use the wording Apple uses for its own "Download on the App Store" badge in this language when one exists. Keep it short.',
});
const ALL_STORES_MESSAGE_DESCRIPTOR = msg({
	message: 'You can get the Fluxer app for iPhone, iPad and Android on the {appStore} and {googlePlay}.',
	comment:
		'Nagbar body shown on computers, telling people that the Fluxer app for phones and tablets can be installed from the App Store and Google Play. Two buttons with the store names follow it. {appStore} is the store brand name App Store and {googlePlay} is the store brand name Google Play, both must stay as is. Keep Fluxer, iPhone, iPad and Android untranslated. Keep the tone calm and plain.',
});

export const MobileAppNagbar = observer(({isMobile}: {isMobile: boolean}) => {
	const {i18n} = useLingui();
	const variant = resolveMobileAppNagbarVariant();
	const handleDismiss = () => {
		NagbarCommands.dismissNagbar(getMobileAppNagbarDismissedKey(variant));
	};
	const openStore = (url: string) => {
		handleDismiss();
		openExternalUrl(url);
	};
	const storeValues = {appStore: APP_STORE_NAME, googlePlay: GOOGLE_PLAY_NAME};
	const appStoreButton = (label: string) => (
		<NagbarButton
			isMobile={isMobile}
			onClick={() => openStore(APP_STORE_URL)}
			data-flx="app.app-layout.nagbars.mobile-app-nagbar.nagbar-button.open-app-store"
		>
			{label}
		</NagbarButton>
	);
	const googlePlayButton = (label: string) => (
		<NagbarButton
			isMobile={isMobile}
			onClick={() => openStore(GOOGLE_PLAY_URL)}
			data-flx="app.app-layout.nagbars.mobile-app-nagbar.nagbar-button.open-google-play"
		>
			{label}
		</NagbarButton>
	);
	const content = (() => {
		switch (variant) {
			case MobileAppNagbarVariant.APP_STORE:
				return {
					message: i18n._(IOS_APP_MESSAGE_DESCRIPTOR, storeValues),
					actions: appStoreButton(i18n._(IOS_APP_BUTTON_DESCRIPTOR, storeValues)),
				};
			case MobileAppNagbarVariant.GOOGLE_PLAY:
				return {
					message: i18n._(ANDROID_APP_MESSAGE_DESCRIPTOR, storeValues),
					actions: googlePlayButton(i18n._(ANDROID_APP_BUTTON_DESCRIPTOR, storeValues)),
				};
			case MobileAppNagbarVariant.ALL_STORES:
				return {
					message: i18n._(ALL_STORES_MESSAGE_DESCRIPTOR, storeValues),
					actions: (
						<>
							{appStoreButton(APP_STORE_NAME)}
							{googlePlayButton(GOOGLE_PLAY_NAME)}
						</>
					),
				};
		}
	})();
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
				message={content.message}
				actions={content.actions}
				data-flx="app.app-layout.nagbars.mobile-app-nagbar.nagbar-content"
			/>
		</Nagbar>
	);
});
