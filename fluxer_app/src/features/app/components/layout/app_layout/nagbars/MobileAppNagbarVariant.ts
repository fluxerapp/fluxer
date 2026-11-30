// SPDX-License-Identifier: AGPL-3.0-or-later

import {isIOSMobileOrTabletUserAgent} from '@app/features/platform/notifications/NotificationAlertOptions';
import type {NagbarToggleKey} from '@app/features/ui/state/Nagbar';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';

export const MobileAppNagbarVariant = {
	APP_STORE: 'app-store',
	GOOGLE_PLAY: 'google-play',
	ALL_STORES: 'all-stores',
} as const;

export type MobileAppNagbarVariant = ValueOf<typeof MobileAppNagbarVariant>;

export function resolveMobileAppNagbarVariant(): MobileAppNagbarVariant {
	if (isIOSMobileOrTabletUserAgent(navigator.userAgent, navigator.maxTouchPoints)) {
		return MobileAppNagbarVariant.APP_STORE;
	}
	if (/Android/i.test(navigator.userAgent)) return MobileAppNagbarVariant.GOOGLE_PLAY;
	return MobileAppNagbarVariant.ALL_STORES;
}

export function getMobileAppNagbarDismissedKey(variant: MobileAppNagbarVariant): NagbarToggleKey {
	return variant === MobileAppNagbarVariant.APP_STORE ? 'iosAppDismissed' : 'androidAppDismissed';
}
