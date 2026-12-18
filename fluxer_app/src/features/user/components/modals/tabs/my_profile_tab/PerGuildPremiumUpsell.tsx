// SPDX-License-Identifier: AGPL-3.0-or-later

import {getPremiumProductName, shouldShowPremiumFeatures} from '@app/features/premium/utils/PremiumUtils';
import {PlutoniumUpsell} from '@app/features/ui/plutonium_upsell/PlutoniumUpsell';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {Trans} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

export const PerGuildPremiumUpsell = observer(() => {
	const PREMIUM_PRODUCT_NAME = getPremiumProductName();
	const showPremium = shouldShowPremiumFeatures();
	if (!showPremium) {
		return (
			<WarningAlert data-flx="user.my-profile-tab.per-guild-premium-upsell.instance-notice">
				<Trans>
					Customizing your banner, accent color, and bio for individual communities is not enabled on this instance.
					Community nicknames, avatars, and pronouns are available for everyone.
				</Trans>
			</WarningAlert>
		);
	}
	return (
		<PlutoniumUpsell data-flx="user.my-profile-tab.per-guild-premium-upsell.plutonium-upsell">
			<Trans>
				Customizing your banner, accent color, and bio for individual communities requires {PREMIUM_PRODUCT_NAME}.
				Community nicknames, avatars, and pronouns are free for everyone. Animated avatars need {PREMIUM_PRODUCT_NAME}.
			</Trans>
		</PlutoniumUpsell>
	);
});
