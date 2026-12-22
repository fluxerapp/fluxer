// SPDX-License-Identifier: AGPL-3.0-or-later

import type {User} from '@app/api/models/User';
import {PremiumFlags} from '@fluxer/constants/src/UserConstants';
import {PremiumPurchaseBlockedError} from '@fluxer/errors/src/domains/payment/PremiumPurchaseBlockedError';

export function isPurchaseHeld(user: Pick<User, 'premiumFlags'>): boolean {
	return (user.premiumFlags & PremiumFlags.PURCHASE_HELD) !== 0;
}

export function assertPurchaseNotHeld(user: Pick<User, 'premiumFlags'>): void {
	if (isPurchaseHeld(user)) {
		throw new PremiumPurchaseBlockedError('payment_dispute_open');
	}
}
