// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {BadRequestError} from '@fluxer/errors/src/domains/core/BadRequestError';

export class GiftCodeNonPremiumOnlyError extends BadRequestError {
	constructor(premiumTierName = 'Plutonium') {
		super({
			code: APIErrorCodes.GIFT_CODE_NON_PREMIUM_ONLY,
			messageVariables: {premium_tier_name: premiumTierName},
		});
	}
}
