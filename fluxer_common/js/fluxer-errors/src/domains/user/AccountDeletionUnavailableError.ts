// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ForbiddenError} from '@fluxer/errors/src/domains/core/ForbiddenError';

export class AccountDeletionUnavailableError extends ForbiddenError {
	constructor(target: 'account' | 'messages') {
		super({code: APIErrorCodes.ACCOUNT_DELETION_UNAVAILABLE, messageVariables: {target}});
	}
}
