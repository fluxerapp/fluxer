// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {BadRequestError} from '@fluxer/errors/src/domains/core/BadRequestError';

export class NotAPollMessageError extends BadRequestError {
	constructor() {
		super({code: APIErrorCodes.NOT_A_POLL_MESSAGE});
	}
}
