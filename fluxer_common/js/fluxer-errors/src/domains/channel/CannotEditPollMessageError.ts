// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {BadRequestError} from '@fluxer/errors/src/domains/core/BadRequestError';

export class CannotEditPollMessageError extends BadRequestError {
	constructor() {
		super({code: APIErrorCodes.CANNOT_EDIT_POLL_MESSAGE});
	}
}
