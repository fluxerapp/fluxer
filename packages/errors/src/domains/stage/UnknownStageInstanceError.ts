// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {NotFoundError} from '@fluxer/errors/src/domains/core/NotFoundError';

export class UnknownStageInstanceError extends NotFoundError {
	constructor() {
		super({code: APIErrorCodes.UNKNOWN_STAGE_INSTANCE});
	}
}
