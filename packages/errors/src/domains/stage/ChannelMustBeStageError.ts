// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {BadRequestError} from '@fluxer/errors/src/domains/core/BadRequestError';

export class ChannelMustBeStageError extends BadRequestError {
	constructor() {
		super({code: APIErrorCodes.CHANNEL_MUST_BE_STAGE});
	}
}
