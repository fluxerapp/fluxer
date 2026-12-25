// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {BadRequestError} from '@fluxer/errors/src/domains/core/BadRequestError';

export class DaveInvalidPublicKeySelfSignatureError extends BadRequestError {
	constructor() {
		super({code: APIErrorCodes.DAVE_INVALID_PUBLIC_KEY_SELF_SIGNATURE});
	}
}
