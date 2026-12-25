// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ConflictError} from '@fluxer/errors/src/domains/core/ConflictError';

export class VoiceOpsPinVersionConflictError extends ConflictError {
	constructor() {
		super({code: APIErrorCodes.VOICE_OPS_PIN_VERSION_CONFLICT});
	}
}
