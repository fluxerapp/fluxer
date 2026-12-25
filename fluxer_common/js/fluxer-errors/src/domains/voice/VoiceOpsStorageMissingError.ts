// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {statusError} from '@fluxer/errors/src/FluxerError';

export class VoiceOpsStorageMissingError extends statusError(503) {
	constructor() {
		super({code: APIErrorCodes.VOICE_OPS_TABLES_MISSING});
	}
}
