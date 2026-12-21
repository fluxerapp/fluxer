// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {defaultCodeStatusError} from '@fluxer/errors/src/FluxerError';

export class SupportResourcesSendFailedError extends defaultCodeStatusError(
	502,
	APIErrorCodes.SUPPORT_RESOURCES_SEND_FAILED,
) {}
