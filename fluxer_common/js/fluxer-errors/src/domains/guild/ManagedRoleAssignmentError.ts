// SPDX-License-Identifier: AGPL-3.0-or-later

import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ForbiddenError} from '@fluxer/errors/src/domains/core/ForbiddenError';

export class ManagedRoleAssignmentError extends ForbiddenError {
	constructor() {
		super({code: APIErrorCodes.MANAGED_ROLE_CANNOT_BE_ASSIGNED});
	}
}
