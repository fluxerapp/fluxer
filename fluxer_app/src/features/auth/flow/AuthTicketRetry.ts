// SPDX-License-Identifier: AGPL-3.0-or-later

import {failureCode, failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';

export function isExpiredSignInTicket(error: unknown): boolean {
	if (failureCode(error) === APIErrorCodes.UNKNOWN_SIGN_IN_TICKET) return true;
	if (failureCode(error) === ValidationErrorCodes.INVALID_OR_EXPIRED_TICKET) return true;
	return (failureValidationErrors(error) ?? []).some(
		(fault) => fault.code === ValidationErrorCodes.INVALID_OR_EXPIRED_TICKET,
	);
}

export class SignUpAttemptExpiredError extends Error {
	constructor() {
		super('Sign-up attempt expired');
		this.name = 'SignUpAttemptExpiredError';
	}
}

export async function withFreshTicket<T>(
	ticket: string,
	call: (ticket: string) => Promise<T>,
	reidentify: () => Promise<string>,
): Promise<{readonly value: T; readonly ticket: string}> {
	try {
		return {value: await call(ticket), ticket};
	} catch (caught) {
		if (!isExpiredSignInTicket(caught)) throw caught;
	}
	const renewed = await reidentify();
	try {
		return {value: await call(renewed), ticket: renewed};
	} catch (caught) {
		if (isExpiredSignInTicket(caught)) throw new SignUpAttemptExpiredError();
		throw caught;
	}
}
