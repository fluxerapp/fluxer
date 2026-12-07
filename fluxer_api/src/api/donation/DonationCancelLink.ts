// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHmac} from 'node:crypto';
import {Config} from '@app/api/Config';
import {isJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {signExpiringToken, verifyExpiringToken} from '@app/api/utils/SignedExpiringToken';
import {DONATION_CANCEL_LINK_EXPIRY_MS} from '@fluxer/constants/src/DonationConstants';

const KEY_DERIVATION_LABEL = 'fluxer.donation-cancel.v1';

interface DonationCancelTokenPayload {
	subscriptionId: string;
	expiresAt: number;
}

export type DonationCancelTokenResult =
	| {status: 'valid'; payload: DonationCancelTokenPayload}
	| {status: 'expired'}
	| {status: 'invalid'};

function deriveKey(): Buffer {
	return createHmac('sha256', Config.auth.sudoModeSecret).update(KEY_DERIVATION_LABEL).digest();
}

function isDonationCancelTokenPayload(value: unknown): value is DonationCancelTokenPayload {
	return (
		isJsonRecord(value) &&
		typeof value['subscriptionId'] === 'string' &&
		value['subscriptionId'].startsWith('sub_') &&
		typeof value['expiresAt'] === 'number' &&
		Number.isFinite(value['expiresAt'])
	);
}

export function donationCancelUrl(subscriptionId: string): string {
	const token = signExpiringToken(
		{subscriptionId, expiresAt: Date.now() + DONATION_CANCEL_LINK_EXPIRY_MS},
		deriveKey(),
	);
	return `${Config.endpoints.marketing}/donate/cancel?token=${token}`;
}

export function readDonationCancelToken(token: string): DonationCancelTokenResult {
	let signatureValid = false;
	const payload = verifyExpiringToken(token, deriveKey(), (value): value is DonationCancelTokenPayload => {
		signatureValid = isDonationCancelTokenPayload(value);
		return signatureValid;
	});
	if (payload) {
		return {status: 'valid', payload};
	}
	return signatureValid ? {status: 'expired'} : {status: 'invalid'};
}
