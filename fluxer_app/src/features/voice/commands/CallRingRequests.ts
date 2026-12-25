// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import GeoIP from '@app/features/app/state/GeoIP';
import {http} from '@app/features/platform/transport/RestTransport';

interface CallRingRequest {
	recipients?: Array<string>;
	latitude?: string;
	longitude?: string;
}

export function currentGeoCoordinates(): Pick<CallRingRequest, 'latitude' | 'longitude'> {
	const latitude = GeoIP.latitude;
	const longitude = GeoIP.longitude;
	return latitude && longitude ? {latitude, longitude} : {};
}

export const CALL_RING_RETRIES = 2;

interface CallRingDelivery {
	readonly signal?: AbortSignal;
	readonly retries?: number;
}

export async function requestCallRing(
	channelId: string,
	recipients?: ReadonlyArray<string>,
	delivery: CallRingDelivery = {},
): Promise<void> {
	const retries = delivery.retries ?? 0;
	await http.post(Endpoints.CHANNEL_CALL_RING(channelId), {
		body: {...(recipients ? {recipients: [...recipients]} : {}), ...currentGeoCoordinates()} satisfies CallRingRequest,
		signal: delivery.signal,
		retries,
		mode: retries > 0 ? 'auto-retry' : 'strict',
	});
}

export async function requestCallStopRinging(channelId: string, recipients?: ReadonlyArray<string>): Promise<void> {
	await http.post(Endpoints.CHANNEL_CALL_STOP_RINGING(channelId), {
		body: (recipients ? {recipients: [...recipients]} : {}) satisfies Pick<CallRingRequest, 'recipients'>,
	});
}
