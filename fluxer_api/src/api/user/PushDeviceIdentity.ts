// SPDX-License-Identifier: AGPL-3.0-or-later

import type {PushSubscriptionPlatform} from '@app/api/database/types/UserTypes';
import type {PushSubscription} from '@app/api/models/PushSubscription';

const RELAY_LEGS = new Set(['apns', 'apns-voip', 'fcm']);
const RAW_TOKEN_LEGS: Partial<Record<PushSubscriptionPlatform, string>> = {
	ios_apns: 'apns',
	ios_apns_voip: 'apns-voip',
	android_fcm: 'fcm',
};

export function relayDeviceIdentity(endpoint: string): string | null {
	let url: URL;
	try {
		url = new URL(endpoint);
	} catch {
		return null;
	}
	if (url.protocol !== 'https:') return null;
	const segments = url.pathname.split('/').slice(1);
	if (segments[0] !== 'relay' || segments[1] !== 'v1') return null;
	const leg = segments[2];
	if (leg === undefined || !RELAY_LEGS.has(leg)) return null;
	const expectedLength = leg === 'fcm' ? 5 : 6;
	if (segments.length !== expectedLength) return null;
	const deviceToken = decodeSegment(segments[expectedLength - 1]!);
	if (!deviceToken || segments.slice(3).some((segment) => segment.length === 0)) return null;
	return `${leg}:${deviceToken}`;
}

function decodeSegment(segment: string): string | null {
	try {
		return decodeURIComponent(segment);
	} catch {
		return null;
	}
}

export function pushDeviceIdentity(platform: PushSubscriptionPlatform, endpoint: string): string {
	const relay = relayDeviceIdentity(endpoint);
	if (relay) return relay;
	const rawLeg = RAW_TOKEN_LEGS[platform];
	if (rawLeg && !URL.canParse(endpoint)) return `${rawLeg}:${endpoint}`;
	return `${platform}:${endpoint}`;
}

export function dedupePushDevices(subscriptions: ReadonlyArray<PushSubscription>): Array<PushSubscription> {
	const preferred = [...subscriptions].sort((a, b) => Number(b.threadChannels) - Number(a.threadChannels));
	const seen = new Set<string>();
	return preferred.filter((subscription) => {
		const identity = pushDeviceIdentity(subscription.platform, subscription.endpoint);
		if (seen.has(identity)) return false;
		seen.add(identity);
		return true;
	});
}
