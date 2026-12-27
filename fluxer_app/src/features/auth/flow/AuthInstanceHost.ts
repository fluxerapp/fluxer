// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {describeAPIEndpoint} from '@app/features/app/state/RuntimeConfig';
import {isOfficialInstanceHost, OFFICIAL_INSTANCE_DISPLAY_HOST} from '@fluxer/instance_bootstrap/src/OfficialInstance';

export interface AuthInstanceHost {
	readonly host: string;
	readonly official: boolean;
}

function webAppHost(snapshot: RuntimeConfigSnapshot): string | null {
	try {
		return new URL(snapshot.webAppEndpoint).host || null;
	} catch {
		return null;
	}
}

export function authInstanceHost(snapshot: RuntimeConfigSnapshot): AuthInstanceHost {
	const host = webAppHost(snapshot) ?? describeAPIEndpoint(snapshot.apiEndpoint);
	if (isOfficialInstanceHost(host)) return {host: OFFICIAL_INSTANCE_DISPLAY_HOST, official: true};
	return {host, official: false};
}
