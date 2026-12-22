// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MediaProxyNsfwMode} from '@app/api/infrastructure/IMediaService';
import {
	type ExternalFetchRequest,
	type ExternalFetchResponse,
	IUnfurlerService,
	type UnfurlOptions,
	type UnfurlResult,
} from '@app/api/infrastructure/IUnfurlerService';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';

function unfurlTurnedOff(): ServiceUnavailableError {
	return new ServiceUnavailableError({message: 'The unfurl service is turned off on this instance'});
}

export class DisabledUnfurlerService extends IUnfurlerService {
	override readonly enabled = false;

	async unfurlWithCachePolicy(
		_url: string,
		_nsfwMode?: MediaProxyNsfwMode,
		_options?: UnfurlOptions,
	): Promise<UnfurlResult> {
		return {embeds: [], cacheTtlSeconds: null};
	}

	async verifyDomain(_domain: string, _token: string): Promise<boolean> {
		throw unfurlTurnedOff();
	}

	async fetchExternal(_request: ExternalFetchRequest): Promise<ExternalFetchResponse> {
		throw unfurlTurnedOff();
	}

	async resolveTxt(_name: string): Promise<Array<string>> {
		throw unfurlTurnedOff();
	}

	async activityPubPublicKey(): Promise<string | null> {
		return null;
	}
}
