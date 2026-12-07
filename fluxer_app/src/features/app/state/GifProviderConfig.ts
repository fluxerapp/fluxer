// SPDX-License-Identifier: AGPL-3.0-or-later

export type GifProvider = string;

export interface GifProviderInfo {
	name: GifProvider;
	displayName: string;
	attributionRequired: boolean;
}

export interface GifProviderInfoInput {
	name: GifProvider;
	displayName?: string | null;
	attributionRequired?: boolean | null;
}

export function normalizeGifProviderInfo(input: GifProviderInfoInput): GifProviderInfo {
	return {
		name: input.name,
		displayName: input.displayName || input.name,
		attributionRequired: input.attributionRequired ?? false,
	};
}
