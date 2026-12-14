// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';

export interface PremiumSourceRow {
	user_id: UserID;
	source: string;
	premium_type: number | null;
	until: Date | null;
	billing_cycle: string | null;
	will_cancel: boolean | null;
	grace_ends_at: Date | null;
	provider: string | null;
	updated_at: Date | null;
}

export const PREMIUM_SOURCE_COLUMNS = [
	'user_id',
	'source',
	'premium_type',
	'until',
	'billing_cycle',
	'will_cancel',
	'grace_ends_at',
	'provider',
	'updated_at',
] as const satisfies ReadonlyArray<keyof PremiumSourceRow>;

export interface UserBadgeSourceRow {
	user_id: UserID;
	source: string;
	badge_id: bigint;
	label: string | null;
	number: number | null;
	hidden: boolean | null;
}

export const USER_BADGE_SOURCE_COLUMNS = [
	'user_id',
	'source',
	'badge_id',
	'label',
	'number',
	'hidden',
] as const satisfies ReadonlyArray<keyof UserBadgeSourceRow>;

export interface UserExtensionDataRow {
	user_id: UserID;
	extension: string;
	data: string | null;
	updated_at: Date | null;
}

export const USER_EXTENSION_DATA_COLUMNS = [
	'user_id',
	'extension',
	'data',
	'updated_at',
] as const satisfies ReadonlyArray<keyof UserExtensionDataRow>;
