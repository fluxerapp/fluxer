// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ValueOf} from '@fluxer/constants/src/ValueOf';

export const AttestedAgeFloors = {
	ADULT: 'adult',
	MINOR: 'minor',
	UNDER_MINIMUM: 'under_minimum',
} as const;

export type AttestedAgeFloor = ValueOf<typeof AttestedAgeFloors>;

const ATTESTED_AGE_FLOOR_VALUES: ReadonlyArray<AttestedAgeFloor> = Object.values(AttestedAgeFloors);

export function isAttestedAgeFloor(value: unknown): value is AttestedAgeFloor {
	return typeof value === 'string' && (ATTESTED_AGE_FLOOR_VALUES as ReadonlyArray<string>).includes(value);
}
