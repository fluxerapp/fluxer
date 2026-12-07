// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {Config} from '@app/api/Config';
import type {UserRow} from '@app/api/database/types/UserTypes';
import type {User} from '@app/api/models/User';
import {mapUserToPrivateResponse} from '@app/api/user/UserMappers';
import {AttestedAgeFloors} from '@fluxer/constants/src/AgeRangeConstants';
import type {GeoipResult} from '@pkgs/geoip/src/GeoipLookup';

export function isAgePolicyRestrictedRegion(geoip: Pick<GeoipResult, 'countryCode' | 'regionCode'>): boolean {
	const regionCode = geoip.regionCode ?? null;
	return Config.instance.agePolicy.restricted.some(
		(entry) =>
			entry.countryCode === geoip.countryCode && (entry.regionCode === null || entry.regionCode === regionCode),
	);
}

export async function applyAdultAgeRange(ctx: ApiContext, user: User, receivedAt: Date): Promise<User> {
	const storedAdultIsNewer =
		user.attestedAgeFloor === AttestedAgeFloors.ADULT &&
		user.ageAttestedAt !== null &&
		user.ageAttestedAt.getTime() >= receivedAt.getTime();
	if (storedAdultIsNewer) return user;
	return saveAgeRange(ctx, user, {attested_age_floor: AttestedAgeFloors.ADULT, age_attested_at: receivedAt});
}

export async function removeAgeRange(ctx: ApiContext, user: User): Promise<User> {
	if (user.attestedAgeFloor === null && user.ageAttestedAt === null) return user;
	return saveAgeRange(ctx, user, {attested_age_floor: null, age_attested_at: null});
}

async function saveAgeRange(
	ctx: ApiContext,
	user: User,
	patch: Pick<UserRow, 'attested_age_floor' | 'age_attested_at'>,
): Promise<User> {
	const updated = await ctx.services.users.patchUpsert(user.id, patch, user.toRow());
	if (user.attestedAgeFloor !== updated.attestedAgeFloor) {
		await ctx.services.gateway.dispatchPresence({
			userId: user.id,
			event: 'USER_UPDATE',
			data: mapUserToPrivateResponse(updated),
		});
	}
	return updated;
}
