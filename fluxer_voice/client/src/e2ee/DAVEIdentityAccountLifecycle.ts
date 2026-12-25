// SPDX-License-Identifier: AGPL-3.0-or-later

import {type DAVEIdentityDatabaseProvider, DAVEIdentityPersistence, DAVEIdentityStore} from './DAVEIdentityStore';

export async function deleteDAVEIdentityAccountData(
	identityOwnerKey: string,
	database: DAVEIdentityDatabaseProvider,
): Promise<void> {
	const store = new DAVEIdentityStore({persistence: DAVEIdentityPersistence.DEVICE, database});
	await store.deleteOwnerData(identityOwnerKey);
}
