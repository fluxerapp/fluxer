// SPDX-License-Identifier: AGPL-3.0-or-later

import {recordAdminWrite} from '@app/api/admin/AdminAuditRecorder';
import {createApplicationID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {User} from '@app/api/models/User';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {ADMIN_OAUTH2_APPLICATION_ID} from '@fluxer/constants/src/Core';
import type {Context} from 'hono';

const ADMIN_APPLICATION_ID = createApplicationID(ADMIN_OAUTH2_APPLICATION_ID);

export async function revokeAdminAccess(ctx: Context<HonoEnv>, user: User): Promise<void> {
	await ctx.get('oauth2TokenRepository').deleteAllTokensForUserAndApplication(user.id, ADMIN_APPLICATION_ID);
	await ctx.get('adminApiKeyService').revokeAllKeysForUser(user.id);
	ctx.set('adminUserId', user.id);
	await recordAdminWrite(ctx, {targetType: 'user', targetId: user.id, action: 'revoke_admin_access'});
	Logger.info({user_id: user.id.toString()}, 'Admin access revoked');
}

export async function revokeAdminAccessAfterLogout(ctx: Context<HonoEnv>, user: User): Promise<void> {
	if (user.acls.size === 0) return;
	const currentSessionIdHash = ctx.get('authSession')?.sessionIdHash;
	const [remaining, lifetime] = await Promise.all([
		ctx.get('apiContext').services.users.listAuthSessions(user.id),
		getInstanceConfigRepository().getSsoSessionLifetime(),
	]);
	const othersLeft = remaining.some(
		(session) =>
			!session.isExpiredSsoSession(lifetime) &&
			(currentSessionIdHash === undefined || !session.sessionIdHash.equals(currentSessionIdHash)),
	);
	if (!othersLeft) {
		await revokeAdminAccess(ctx, user);
	}
}
