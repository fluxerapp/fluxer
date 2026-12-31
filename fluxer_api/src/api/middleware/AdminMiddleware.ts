// SPDX-License-Identifier: AGPL-3.0-or-later

import {adminPortOutcome, countAdminRequestOutcome, sessionTokenOutcome} from '@app/api/admin/AdminAccessGate';
import {type AdminAuditAttribution, runWithAdminAuditAttribution} from '@app/api/admin/AdminAuditAttribution';
import {isOperatorRequest, readOperatorClient, readOperatorHostUser} from '@app/api/admin/operator/OperatorRequests';
import {createApplicationID, createUserID} from '@app/api/BrandedTypes';
import {assertMutableUserId, SYSTEM_USER_ID} from '@app/api/constants/Core';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {AdminACLs, filterKnownAdminACLs} from '@fluxer/constants/src/AdminACLs';
import {ADMIN_OAUTH2_APPLICATION_ID} from '@fluxer/constants/src/Core';
import {AccessDeniedError} from '@fluxer/errors/src/domains/core/AccessDeniedError';
import {AppNotFoundHandler} from '@fluxer/errors/src/domains/core/ErrorHandlers';
import {MissingACLError} from '@fluxer/errors/src/domains/core/MissingACLError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {UnauthorizedError} from '@fluxer/errors/src/domains/core/UnauthorizedError';
import {SnowflakeType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

const ADMIN_OAUTH2_APPLICATION_ID_BRANDED = createApplicationID(ADMIN_OAUTH2_APPLICATION_ID);
type AdminAuthTokenType = 'bearer' | 'session' | 'admin_api_key' | 'operator';
const ADMIN_TARGET_USER_PARAMS = ['user_id', 'target_user_id'] as const;

function ensureBearerIsBuiltInAdminApplication(ctx: Context<HonoEnv>): void {
	if (ctx.get('oauthBearerApplicationId') !== ADMIN_OAUTH2_APPLICATION_ID_BRANDED) {
		throw new AccessDeniedError();
	}
}

function getAdminTokenType(ctx: Context<HonoEnv>): AdminAuthTokenType {
	const tokenType = ctx.get('authTokenType');
	if (tokenType === 'bearer' || tokenType === 'session' || tokenType === 'admin_api_key') {
		return tokenType;
	}
	if (tokenType === 'operator' && isOperatorRequest(ctx)) {
		return tokenType;
	}
	throw new UnauthorizedError();
}

function ensureAdminCanAuthenticate(adminUser: User, tokenType: AdminAuthTokenType): void {
	if (tokenType === 'operator') {
		return;
	}
	if (!adminUser.acls.has(AdminACLs.AUTHENTICATE) && !adminUser.acls.has(AdminACLs.WILDCARD)) {
		throw new MissingPermissionsError();
	}
}

export function hasAdminACL(granted: ReadonlySet<string>, acl: string): boolean {
	return granted.has(acl) || granted.has(AdminACLs.WILDCARD);
}

export function requireGrantedAdminACLs(granted: ReadonlySet<string>, required: Iterable<string>): void {
	if (granted.has(AdminACLs.WILDCARD)) return;
	for (const acl of required) {
		if (!granted.has(acl)) throw new MissingACLError(acl);
	}
}

export function requireGrantedTargetACLs(granted: ReadonlySet<string>, targetAcls: Iterable<string>): void {
	requireGrantedAdminACLs(granted, filterKnownAdminACLs(targetAcls));
}

function hasAnyAdminACL(acls: Set<string>, requiredACLs: ReadonlyArray<string>): boolean {
	return acls.has(AdminACLs.WILDCARD) || requiredACLs.some((acl) => acls.has(acl));
}

function intersectAdminApiKeyACLs(keyAcls: ReadonlySet<string>, ownerAcls: ReadonlySet<string>): Set<string> {
	if (ownerAcls.has(AdminACLs.WILDCARD)) {
		return new Set(keyAcls);
	}
	if (keyAcls.has(AdminACLs.WILDCARD)) {
		return new Set(ownerAcls);
	}
	return new Set(Array.from(keyAcls).filter((acl) => ownerAcls.has(acl)));
}

function getRequestAdminACLs(ctx: Context<HonoEnv>, adminUser: User, tokenType: AdminAuthTokenType): Set<string> {
	if (tokenType === 'operator') {
		return new Set([AdminACLs.WILDCARD]);
	}
	if (tokenType === 'admin_api_key') {
		return intersectAdminApiKeyACLs(ctx.get('adminApiKeyAcls') ?? new Set(), adminUser.acls);
	}
	return adminUser.acls;
}

function getAdminAuditAttribution(ctx: Context<HonoEnv>, tokenType: AdminAuthTokenType): AdminAuditAttribution | null {
	if (tokenType === 'operator') {
		const via = readOperatorClient(ctx.req.raw);
		const hostUser = readOperatorHostUser(ctx.req.raw);
		return hostUser === null ? {via} : {via, host_user: hostUser};
	}
	if (tokenType === 'admin_api_key') {
		const keyId = ctx.get('adminApiKeyId');
		return keyId === null || keyId === undefined ? null : {via: `api_key:${keyId}`};
	}
	return null;
}

function ensureAdminTargetIsMutable(ctx: Context<HonoEnv>): void {
	if (ctx.req.method === 'GET') {
		return;
	}
	for (const paramName of ADMIN_TARGET_USER_PARAMS) {
		const rawUserId = ctx.req.param(paramName);
		if (rawUserId === undefined) {
			continue;
		}
		const parsedUserId = SnowflakeType.safeParse(rawUserId);
		if (!parsedUserId.success) {
			continue;
		}
		assertMutableUserId(createUserID(parsedUserId.data));
	}
}

function requireAdminAccess(requiredACLs: ReadonlyArray<string>) {
	return createMiddleware<HonoEnv>(async (ctx, next) => {
		const portOutcome = adminPortOutcome(ctx);
		if (portOutcome === 'refused') {
			countAdminRequestOutcome(ctx, ctx.get('authTokenType') ?? 'none', portOutcome);
			return AppNotFoundHandler(ctx);
		}
		if (ctx.get('authTokenType') === 'admin_service') {
			const principal = ctx.get('adminServicePrincipal');
			if (!principal) throw new UnauthorizedError();
			const acls = new Set(principal.acls);
			if (!hasAnyAdminACL(acls, requiredACLs)) throw new MissingACLError(requiredACLs[0] ?? AdminACLs.AUTHENTICATE);
			ensureAdminTargetIsMutable(ctx);
			countAdminRequestOutcome(ctx, 'admin_service', portOutcome);
			ctx.set('adminUserId', SYSTEM_USER_ID);
			ctx.set('adminUserAcls', acls);
			return runWithAdminAuditAttribution({via: `service:${principal.name}`, service_key: principal.key}, next);
		}
		const adminUser = ctx.get('user');
		if (!adminUser) throw new UnauthorizedError();
		const tokenType = getAdminTokenType(ctx);
		const sessionOutcome = sessionTokenOutcome(ctx, adminUser.id, tokenType);
		countAdminRequestOutcome(ctx, tokenType, sessionOutcome === 'allowed' ? portOutcome : sessionOutcome);
		if (sessionOutcome === 'refused') throw new UnauthorizedError();
		if (tokenType === 'bearer') {
			ensureBearerIsBuiltInAdminApplication(ctx);
		}
		const requestAcls = getRequestAdminACLs(ctx, adminUser, tokenType);
		Logger.debug(
			{
				adminUserId: adminUser.id.toString(),
				acls: Array.from(requestAcls),
				requiredACLs,
				tokenType,
			},
			'Checking admin ACL requirements',
		);
		ensureAdminCanAuthenticate(adminUser, tokenType);
		if (!hasAnyAdminACL(requestAcls, requiredACLs)) {
			throw new MissingACLError(requiredACLs[0] ?? AdminACLs.AUTHENTICATE);
		}
		ensureAdminTargetIsMutable(ctx);
		ctx.set('adminUserId', adminUser.id);
		ctx.set('adminUserAcls', requestAcls);
		return runWithAdminAuditAttribution(getAdminAuditAttribution(ctx, tokenType), next);
	});
}

export function requireAdminACL(requiredACL: string) {
	return requireAdminAccess([requiredACL]);
}

export function requireAnyAdminACL(requiredACLs: Array<string>) {
	return requireAdminAccess(requiredACLs);
}
