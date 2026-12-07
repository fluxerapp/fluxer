// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {legacyOriginForTarget} from '@app/api/instance/LegacyWebOrigins';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {WebAuthnCredential} from '@app/api/models/WebAuthnCredential';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';

export interface CredentialRpSelection {
	rpId: string;
	credentials: Array<WebAuthnCredential>;
}

export function isPasskeyTargetOrigin(ctx: ApiContext, origin: string | null | undefined): boolean {
	if (ctx.services.config.instance.selfHosted || !origin) return false;
	return legacyOriginForTarget(origin) !== null;
}

export function passkeyLegacyOriginFor(targetOrigin: string): string {
	return legacyOriginForTarget(targetOrigin)!;
}

export function passkeyMigrationRpId(ctx: ApiContext): string {
	return readOptionalEnv('FLUXER_PASSKEY_MIGRATION_RP_ID')?.trim() || ctx.services.config.auth.passkeys.rpId;
}

export function effectiveRpId(ctx: ApiContext, credential: WebAuthnCredential): string {
	return credential.rpId ?? ctx.services.config.auth.passkeys.rpId;
}

export function visibleWebAuthnCredentials(credentials: Array<WebAuthnCredential>): Array<WebAuthnCredential> {
	return credentials.filter((credential) => credential.supersededBy === null);
}

function requestedPasskeyRpId(ctx: ApiContext, rpId: string | null | undefined): string | null {
	if (ctx.services.config.instance.selfHosted || !rpId) return null;
	return rpId === passkeyMigrationRpId(ctx) || rpId === ctx.services.config.auth.passkeys.rpId ? rpId : null;
}

function prefersMigrationRp(
	ctx: ApiContext,
	origin: string | null | undefined,
	requestedRpId: string | null | undefined,
): boolean {
	const requested = requestedPasskeyRpId(ctx, requestedRpId);
	if (requested !== null) return requested === passkeyMigrationRpId(ctx);
	return isPasskeyTargetOrigin(ctx, origin);
}

export function originRpId(ctx: ApiContext, origin: string | null | undefined, requestedRpId?: string | null): string {
	return prefersMigrationRp(ctx, origin, requestedRpId)
		? passkeyMigrationRpId(ctx)
		: ctx.services.config.auth.passkeys.rpId;
}

export async function isPasskeyMigrationActive(ctx: ApiContext, origin: string | null | undefined): Promise<boolean> {
	if (!isPasskeyTargetOrigin(ctx, origin)) return false;
	const config = await getInstanceConfigRepository().getDomainMigrationConfig();
	return config.enabled;
}

function credentialGroup(ctx: ApiContext, credentials: Array<WebAuthnCredential>, rpId: string): CredentialRpSelection {
	return {rpId, credentials: credentials.filter((credential) => effectiveRpId(ctx, credential) === rpId)};
}

export function selectCredentialRp(
	ctx: ApiContext,
	origin: string | null | undefined,
	credentials: Array<WebAuthnCredential>,
	requestedRpId?: string | null,
): CredentialRpSelection {
	const legacyRpId = ctx.services.config.auth.passkeys.rpId;
	const visible = visibleWebAuthnCredentials(credentials);
	if (prefersMigrationRp(ctx, origin, requestedRpId)) {
		const target = credentialGroup(ctx, visible, passkeyMigrationRpId(ctx));
		return target.credentials.length > 0 ? target : credentialGroup(ctx, visible, legacyRpId);
	}
	const legacy = credentialGroup(ctx, credentials, legacyRpId);
	return legacy.credentials.length > 0 ? legacy : credentialGroup(ctx, visible, passkeyMigrationRpId(ctx));
}
