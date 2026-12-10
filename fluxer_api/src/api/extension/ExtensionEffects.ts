// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {createApiContext} from '@app/api/CreateApiContext';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import type {GatewayDispatchEvent} from '@app/api/constants/Gateway';
import {createEmailProvider} from '@app/api/email/EmailProviderFactory';
import {
	issueExtensionGiftCode,
	restoreExtensionGiftCode,
	reverseExtensionGiftCode,
} from '@app/api/extension/ExtensionGiftCodes';
import type {Extension} from '@app/api/extension/Extensions';
import {EXTENSION_DATA_MAX_BYTES, replaceBadgeSource, writeExtensionData} from '@app/api/extension/ExtensionUserData';
import {getInstanceProductName} from '@app/api/instance/ProductName';
import {Logger} from '@app/api/Logger';
import {getGatewayService, getSnowflakeService, getWorkerService} from '@app/api/middleware/ServiceRegistry';
import {
	getAdminRepository,
	getCacheService,
	getEmailService,
	getInstanceConfigRepository,
	getUserCacheService,
	getUserRepository,
} from '@app/api/middleware/ServiceSingletons';
import type {User} from '@app/api/models/User';
import {writePremiumSource} from '@app/api/premium/PremiumSources';
import {isPurchaseHeld} from '@app/api/premium/PurchaseHold';
import {applyAdultAgeRange, removeAgeRange} from '@app/api/user/AgeRange';
import {systemDmsHidden} from '@app/api/user/services/SystemDmMessage';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';
import {isProfileBadgeKey, type ProfileBadgeKey} from '@fluxer/constants/src/BadgeConstants';
import {PremiumFlags} from '@fluxer/constants/src/UserConstants';
import {z} from 'zod';

const Snowflake = z.string().regex(/^\d{1,20}$/);
const Instant = z.iso.datetime({offset: true});

const ExtensionEffectSchema = z.discriminatedUnion('type', [
	z.object({
		type: z.literal('user.age_assurance'),
		user_id: Snowflake,
		floor: z.literal('adult').nullable(),
		at: Instant.optional(),
	}),
	z.object({
		type: z.literal('user.premium_source'),
		user_id: Snowflake,
		source: z.string().regex(/^[a-z][a-z0-9_-]{0,31}$/),
		premium_type: z.union([z.literal(1), z.literal(2)]).nullable(),
		until: Instant.nullable(),
		billing_cycle: z.string().max(32).nullable(),
		will_cancel: z.boolean(),
		grace_ends_at: Instant.nullable(),
		provider: z.string().max(32).nullable(),
		since: Instant.nullable().optional(),
		ended_at: Instant.nullable().optional(),
	}),
	z.object({
		type: z.literal('user.badges'),
		user_id: Snowflake,
		source: z.string().regex(/^[a-z][a-z0-9_-]{0,31}$/),
		badges: z
			.array(
				z.object({
					badge_id: Snowflake,
					label: z.string().max(64).nullable(),
					number: z.number().int().nullable(),
					hidden: z.boolean(),
				}),
			)
			.max(16),
	}),
	z.object({
		type: z.literal('user.extension_data'),
		user_id: Snowflake,
		data: z.record(z.string(), z.unknown()).nullable(),
	}),
	z.object({
		type: z.literal('user.dispatch'),
		user_id: Snowflake,
		event: z.string().regex(/^[A-Z][A-Z0-9_]*$/),
		data: z.unknown(),
	}),
	z.object({
		type: z.literal('user.system_dm'),
		user_id: Snowflake,
		content: z.string().min(1).max(4000),
	}),
	z.object({
		type: z.literal('user.purchase_hold'),
		user_id: Snowflake,
		held: z.boolean(),
	}),
	z.object({
		type: z.literal('user.badge_visibility'),
		user_id: Snowflake,
		key: z.string().refine(isProfileBadgeKey),
		hidden: z.boolean(),
	}),
	z.object({
		type: z.literal('email.send'),
		user_id: Snowflake.nullable(),
		to: z.string().min(3).max(320).nullable(),
		template_key: z.string().regex(/^[a-z0-9_.:-]{1,64}$/),
		subject: z.string().min(1).max(998),
		html: z.string().nullable(),
		text: z.string(),
		attachments: z
			.array(
				z.object({
					filename: z.string().min(1).max(255),
					content_type: z.string().min(1).max(127),
					content_base64: z.string(),
				}),
			)
			.max(8),
		dedupe_key: z.string().min(1).max(200).nullable(),
	}),
	z.object({
		type: z.literal('gift_code.issue'),
		code: z.string().min(1).max(64),
		purchaser_id: Snowflake,
		duration_months: z.number().int().nonnegative(),
		link_only: z.boolean(),
		source: z.string().min(1).max(32),
	}),
	z.object({
		type: z.literal('gift_code.reverse'),
		code: z.string().min(1).max(64),
		reason: z.string().min(1).max(64),
	}),
	z.object({
		type: z.literal('gift_code.restore'),
		code: z.string().min(1).max(64),
	}),
	z.object({
		type: z.literal('admin_audit.record'),
		target_type: z.string().min(1).max(64),
		target_id: Snowflake,
		action: z.string().regex(/^[a-z0-9_]{1,64}$/),
		reason: z.string().max(512).nullable(),
		metadata: z.record(z.string(), z.string()),
	}),
	z.object({
		type: z.literal('admin_audit.redact'),
		log_id: Snowflake,
		target_id: Snowflake,
		drop_keys: z.array(z.string().min(1)).max(64),
	}),
]);

export type ExtensionEffect = z.infer<typeof ExtensionEffectSchema>;

export interface EffectScope {
	apiContext?: ApiContext;
	requestUser?: User;
	adminUserId?: UserID;
	auditLogReason?: string | null;
}

const EMAIL_DEDUPE_TTL_SECONDS = 30 * 24 * 60 * 60;

const toUserId = (value: string) => createUserID(BigInt(value));

async function applyAgeAssurance(
	scope: EffectScope,
	effect: Extract<ExtensionEffect, {type: 'user.age_assurance'}>,
): Promise<void> {
	const userId = toUserId(effect.user_id);
	if (scope.requestUser && scope.requestUser.id !== userId) {
		throw new Error('[hooks] effect targets a user other than the caller');
	}
	const apiContext = scope.apiContext ?? createApiContext();
	const user = scope.requestUser ?? (await getUserRepository().findUnique(userId));
	if (!user) return;
	if (effect.floor === null) {
		await removeAgeRange(apiContext, user);
		return;
	}
	await applyAdultAgeRange(apiContext, user, effect.at ? new Date(effect.at) : new Date());
}

async function dispatchUserUpdateFor(userId: UserID): Promise<void> {
	const user = await getUserRepository().findUnique(userId);
	if (user) await dispatchUserUpdate(getGatewayService(), user);
}

async function sendExtensionEmail(
	extension: Extension,
	effect: Extract<ExtensionEffect, {type: 'email.send'}>,
): Promise<void> {
	const user = effect.user_id ? await getUserRepository().findUnique(toUserId(effect.user_id)) : null;
	const to = effect.to ?? user?.email ?? null;
	if (!to) return;
	const dedupeKey = effect.dedupe_key ? `extension-email:${extension.name}:${effect.dedupe_key}` : null;
	const cache = getCacheService();
	if (dedupeKey && (await cache.exists(dedupeKey))) return;
	const config = await getInstanceConfigRepository().getEffectiveEmailConfig();
	const provider = createEmailProvider(config);
	if (!config.enabled || !provider) {
		Logger.info({extension: extension.name, template: effect.template_key}, '[hooks] email is off, not sending');
		return;
	}
	if (await getEmailService().isEmailBounced(to)) {
		Logger.warn({extension: extension.name, template: effect.template_key}, '[hooks] address bounced, not sending');
		return;
	}
	const result = await provider.sendEmail({
		to,
		templateKey: effect.template_key,
		from: {email: config.fromEmail, name: config.fromName.trim() || getInstanceProductName()},
		...(config.replyToEmail ? {replyTo: config.replyToEmail} : {}),
		subject: effect.subject,
		text: effect.text,
		...(effect.html ? {html: effect.html} : {}),
		...(effect.attachments.length > 0
			? {
					attachments: effect.attachments.map((attachment) => ({
						filename: attachment.filename,
						contentType: attachment.content_type,
						content: new Uint8Array(Buffer.from(attachment.content_base64, 'base64')),
					})),
				}
			: {}),
	});
	if (!result.ok) {
		if (result.scope === 'relay') throw new Error(`Email relay refused a hook email: ${result.replyCode}`);
		Logger.warn({extension: extension.name, replyCode: result.replyCode}, '[hooks] recipient refused an email');
		return;
	}
	if (dedupeKey) await cache.set(dedupeKey, true, EMAIL_DEDUPE_TTL_SECONDS);
}

async function setPurchaseHold(extension: Extension, userId: UserID, held: boolean): Promise<void> {
	const users = getUserRepository();
	const user = await users.findUnique(userId);
	if (!user) return;
	if (held === isPurchaseHeld(user)) return;
	const premiumFlags = held
		? user.premiumFlags | PremiumFlags.PURCHASE_HELD
		: user.premiumFlags & ~PremiumFlags.PURCHASE_HELD;
	const updated = await users.patchUpsert(userId, {premium_flags: premiumFlags}, user.toRow());
	getUserCacheService().setUserPartialResponseFromUserInBackground(updated);
	await dispatchUserUpdate(getGatewayService(), updated);
	await new AdminAuditService(getAdminRepository(), getSnowflakeService()).createAuditLog({
		adminUserId: SYSTEM_USER_ID,
		targetType: 'user',
		targetId: userId,
		action: held ? 'hold_purchases' : 'lift_purchase_hold',
		auditLogReason: null,
		metadata: new Map([['extension', extension.name]]),
	});
}

async function setBadgeVisibility(userId: UserID, key: ProfileBadgeKey, hidden: boolean): Promise<void> {
	const users = getUserRepository();
	const user = await users.findUnique(userId);
	if (!user || user.hiddenProfileBadges.has(key) === hidden) return;
	const next = new Set(user.hiddenProfileBadges);
	if (hidden) next.add(key);
	else next.delete(key);
	const updated = await users.patchUpsert(userId, {hidden_profile_badges: next.size > 0 ? next : null}, user.toRow());
	getUserCacheService().setUserPartialResponseFromUserInBackground(updated);
	await dispatchUserUpdate(getGatewayService(), updated);
}

async function applyEffect(extension: Extension, scope: EffectScope, effect: ExtensionEffect): Promise<void> {
	switch (effect.type) {
		case 'user.age_assurance':
			await applyAgeAssurance(scope, effect);
			return;
		case 'user.premium_source':
			await writePremiumSource({
				userId: toUserId(effect.user_id),
				source: effect.source,
				premiumType: effect.premium_type,
				until: effect.until ? new Date(effect.until) : null,
				billingCycle: effect.billing_cycle,
				willCancel: effect.will_cancel,
				graceEndsAt: effect.grace_ends_at ? new Date(effect.grace_ends_at) : null,
				provider: effect.provider,
				since: effect.since ? new Date(effect.since) : null,
				endedAt: effect.ended_at ? new Date(effect.ended_at) : null,
			});
			return;
		case 'user.badges':
			await replaceBadgeSource(
				toUserId(effect.user_id),
				effect.source,
				effect.badges.map((badge) => ({
					badgeId: BigInt(badge.badge_id),
					label: badge.label,
					number: badge.number,
					hidden: badge.hidden,
				})),
			);
			return;
		case 'user.extension_data': {
			if (effect.data && Buffer.byteLength(JSON.stringify(effect.data), 'utf8') > EXTENSION_DATA_MAX_BYTES) {
				throw new Error(`[hooks] user data of ${extension.name} is larger than ${EXTENSION_DATA_MAX_BYTES} bytes`);
			}
			const userId = toUserId(effect.user_id);
			await writeExtensionData(userId, extension.name, effect.data);
			await dispatchUserUpdateFor(userId);
			return;
		}
		case 'user.dispatch':
			if (!extension.dispatchEvents.has(effect.event)) {
				throw new Error(`[hooks] ${extension.name} may not send ${effect.event}`);
			}
			await getGatewayService().dispatchPresence({
				userId: toUserId(effect.user_id),
				event: effect.event as GatewayDispatchEvent,
				data: effect.data,
			});
			return;
		case 'user.system_dm':
			if (await systemDmsHidden()) return;
			await getWorkerService().addJob('sendSystemDm', {content: effect.content, user_ids: [effect.user_id]});
			return;
		case 'email.send':
			await sendExtensionEmail(extension, effect);
			return;
		case 'user.purchase_hold':
			await setPurchaseHold(extension, toUserId(effect.user_id), effect.held);
			return;
		case 'user.badge_visibility':
			await setBadgeVisibility(toUserId(effect.user_id), effect.key as ProfileBadgeKey, effect.hidden);
			return;
		case 'gift_code.issue':
			await issueExtensionGiftCode({
				code: effect.code,
				purchaserId: toUserId(effect.purchaser_id),
				durationMonths: effect.duration_months,
				linkOnly: effect.link_only,
				source: `${extension.name}:${effect.source}`,
			});
			return;
		case 'gift_code.reverse':
			await reverseExtensionGiftCode(effect.code, effect.reason);
			return;
		case 'gift_code.restore':
			await restoreExtensionGiftCode(effect.code);
			return;
		case 'admin_audit.record':
			await new AdminAuditService(getAdminRepository(), getSnowflakeService()).createAuditLog({
				adminUserId: scope.adminUserId ?? SYSTEM_USER_ID,
				targetType: effect.target_type,
				targetId: BigInt(effect.target_id),
				action: effect.action,
				auditLogReason: effect.reason ?? scope.auditLogReason ?? null,
				metadata: new Map([...Object.entries(effect.metadata), ['extension', extension.name]]),
			});
			return;
		case 'admin_audit.redact':
			await getAdminRepository().redactAuditLog(BigInt(effect.log_id), BigInt(effect.target_id), effect.drop_keys);
			return;
	}
}

export function parseExtensionEffects(extension: Extension, raw: unknown): Array<ExtensionEffect> {
	const parsed = z.array(ExtensionEffectSchema).safeParse(raw ?? []);
	if (!parsed.success) {
		throw new Error(`[hooks] ${extension.name} sent invalid effects: ${parsed.error.message}`);
	}
	for (const effect of parsed.data) {
		if (!extension.effects.has(effect.type)) {
			throw new Error(`[hooks] ${extension.name} may not ask for ${effect.type}`);
		}
	}
	return parsed.data;
}

export async function applyExtensionEffects(
	extension: Extension,
	effects: ReadonlyArray<ExtensionEffect>,
	scope: EffectScope = {},
): Promise<void> {
	for (const effect of effects) {
		await applyEffect(extension, scope, effect);
	}
}
