// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {applyExtensionEffects, parseExtensionEffects} from '@app/api/extension/ExtensionEffects';
import {type Extension, extensionsWithLifecycle, requestExtension} from '@app/api/extension/Extensions';
import {Logger} from '@app/api/Logger';
import {getCacheService} from '@app/api/middleware/ServiceSingletons';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import {
	BillingDocumentResponse,
	PremiumStoreSubscriptionState,
	SelfServeRefundEligibilityResponse,
} from '@fluxer/schema/src/domains/premium/PremiumSchemas';
import {ms} from 'itty-time';
import {z} from 'zod';

const ExportFilePath = z
	.string()
	.max(200)
	.regex(/^[a-z][a-z0-9_-]*(\/[A-Za-z0-9_][A-Za-z0-9_.-]*)+$/)
	.refine((path) => !path.includes('..'));

const ExportReplySchema = z.object({
	sections: z.record(z.string().regex(/^[a-z][a-z0-9_]*$/), z.unknown()),
	files: z
		.array(z.object({path: ExportFilePath, content_base64: z.string()}))
		.max(1000)
		.default([]),
	effects: z.unknown().optional(),
});

export interface ExtensionExportFile {
	path: string;
	content: Buffer;
}

const DeleteReplySchema = z.object({ok: z.literal(true), effects: z.unknown().optional()});

const RetentionReplySchema = z.object({keep: z.boolean()});

const OwnerReplySchema = z.object({owned: z.boolean()});

const PremiumStateReplySchema = z.object({
	section: z.record(z.string(), z.unknown()).nullable(),
	subscription: PremiumStoreSubscriptionState.nullable().optional(),
	refund_eligibility: SelfServeRefundEligibilityResponse.nullable().optional(),
	documents: z.array(BillingDocumentResponse).max(100).optional(),
});

export interface ExtensionPremiumState {
	sections: Record<string, Record<string, unknown>> | undefined;
	subscription: PremiumStoreSubscriptionState | null;
	refundEligibility: SelfServeRefundEligibilityResponse | null;
	documents: Array<BillingDocumentResponse>;
}

const CheckoutReplySchema = z.object({
	price_id: z.string().min(1).optional(),
	metadata: z.record(z.string().regex(/^[a-z0-9_]{1,40}$/), z.string().max(500)).optional(),
	terms_acceptance: z.string().min(1).max(1200).optional(),
	notices: z.boolean().optional(),
});

export type ExtensionCheckoutAnswer = z.infer<typeof CheckoutReplySchema>;

export const EXTENSION_WAIT_DELAYS_MS = [
	ms('1 minute'),
	ms('5 minutes'),
	ms('15 minutes'),
	ms('1 hour'),
	ms('3 hours'),
	ms('6 hours'),
	ms('12 hours'),
	ms('1 day'),
	ms('1 day'),
	ms('1 day'),
];

const PREMIUM_STATE_CACHE_SECONDS = 7 * 24 * 60 * 60;

async function applyReplyEffects(extension: Extension, raw: unknown): Promise<void> {
	await applyExtensionEffects(extension, parseExtensionEffects(extension, raw));
}

export async function collectExtensionExport(
	userId: UserID,
): Promise<{sections: Record<string, unknown>; files: Array<ExtensionExportFile>}> {
	const sections: Record<string, unknown> = {};
	const files: Array<ExtensionExportFile> = [];
	for (const extension of extensionsWithLifecycle('user.export')) {
		const reply = ExportReplySchema.parse(
			await requestExtension(extension, {v: 1, op: 'user.export', user_id: userId.toString()}),
		);
		await applyReplyEffects(extension, reply.effects);
		Object.assign(sections, reply.sections);
		for (const file of reply.files) {
			files.push({path: file.path, content: Buffer.from(file.content_base64, 'base64')});
		}
	}
	return {sections, files};
}

export async function deleteExtensionUserData(userId: UserID): Promise<void> {
	for (const extension of extensionsWithLifecycle('user.delete')) {
		const reply = DeleteReplySchema.parse(
			await requestExtension(extension, {v: 1, op: 'user.delete', user_id: userId.toString()}),
		);
		await applyReplyEffects(extension, reply.effects);
	}
}

export async function extensionsKeepUser(userId: UserID): Promise<boolean> {
	for (const extension of extensionsWithLifecycle('user.retention')) {
		try {
			const reply = RetentionReplySchema.parse(
				await requestExtension(extension, {v: 1, op: 'user.retention', user_id: userId.toString()}),
			);
			if (reply.keep) return true;
		} catch (error) {
			Logger.warn({error, extension: extension.name}, '[hooks] retention check failed, keeping the account');
			return true;
		}
	}
	return false;
}

export async function extensionOwnsBillingCustomer(ids: {
	customerId: string | null;
	subscriptionId: string | null;
}): Promise<boolean> {
	if (!ids.customerId && !ids.subscriptionId) return false;
	for (const extension of extensionsWithLifecycle('billing.owner')) {
		const reply = OwnerReplySchema.parse(
			await requestExtension(extension, {
				v: 1,
				op: 'billing.owner',
				customer_id: ids.customerId,
				subscription_id: ids.subscriptionId,
			}),
		);
		if (reply.owned) return true;
	}
	return false;
}

async function premiumStateReply(
	extension: Extension,
	userId: UserID,
): Promise<z.infer<typeof PremiumStateReplySchema>> {
	const cacheKey = `extension:premium-state:${extension.name}:${userId.toString()}`;
	const cache = getCacheService();
	try {
		const reply = PremiumStateReplySchema.parse(
			await requestExtension(extension, {v: 1, op: 'premium.state', user_id: userId.toString()}),
		);
		await cache.set(cacheKey, reply, PREMIUM_STATE_CACHE_SECONDS).catch(() => undefined);
		return reply;
	} catch (error) {
		const remembered = PremiumStateReplySchema.safeParse(await cache.get(cacheKey).catch(() => null));
		if (remembered.success) {
			Logger.warn({error, extension: extension.name}, '[hooks] premium state from the last answer');
			return remembered.data;
		}
		throw error;
	}
}

export async function collectExtensionPremiumState(userId: UserID): Promise<ExtensionPremiumState> {
	const state: ExtensionPremiumState = {
		sections: undefined,
		subscription: null,
		refundEligibility: null,
		documents: [],
	};
	const extensions = extensionsWithLifecycle('premium.state');
	if (extensions.length === 0) return state;
	const sections: Record<string, Record<string, unknown>> = {};
	state.sections = sections;
	await Promise.all(
		extensions.map(async (extension) => {
			try {
				const reply = await premiumStateReply(extension, userId);
				if (reply.section) sections[extension.name] = reply.section;
				if (reply.documents) state.documents.push(...reply.documents);
				const subscription = reply.subscription ?? null;
				if (subscription && (!state.subscription || subscription.expires_at > state.subscription.expires_at)) {
					state.subscription = subscription;
				}
				if (reply.refund_eligibility) state.refundEligibility = reply.refund_eligibility;
			} catch (error) {
				Logger.warn({error, extension: extension.name}, '[hooks] premium state section left out');
			}
		}),
	);
	state.documents.sort((left, right) => Date.parse(right.issued_at) - Date.parse(left.issued_at));
	return state;
}

export async function askExtensionsAboutCheckout(request: {
	userId: UserID;
	productSlot: string;
	currency: string;
	country: string | null;
	buyerCountry: string | null;
	platform: string | null;
	distribution: string | null;
	gift: boolean;
	renews: boolean;
	business: boolean;
	taxId: string | null;
	consentAccepted: boolean;
	termsConsentRequired: boolean;
	termsUrl: string;
	locale: string | null;
}): Promise<ExtensionCheckoutAnswer> {
	const answer: ExtensionCheckoutAnswer = {};
	for (const extension of extensionsWithLifecycle('billing.checkout')) {
		const reply = CheckoutReplySchema.safeParse(
			await requestExtension(extension, {
				v: 1,
				op: 'billing.checkout',
				user: {id: request.userId.toString()},
				product_slot: request.productSlot,
				currency: request.currency,
				country: request.country,
				buyer_country: request.buyerCountry,
				client: {platform: request.platform, distribution: request.distribution},
				gift: request.gift,
				renews: request.renews,
				business: request.business,
				tax_id: request.taxId,
				consent_accepted: request.consentAccepted,
				terms_consent_required: request.termsConsentRequired,
				terms_url: request.termsUrl,
				locale: request.locale,
			}),
		);
		if (!reply.success) {
			Logger.warn({extension: extension.name}, '[hooks] invalid checkout reply');
			throw new ServiceUnavailableError();
		}
		if (reply.data.price_id) answer.price_id = reply.data.price_id;
		if (reply.data.metadata) answer.metadata = {...answer.metadata, ...reply.data.metadata};
		if (reply.data.terms_acceptance) answer.terms_acceptance = reply.data.terms_acceptance;
		if (reply.data.notices === false) answer.notices = false;
	}
	return answer;
}
