// SPDX-License-Identifier: AGPL-3.0-or-later

import {applyExtensionEffects, parseExtensionEffects} from '@app/api/extension/ExtensionEffects';
import {type Extension, extensionsWithLifecycle, requestExtension} from '@app/api/extension/Extensions';
import type {BillingDocumentAttachment, BillingTotals} from '@pkgs/email/src/IEmailService';
import {z} from 'zod';

const DocumentFileSchema = z.object({
	filename: z.string().min(1).max(200),
	content_type: z.string().min(1).max(100),
	content_base64: z.string(),
});

const DocumentTotalsSchema = z.object({
	total_minor: z.number().int(),
	paid_minor: z.number().int(),
	currency: z.string().min(3).max(8),
	tax: z.object({amount_minor: z.number().int(), behavior: z.enum(['inclusive', 'exclusive'])}).nullable(),
	reverse_charge: z.boolean(),
});

const DocumentSchema = z.object({
	number: z.string().min(1).max(64),
	issued_at: z.iso.datetime({offset: true}),
	original_number: z.string().max(64).nullable().default(null),
	business: z.boolean().default(false),
	paid_at: z.iso.datetime({offset: true}).nullable().default(null),
	totals: DocumentTotalsSchema.nullable().default(null),
	file: DocumentFileSchema.nullable().default(null),
});

const DocumentReplySchema = z.object({document: DocumentSchema.nullable(), effects: z.unknown().optional()});

const EmailedReplySchema = z.object({ok: z.literal(true)});

interface BillingDocumentContext {
	userId: bigint | null;
	locale: string | null;
	email?: string | null;
}

interface IssuedBillingDocument {
	number: string;
	issuedAt: Date;
	originalNumber: string | null;
	business: boolean;
	paidAt: Date | null;
	totals: BillingTotals | null;
	attachment: BillingDocumentAttachment | null;
}

export interface BillingDocumentIssuer {
	issue(source: string, context: BillingDocumentContext): Promise<IssuedBillingDocument | null>;
	find(source: string): Promise<IssuedBillingDocument | null>;
	markEmailed(source: string): Promise<void>;
}

function toDocument(raw: z.infer<typeof DocumentSchema>): IssuedBillingDocument {
	const issuedAt = new Date(raw.issued_at);
	return {
		number: raw.number,
		issuedAt,
		originalNumber: raw.original_number,
		business: raw.business,
		paidAt: raw.paid_at ? new Date(raw.paid_at) : null,
		totals: raw.totals
			? {
					totalMinor: raw.totals.total_minor,
					paidMinor: raw.totals.paid_minor,
					currency: raw.totals.currency,
					tax: raw.totals.tax ? {amountMinor: raw.totals.tax.amount_minor, behavior: raw.totals.tax.behavior} : null,
					reverseCharge: raw.totals.reverse_charge,
				}
			: null,
		attachment: raw.file
			? {
					number: raw.number,
					issuedAt,
					pdf: {
						filename: raw.file.filename,
						content: new Uint8Array(Buffer.from(raw.file.content_base64, 'base64')),
						contentType: raw.file.content_type,
					},
				}
			: null,
	};
}

class ExtensionBillingDocumentIssuer implements BillingDocumentIssuer {
	constructor(private readonly extension: Extension) {}

	private async request(
		action: 'issue' | 'find',
		source: string,
		context: BillingDocumentContext | null,
	): Promise<IssuedBillingDocument | null> {
		const reply = DocumentReplySchema.parse(
			await requestExtension(this.extension, {
				v: 1,
				op: 'billing.document',
				action,
				source,
				user_id: context?.userId != null ? context.userId.toString() : null,
				locale: context?.locale ?? null,
				email: context?.email ?? null,
			}),
		);
		await applyExtensionEffects(this.extension, parseExtensionEffects(this.extension, reply.effects));
		return reply.document ? toDocument(reply.document) : null;
	}

	issue(source: string, context: BillingDocumentContext): Promise<IssuedBillingDocument | null> {
		return this.request('issue', source, context);
	}

	find(source: string): Promise<IssuedBillingDocument | null> {
		return this.request('find', source, null);
	}

	async markEmailed(source: string): Promise<void> {
		EmailedReplySchema.parse(
			await requestExtension(this.extension, {v: 1, op: 'billing.document', action: 'emailed', source}),
		);
	}
}

export function getBillingDocumentIssuer(): BillingDocumentIssuer | null {
	const extension = extensionsWithLifecycle('billing.document')[0];
	return extension ? new ExtensionBillingDocumentIssuer(extension) : null;
}
