// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead, recordAdminWrite} from '@app/api/admin/AdminAuditRecorder';
import type {PaymentDisputeReviewRow} from '@app/api/database/types/PaymentDisputeTypes';
import {enforcementActor} from '@app/api/enforcement/EnforcementActor';
import {requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {getPaymentDisputeRepository, getUserRepository} from '@app/api/middleware/ServiceSingletons';
import {
	getClosuresAwaited,
	getPaymentDisputeWarningDeadline,
} from '@app/api/payment_disputes/PaymentDisputeEnforcement';
import {
	getPaymentDisputeReviewBlockers,
	isPaymentDisputeOpen,
	listPaymentDisputeReviews,
} from '@app/api/payment_disputes/PaymentDisputeReviews';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {
	AdminPaymentDisputeDecisionRequest,
	AdminPaymentDisputeIdParam,
	AdminPaymentDisputeReversalRequest,
	AdminPaymentDisputeReviewListResponse,
	AdminPaymentDisputeReviewResponse,
} from '@fluxer/schema/src/domains/admin/AdminPaymentDisputeSchemas';

const TAG = 'Admin';

function mapReview(
	review: PaymentDisputeReviewRow,
	now: Date,
	awaitedDecisionId: bigint | null,
): AdminPaymentDisputeReviewResponse {
	const blockers = getPaymentDisputeReviewBlockers(review);
	const unreviewed = review.status === 'open' && isPaymentDisputeOpen(review);
	const warningDeadline =
		review.warning_deadline ?? (unreviewed ? getPaymentDisputeWarningDeadline(review.evidence_due_by, now) : null);
	return {
		dispute_id: review.dispute_id,
		product: review.product,
		order_id: review.order_id,
		invoice_number: review.invoice_number ?? null,
		purchaser_id: review.purchaser_id.toString(),
		is_gift: review.is_gift,
		reason: review.reason,
		amount_minor: review.amount_minor,
		currency: review.currency,
		evidence_submitted: review.evidence_submitted,
		evidence_due_by: review.evidence_due_by?.toISOString() ?? null,
		disputed_at: review.disputed_at?.toISOString() ?? null,
		closed_at: review.closed_at?.toISOString() ?? null,
		outcome: review.outcome ?? null,
		purchased_at: review.purchased_at?.toISOString() ?? null,
		perks_started_at: review.perks_started_at?.toISOString() ?? null,
		withdrawal_ends_at: review.withdrawal_ends_at?.toISOString() ?? null,
		withdrawn_at: review.withdrawn_at?.toISOString() ?? null,
		refunded_at: review.refunded_at?.toISOString() ?? null,
		perks_removed_at: review.perks_removed_at?.toISOString() ?? null,
		status: review.status,
		blockers,
		warnable: unreviewed && blockers.length === 0 && warningDeadline !== null,
		warning_deadline: warningDeadline?.toISOString() ?? null,
		warning_email_sent_at: review.warning_email_sent_at?.toISOString() ?? null,
		warning_dm_sent_at: review.warning_dm_sent_at?.toISOString() ?? null,
		warned_at: review.warned_at?.toISOString() ?? null,
		enforcement_decision_id: review.enforcement_decision_id?.toString() ?? null,
		awaited_decision_id: awaitedDecisionId?.toString() ?? null,
		decided_at: review.decided_at?.toISOString() ?? null,
		decided_by: review.decided_by?.toString() ?? null,
		decision_note: review.decision_note ?? null,
		reversed_at: review.reversed_at?.toISOString() ?? null,
		reversed_by: review.reversed_by?.toString() ?? null,
		reversal_note: review.reversal_note ?? null,
		dispute_purchase_at: review.dispute_purchase_at?.toISOString() ?? null,
	};
}

export function PaymentDisputeAdminController(app: HonoApp) {
	app.get(
		'/admin/payment-dispute-reviews',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.USER_LOOKUP),
		OpenAPI({
			operationId: 'list_admin_payment_dispute_reviews',
			summary: 'List payment dispute reviews',
			responseSchema: AdminPaymentDisputeReviewListResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: TAG,
			description:
				'Lists Operator Pass and Plutonium payment dispute reviews, newest first. Requires the USER_LOOKUP permission.',
		}),
		async (ctx) => {
			const reviews = await listPaymentDisputeReviews(getPaymentDisputeRepository());
			await recordAdminRead(ctx, {
				targetType: 'payment_dispute_review',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_PAYMENT_DISPUTE_REVIEWS,
				metadata: {result_count: reviews.length},
			});
			const now = new Date();
			const awaited = await getClosuresAwaited(getUserRepository(), reviews);
			return ctx.json({
				reviews: reviews.map((review) => mapReview(review, now, awaited.get(review.dispute_id) ?? null)),
			});
		},
	);
	app.post(
		'/admin/payment-dispute-reviews/:dispute_id/decision',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_DELETE),
		Validator('param', AdminPaymentDisputeIdParam),
		Validator('json', AdminPaymentDisputeDecisionRequest),
		OpenAPI({
			operationId: 'decide_admin_payment_dispute_review',
			summary: 'Decide payment dispute review',
			responseSchema: AdminPaymentDisputeReviewResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: TAG,
			description: 'Records whether an open payment dispute is justified. Requires the USER_DELETE permission.',
		}),
		async (ctx) => {
			const {dispute_id: disputeId} = ctx.req.valid('param');
			const body = ctx.req.valid('json');
			const {review, emailSent, dmSent} = await ctx.get('adminService').paymentDisputeEnforcement.decide({
				disputeId,
				decision: body.decision,
				note: body.note,
				adminUserId: ctx.get('adminUserId'),
			});
			await recordAdminWrite(ctx, {
				targetType: 'user',
				targetId: review.purchaser_id,
				action: 'decide_payment_dispute_review',
				metadata: {
					dispute_id: disputeId,
					product: review.product,
					decision: body.decision,
					status: review.status,
					warning_deadline: review.warning_deadline?.toISOString() ?? undefined,
					warning_email_sent: emailSent,
					warning_dm_sent: dmSent,
				},
			});
			return ctx.json(mapReview(review, new Date(), null));
		},
	);
	app.post(
		'/admin/payment-dispute-reviews/:dispute_id/reversal',
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.USER_DELETE),
		Validator('param', AdminPaymentDisputeIdParam),
		Validator('json', AdminPaymentDisputeReversalRequest),
		OpenAPI({
			operationId: 'reverse_admin_payment_dispute_review',
			summary: 'Reverse payment dispute decision',
			responseSchema: AdminPaymentDisputeReviewResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: TAG,
			description:
				'Reverses an unjustified finding on a payment dispute after an appeal. Requires the USER_DELETE permission.',
		}),
		async (ctx) => {
			const {dispute_id: disputeId} = ctx.req.valid('param');
			const {note} = ctx.req.valid('json');
			const {review, decisionEnded} = await ctx.get('adminService').paymentDisputeEnforcement.reverse({
				disputeId,
				note,
				actor: enforcementActor(ctx),
			});
			await recordAdminWrite(ctx, {
				targetType: 'user',
				targetId: review.purchaser_id,
				action: 'reverse_payment_dispute_review',
				metadata: {
					dispute_id: disputeId,
					product: review.product,
					enforcement_decision_id: review.enforcement_decision_id?.toString() ?? undefined,
					decision_ended: decisionEnded,
				},
			});
			return ctx.json(mapReview(review, new Date(), null));
		},
	);
}
