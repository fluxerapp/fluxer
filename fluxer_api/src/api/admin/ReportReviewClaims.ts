// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ReportReviewClaimResponse} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const REVIEW_CLAIM_TTL_SECONDS = 10 * 60;

type ReviewClaimStore = Pick<IKVProvider, 'setnx' | 'setex' | 'get' | 'mget' | 'del'>;

function reviewClaimKey(reportId: string): string {
	return `admin:report_review_claim:${reportId}`;
}

function parseReviewClaim(value: string | null): ReportReviewClaimResponse | null {
	if (!value) return null;
	try {
		const claim = JSON.parse(value) as ReportReviewClaimResponse;
		return Date.parse(claim.expires_at) > Date.now() ? claim : null;
	} catch {
		return null;
	}
}

function freshClaim(adminUserId: string, adminTag: string, claimedAt: string): ReportReviewClaimResponse {
	return {
		admin_user_id: adminUserId,
		admin_tag: adminTag,
		claimed_at: claimedAt,
		expires_at: new Date(Date.now() + REVIEW_CLAIM_TTL_SECONDS * 1000).toISOString(),
	};
}

export async function claimReportReview(
	kv: ReviewClaimStore,
	reportId: string,
	admin: {id: string; tag: string},
): Promise<ReportReviewClaimResponse> {
	const key = reviewClaimKey(reportId);
	const claim = freshClaim(admin.id, admin.tag, new Date().toISOString());
	if (await kv.setnx(key, JSON.stringify(claim), REVIEW_CLAIM_TTL_SECONDS)) {
		return claim;
	}
	const held = parseReviewClaim(await kv.get(key));
	if (held && held.admin_user_id !== admin.id) {
		return held;
	}
	const renewed = freshClaim(admin.id, admin.tag, held?.claimed_at ?? claim.claimed_at);
	await kv.setex(key, REVIEW_CLAIM_TTL_SECONDS, JSON.stringify(renewed));
	return renewed;
}

export async function releaseReportReview(kv: ReviewClaimStore, reportId: string, adminUserId: string): Promise<void> {
	const key = reviewClaimKey(reportId);
	const held = parseReviewClaim(await kv.get(key));
	if (held?.admin_user_id === adminUserId) {
		await kv.del(key);
	}
}

export async function clearReportReview(kv: ReviewClaimStore, reportId: string): Promise<void> {
	await kv.del(reviewClaimKey(reportId));
}

export async function readReportReviewClaims(
	kv: ReviewClaimStore,
	reportIds: Array<string>,
): Promise<Map<string, ReportReviewClaimResponse>> {
	if (reportIds.length === 0) return new Map();
	const values = await kv.mget(...reportIds.map(reviewClaimKey));
	const claims = new Map<string, ReportReviewClaimResponse>();
	reportIds.forEach((reportId, index) => {
		const claim = parseReviewClaim(values[index] ?? null);
		if (claim) claims.set(reportId, claim);
	});
	return claims;
}
