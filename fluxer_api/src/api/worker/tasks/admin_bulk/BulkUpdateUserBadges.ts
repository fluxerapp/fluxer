// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import {runAdminBulkJob} from '@app/api/worker/tasks/admin_bulk/AdminBulkJob';
import {createAdminBulkServices} from '@app/api/worker/tasks/admin_bulk/AdminBulkServices';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

interface BulkUpdateUserBadgesPayload {
	user_ids: Array<string>;
	add_badge_ids: Array<string>;
	remove_badge_ids: Array<string>;
	admin_user_id: string;
	audit_log_reason: string | null;
}

const PROGRESS_EVERY = 25;

const handler: WorkerTaskHandler = async (rawPayload, helpers) => {
	const payload: BulkUpdateUserBadgesPayload = {
		user_ids: rawPayload.user_ids as Array<string>,
		add_badge_ids: rawPayload.add_badge_ids as Array<string>,
		remove_badge_ids: rawPayload.remove_badge_ids as Array<string>,
		admin_user_id: rawPayload.admin_user_id as string,
		audit_log_reason: (rawPayload.audit_log_reason as string | null) ?? null,
	};
	const deps = getWorkerDependencies();
	const {auditService, badgeService} = createAdminBulkServices(deps);
	const adminUserId = createUserID(BigInt(payload.admin_user_id));
	const addBadgeIds = payload.add_badge_ids.map((badgeId) => BigInt(badgeId));
	const removeBadgeIds = payload.remove_badge_ids.map((badgeId) => BigInt(badgeId));
	const total = payload.user_ids.length;
	await helpers.setContextLink(`/users?ids=${payload.user_ids.slice(0, 50).join(',')}`);
	await helpers.reportProgress(0, total, `Updating badges on ${total} users`);
	return await runAdminBulkJob({
		helpers,
		ids: payload.user_ids,
		progressEvery: PROGRESS_EVERY,
		apply: async (id) => {
			const userId = createUserID(BigInt(id));
			const badgeIds = await badgeService.changeUserBadges({userId, addBadgeIds, removeBadgeIds});
			await auditService.createAuditLog({
				adminUserId,
				targetType: 'user',
				targetId: userId,
				action: 'update_user_badges',
				auditLogReason: payload.audit_log_reason,
				metadata: new Map([['badge_ids', [...badgeIds].join(',')]]),
			});
		},
		summary: {
			auditService,
			adminUserId,
			action: 'bulk_update_user_badges',
			auditLogReason: payload.audit_log_reason,
			metadata: (
				[
					['user_count', total.toString()],
					['add_badge_ids', payload.add_badge_ids.join(',')],
					['remove_badge_ids', payload.remove_badge_ids.join(',')],
				] as Array<[string, string]>
			).filter(([, value]) => value.length > 0),
		},
	});
};

export default handler;
