// SPDX-License-Identifier: AGPL-3.0-or-later

import {hashSupportMessage} from '@app/api/admin/support/SupportResourcesService';
import type {AdminAuditCoverageCase} from '@app/api/admin/tests/audit_coverage/AdminAuditCoverage';
import {createTestAccount} from '@app/api/auth/tests/AuthTestUtils';
import {createBuilder} from '@app/api/test/TestRequestBuilder';
import type {SupportResourcesResponse} from '@fluxer/schema/src/domains/admin/AdminSupportSchemas';

export const SupportResourcesAdminAuditCases: ReadonlyArray<AdminAuditCoverageCase> = [
	{
		method: 'GET',
		route: '/admin/users/:user_id/support-resources',
		async prepare({harness}) {
			const target = await createTestAccount(harness);
			return {
				request: {path: `/admin/users/${target.userId}/support-resources?topic=abuse&country=IE`},
				expected: {
					action: 'get_user_support_resources',
					targetType: 'user',
					targetId: target.userId,
					metadata: {topic: 'abuse', country: 'IE', country_source: 'staff', can_send: 'true'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/users/:user_id/support-resources',
		async prepare({harness, admin}) {
			const target = await createTestAccount(harness);
			const built = await createBuilder<SupportResourcesResponse>(harness, admin.token)
				.get(`/admin/users/${target.userId}/support-resources?country=IE`)
				.execute();
			return {
				request: {
					path: `/admin/users/${target.userId}/support-resources`,
					body: {
						topic: built.topic,
						reason: built.reason,
						country: built.country,
						language: built.language,
						helpline_ids: built.selected_helpline_ids,
						content: built.content,
					},
				},
				expected: {
					action: 'user.support_resources_sent',
					targetType: 'user',
					targetId: target.userId,
					metadata: {
						topic: 'suicide_self_harm',
						reason: 'check_in',
						country: 'IE',
						country_source: 'staff',
						language: built.language,
						helpline_ids: built.selected_helpline_ids.join(','),
						report_ids: '',
						content_length: built.content.length.toString(),
						content_sha256: hashSupportMessage(built.content),
						edited: 'false',
						resend_within_day: 'false',
					},
				},
			};
		},
	},
];
