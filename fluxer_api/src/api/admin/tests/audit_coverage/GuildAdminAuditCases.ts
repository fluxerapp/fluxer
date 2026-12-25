// SPDX-License-Identifier: AGPL-3.0-or-later

import {createTestCustomBadge} from '@app/api/admin/tests/AdminTestUtils';
import type {AdminAuditCoverageCase} from '@app/api/admin/tests/audit_coverage/AdminAuditCoverage';
import {createTestAccount, type TestAccount} from '@app/api/auth/tests/AuthTestUtils';
import {createChannelInvite} from '@app/api/guild/tests/GuildTestUtils';
import {createGuild} from '@app/api/message/tests/MessageTestUtils';
import type {ApiTestHarness} from '@app/api/test/ApiTestHarness';
import {createBuilder} from '@app/api/test/TestRequestBuilder';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {DeletionReasons} from '@fluxer/constants/src/Core';
import {expect} from 'vitest';

const MISSING_GUILD_ID = '900000000000000001';

async function addMember(
	harness: ApiTestHarness,
	admin: TestAccount,
	guildId: string,
	member: TestAccount,
): Promise<void> {
	await createBuilder(harness, admin.token)
		.put(`/admin/guilds/${guildId}/members/${member.userId}`)
		.body(null)
		.expect(200)
		.execute();
}

export const GuildAdminAuditCases: ReadonlyArray<AdminAuditCoverageCase> = [
	{
		method: 'GET',
		route: '/admin/guilds',
		search: 'enabled',
		async prepare({harness, admin}) {
			const name = `Audit Search Guild ${Date.now()}`;
			await createGuild(harness, admin.token, name);
			return {
				request: {path: `/admin/guilds?q=${encodeURIComponent(name)}&limit=10`},
				expected: {
					action: 'search_guilds',
					targetType: 'guild',
					targetId: '0',
					metadata: {
						has_query: 'true',
						limit: '10',
						offset: '0',
						result_count: '1',
						total: '1',
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/guilds/:guild_id/invite-pause',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Invite Pause Guild');
			return {
				request: {
					path: `/admin/guilds/${guild.id}/invite-pause`,
					body: {until: new Date(Date.now() + 3_600_000).toISOString()},
				},
				expected: {
					action: 'pause_guild_invites',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {status: 'applied', invites_paused_until: expect.any(String)},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/invites/:invite_code',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Invite Delete Guild');
			const invite = await createChannelInvite(harness, admin.token, guild.system_channel_id!);
			return {
				request: {path: `/admin/invites/${invite.code}`, expectStatus: 204},
				expected: {
					action: 'delete_invite',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {
						invite_code: invite.code,
						channel_id: guild.system_channel_id,
						inviter_id: admin.userId,
					},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/guilds/:guild_id',
		name: 'found',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Detail Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}`},
				expected: {
					action: 'get_guild',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {found: 'true'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/guilds/:guild_id',
		name: 'missing',
		async prepare() {
			return {
				request: {path: `/admin/guilds/${MISSING_GUILD_ID}`},
				expected: {
					action: 'get_guild',
					targetType: 'guild',
					targetId: MISSING_GUILD_ID,
					metadata: {found: 'false'},
				},
			};
		},
	},
	{
		method: 'PATCH',
		route: '/admin/guilds/:guild_id',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Patch Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}`, body: {name: 'Audit Patched Guild'}},
				expected: {
					action: 'update_name',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {old_name: 'Audit Patch Guild', new_name: 'Audit Patched Guild'},
				},
			};
		},
	},
	{
		method: 'PATCH',
		route: '/admin/guilds/:guild_id',
		name: 'empty body',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Empty Patch Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}`, body: {}},
				expected: {
					action: 'update_guild',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {},
				},
			};
		},
	},
	{
		method: 'PATCH',
		route: '/admin/guilds/:guild_id',
		name: 'badge_ids',
		async prepare({harness, admin}) {
			const badge = await createTestCustomBadge(harness, admin.token, 'guild');
			const guild = await createGuild(harness, admin.token, 'Audit Badge Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}`, body: {badge_ids: [badge.id]}},
				expected: {
					action: 'update_guild_badges',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {badge_ids: badge.id},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/guilds/:guild_id',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Deleted Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}`, body: {basis: {type: 'holder_request'}}},
				expected: {
					action: 'delete_guild',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {guild_id: guild.id, basis: 'holder_request'},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/guilds/:guild_id',
		name: 'enforcement',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Removed Guild');
			return {
				request: {
					path: `/admin/guilds/${guild.id}`,
					body: {
						basis: {
							type: 'enforcement',
							decision: {
								reason_code: DeletionReasons.SPAM,
								source: 'own_review',
								automation: 'none',
								statement: 'Coverage decision',
							},
						},
					},
				},
				expected: {
					action: 'delete_guild',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {
						guild_id: guild.id,
						basis: 'enforcement',
						decision_id: expect.any(String),
						reason_code: DeletionReasons.SPAM.toString(),
						kind: 'community_removal',
						notice_status: 'sent',
					},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/guilds/:guild_id/members',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Members Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}/members?limit=10&offset=5`},
				expected: {
					action: 'list_guild_members',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {limit: '10', offset: '5', result_count: '0', total: '1'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/guilds/:guild_id/fluxer-voice-readiness',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Readiness Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}/fluxer-voice-readiness`},
				expected: {
					action: 'get_guild_fluxer_voice_readiness',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {member_count: '1', bot_member_count: '0', bot_count_complete: 'true'},
				},
			};
		},
	},
	{
		method: 'PUT',
		route: '/admin/guilds/:guild_id/members/:user_id',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Force Add Guild');
			const target = await createTestAccount(harness);
			return {
				request: {path: `/admin/guilds/${guild.id}/members/${target.userId}`},
				expected: {
					action: 'force_add_to_guild',
					targetType: 'user',
					targetId: target.userId,
					metadata: {guild_id: guild.id},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/guilds/:guild_id/members/:user_id',
		async prepare({harness, admin}) {
			const owner = await createTestAccount(harness);
			const guild = await createGuild(harness, owner.token, 'Audit Kick Guild');
			const target = await createTestAccount(harness);
			await addMember(harness, admin, guild.id, target);
			return {
				request: {path: `/admin/guilds/${guild.id}/members/${target.userId}`, expectStatus: 204},
				expected: {
					action: 'kick_member',
					targetType: 'guild_member',
					targetId: target.userId,
					metadata: {guild_id: guild.id, user_id: target.userId, acl: 'guild:kick_member'},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/guilds/:guild_id/members/:user_id/profile-fields',
		async prepare({harness, admin}) {
			const owner = await createTestAccount(harness);
			const guild = await createGuild(harness, owner.token, 'Audit Clear Member Fields Guild');
			const target = await createTestAccount(harness);
			await addMember(harness, admin, guild.id, target);
			return {
				request: {
					path: `/admin/guilds/${guild.id}/members/${target.userId}/profile-fields`,
					body: {fields: ['nick', 'bio'], basis: {type: 'holder_request'}},
					expectStatus: 204,
				},
				expected: {
					action: 'clear_member_fields',
					targetType: 'guild_member',
					targetId: target.userId,
					metadata: {guild_id: guild.id, user_id: target.userId, fields: 'nick,bio', basis: 'holder_request'},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/guilds/:guild_id/members/:user_id/profile-fields',
		name: 'enforcement',
		async prepare({harness, admin}) {
			const owner = await createTestAccount(harness);
			const guild = await createGuild(harness, owner.token, 'Audit Clear Member Nick Guild');
			const target = await createTestAccount(harness);
			await addMember(harness, admin, guild.id, target);
			await createBuilder(harness, target.token)
				.patch(`/guilds/${guild.id}/members/@me`)
				.body({nick: 'Coverage nick'})
				.expect(200)
				.execute();
			return {
				request: {
					path: `/admin/guilds/${guild.id}/members/${target.userId}/profile-fields`,
					body: {
						fields: ['nick'],
						basis: {
							type: 'enforcement',
							decision: {
								reason_code: DeletionReasons.SPAM,
								source: 'own_review',
								automation: 'none',
								statement: 'Coverage decision',
							},
						},
					},
					expectStatus: 204,
				},
				expected: {
					action: 'clear_member_fields',
					targetType: 'guild_member',
					targetId: target.userId,
					metadata: {
						guild_id: guild.id,
						user_id: target.userId,
						fields: 'nick',
						basis: 'enforcement',
						decision_id: expect.any(String),
						reason_code: DeletionReasons.SPAM.toString(),
						kind: 'profile_reset',
						notice_status: 'sent',
					},
				},
			};
		},
	},
	{
		method: 'PUT',
		route: '/admin/guilds/:guild_id/bans/:user_id',
		async prepare({harness}) {
			const owner = await createTestAccount(harness);
			const guild = await createGuild(harness, owner.token, 'Audit Ban Guild');
			const target = await createTestAccount(harness);
			return {
				request: {path: `/admin/guilds/${guild.id}/bans/${target.userId}`, body: {}, expectStatus: 204},
				expected: {
					action: 'ban_member',
					targetType: 'guild_member',
					targetId: target.userId,
					metadata: {
						guild_id: guild.id,
						user_id: target.userId,
						delete_message_days: '0',
						acl: 'guild:ban_member',
					},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/guilds/:guild_id/bans/:user_id',
		async prepare({harness, admin}) {
			const owner = await createTestAccount(harness);
			const guild = await createGuild(harness, owner.token, 'Audit Unban Guild');
			const target = await createTestAccount(harness);
			await createBuilder(harness, admin.token)
				.put(`/admin/guilds/${guild.id}/bans/${target.userId}`)
				.body({})
				.expect(204)
				.execute();
			return {
				request: {path: `/admin/guilds/${guild.id}/bans/${target.userId}`, expectStatus: 204},
				expected: {
					action: 'unban_member',
					targetType: 'guild_member',
					targetId: target.userId,
					metadata: {guild_id: guild.id, user_id: target.userId, acl: 'guild:ban_member'},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/guilds/:guild_id/roles/:role_id/icon',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Role Icon Guild');
			const role = await createBuilder<{id: string}>(harness, admin.token)
				.post(`/guilds/${guild.id}/roles`)
				.body({name: 'Mods', unicode_emoji: '🛡️'})
				.expect(200)
				.execute();
			return {
				request: {path: `/admin/guilds/${guild.id}/roles/${role.id}/icon`, expectStatus: 204},
				expected: {
					action: 'clear_role_icon',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {role_id: role.id, unicode_emoji: '🛡️'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/guilds/:guild_id/emojis',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Emoji Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}/emojis`},
				expected: {
					action: 'list_guild_emojis',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {result_count: '0'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/guilds/:guild_id/stickers',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Sticker Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}/stickers`},
				expected: {
					action: 'list_guild_stickers',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {result_count: '0'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/guilds/:guild_id/audit-logs',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Log Guild');
			await createBuilder(harness, admin.token)
				.patch(`/guilds/${guild.id}`)
				.body({name: 'Audit Log Guild Renamed'})
				.expect(200)
				.execute();
			return {
				request: {
					path: `/admin/guilds/${guild.id}/audit-logs?limit=10&user_id=${admin.userId}&action_type=${AuditLogActionType.GUILD_UPDATE}`,
				},
				expected: {
					action: 'list_guild_audit_logs',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {
						limit: '10',
						filter_user_id: admin.userId,
						action_type: String(AuditLogActionType.GUILD_UPDATE),
						result_count: '1',
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/guilds/:guild_id/reloads',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Reload Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}/reloads`},
				expected: {
					action: 'reload_guild',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {guild_id: guild.id},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/guilds/:guild_id/shutdowns',
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Audit Shutdown Guild');
			return {
				request: {path: `/admin/guilds/${guild.id}/shutdowns`},
				expected: {
					action: 'shutdown_guild',
					targetType: 'guild',
					targetId: guild.id,
					metadata: {guild_id: guild.id},
				},
			};
		},
	},
];
