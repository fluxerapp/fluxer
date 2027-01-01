// SPDX-License-Identifier: AGPL-3.0-or-later

import {createTestAccount, type TestAccount} from '@app/api/auth/tests/AuthTestUtils';
import {
	acceptInvite,
	addMemberRole,
	createChannelInvite,
	createGuild,
	createRole,
	getChannel,
	getMember,
	updateRole,
} from '@app/api/channel/tests/ChannelTestUtils';
import {updateRolePositions} from '@app/api/guild/tests/GuildTestUtils';
import {type ApiTestHarness, createApiTestHarness} from '@app/api/test/ApiTestHarness';
import {HTTP_STATUS} from '@app/api/test/TestConstants';
import {createBuilder} from '@app/api/test/TestRequestBuilder';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {GuildResponse} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';
import type {GuildInviteMetadataResponse} from '@fluxer/schema/src/domains/invite/InviteSchemas';
import {afterAll, beforeAll, beforeEach, describe, expect, test} from 'vitest';

describe('Invite roles', () => {
	let harness: ApiTestHarness;
	let owner: TestAccount;
	let guild: GuildResponse;
	let channelId: string;

	beforeAll(async () => {
		harness = await createApiTestHarness();
	});
	beforeEach(async () => {
		await harness.reset();
		owner = await createTestAccount(harness);
		guild = await createGuild(harness, owner.token, 'Invite Roles Guild');
		channelId = (await getChannel(harness, owner.token, guild.system_channel_id!)).id;
	});
	afterAll(async () => {
		await harness?.shutdown();
	});

	function postInvite(token: string, body: Record<string, unknown>, status: number = HTTP_STATUS.OK) {
		return createBuilder<GuildInviteMetadataResponse>(harness, token)
			.post(`/channels/${channelId}/invites`)
			.body(body)
			.expect(status)
			.execute();
	}

	async function makeRoleManager(): Promise<{
		manager: TestAccount;
		managerRoleId: string;
	}> {
		const manager = await createTestAccount(harness);
		const joinInvite = await createChannelInvite(harness, owner.token, channelId);
		await acceptInvite(harness, manager.token, joinInvite.code);
		const managerRole = await createRole(harness, owner.token, guild.id, {
			name: 'Manager',
			permissions: (Permissions.MANAGE_ROLES | Permissions.CREATE_INSTANT_INVITE).toString(),
		});
		await addMemberRole(harness, owner.token, guild.id, manager.userId, managerRole.id);
		return {manager, managerRoleId: managerRole.id};
	}

	test('owner creates an invite with roles and the joiner receives them', async () => {
		const roleA = await createRole(harness, owner.token, guild.id, {name: 'A'});
		const roleB = await createRole(harness, owner.token, guild.id, {name: 'B'});
		const invite = await postInvite(owner.token, {role_ids: [roleA.id, roleB.id, roleA.id]});
		expect([...invite.role_ids].sort()).toEqual([roleA.id, roleB.id].sort());

		const joiner = await createTestAccount(harness);
		await acceptInvite(harness, joiner.token, invite.code);
		const member = await getMember(harness, owner.token, guild.id, joiner.userId);
		expect(member.roles).toEqual(expect.arrayContaining([roleA.id, roleB.id]));
	});

	test('invite without roles returns an empty role_ids list', async () => {
		const invite = await postInvite(owner.token, {});
		expect(invite.role_ids).toEqual([]);
	});

	test('temporary invites cannot carry roles', async () => {
		const role = await createRole(harness, owner.token, guild.id, {name: 'A'});
		await postInvite(owner.token, {temporary: true, role_ids: [role.id]}, HTTP_STATUS.BAD_REQUEST);
		const invite = await postInvite(owner.token, {temporary: true});
		expect(invite.temporary).toBe(true);
		expect(invite.role_ids).toEqual([]);
	});

	test('public invite preview does not expose role_ids', async () => {
		const role = await createRole(harness, owner.token, guild.id, {name: 'Secret'});
		const invite = await postInvite(owner.token, {role_ids: [role.id]});
		const joiner = await createTestAccount(harness);
		const preview = await createBuilder<Record<string, unknown>>(harness, joiner.token)
			.get(`/invites/${invite.code}`)
			.execute();
		expect(preview).not.toHaveProperty('role_ids');
	});

	test('member without MANAGE_ROLES cannot attach roles', async () => {
		const role = await createRole(harness, owner.token, guild.id, {name: 'A'});
		const member = await createTestAccount(harness);
		const joinInvite = await createChannelInvite(harness, owner.token, channelId);
		await acceptInvite(harness, member.token, joinInvite.code);
		await postInvite(member.token, {role_ids: [role.id]}, HTTP_STATUS.FORBIDDEN);
		await postInvite(member.token, {}, HTTP_STATUS.OK);
	});

	test('MANAGE_ROLES member is limited by role hierarchy', async () => {
		const {manager, managerRoleId} = await makeRoleManager();
		const lowRole = await createRole(harness, owner.token, guild.id, {name: 'Low'});
		const highRole = await createRole(harness, owner.token, guild.id, {name: 'High'});
		await updateRolePositions(harness, owner.token, guild.id, [
			{id: highRole.id, position: 9},
			{id: managerRoleId, position: 5},
			{id: lowRole.id, position: 1},
		]);
		await postInvite(manager.token, {role_ids: [highRole.id]}, HTTP_STATUS.FORBIDDEN);
		await postInvite(manager.token, {role_ids: [managerRoleId]}, HTTP_STATUS.FORBIDDEN);
		const invite = await postInvite(manager.token, {role_ids: [lowRole.id]});
		expect(invite.role_ids).toEqual([lowRole.id]);
	});

	test('rejects @everyone, foreign-guild and unknown roles', async () => {
		const otherGuild = await createGuild(harness, owner.token, 'Other Guild');
		const foreignRole = await createRole(harness, owner.token, otherGuild.id, {name: 'Foreign'});
		await postInvite(owner.token, {role_ids: [guild.id]}, HTTP_STATUS.BAD_REQUEST);
		await postInvite(owner.token, {role_ids: [foreignRole.id]}, HTTP_STATUS.BAD_REQUEST);
		await postInvite(owner.token, {role_ids: ['123456789012345678']}, HTTP_STATUS.BAD_REQUEST);
	});

	test('rejects more than the maximum number of roles', async () => {
		const ids = Array.from({length: 11}, (_, i) => (100000000000000000n + BigInt(i)).toString());
		await postInvite(owner.token, {role_ids: ids}, HTTP_STATUS.BAD_REQUEST);
	});

	test('deleted role is skipped on join while other roles are kept', async () => {
		const keep = await createRole(harness, owner.token, guild.id, {name: 'Keep'});
		const doomed = await createRole(harness, owner.token, guild.id, {name: 'Doomed'});
		const invite = await postInvite(owner.token, {role_ids: [keep.id, doomed.id]});
		await createBuilder(harness, owner.token)
			.delete(`/guilds/${guild.id}/roles/${doomed.id}`)
			.expect(HTTP_STATUS.NO_CONTENT)
			.execute();
		const joiner = await createTestAccount(harness);
		await acceptInvite(harness, joiner.token, invite.code);
		const member = await getMember(harness, owner.token, guild.id, joiner.userId);
		expect(member.roles).toContain(keep.id);
		expect(member.roles).not.toContain(doomed.id);
	});

	test('inviter who lost MANAGE_ROLES grants no roles on join', async () => {
		const {manager, managerRoleId} = await makeRoleManager();
		const lowRole = await createRole(harness, owner.token, guild.id, {name: 'Low'});
		await updateRolePositions(harness, owner.token, guild.id, [
			{id: managerRoleId, position: 5},
			{id: lowRole.id, position: 1},
		]);
		const invite = await postInvite(manager.token, {role_ids: [lowRole.id]});
		await updateRole(harness, owner.token, guild.id, managerRoleId, {
			permissions: Permissions.CREATE_INSTANT_INVITE.toString(),
		});
		const joiner = await createTestAccount(harness);
		await acceptInvite(harness, joiner.token, invite.code);
		const member = await getMember(harness, owner.token, guild.id, joiner.userId);
		expect(member.roles).not.toContain(lowRole.id);
	});

	test('non-unique invites are only reused for the same role set', async () => {
		const roleA = await createRole(harness, owner.token, guild.id, {name: 'A'});
		const roleB = await createRole(harness, owner.token, guild.id, {name: 'B'});
		const plain = await postInvite(owner.token, {});
		const withA = await postInvite(owner.token, {role_ids: [roleA.id]});
		const withB = await postInvite(owner.token, {role_ids: [roleB.id]});
		const withAAgain = await postInvite(owner.token, {role_ids: [roleA.id]});
		const plainAgain = await postInvite(owner.token, {});
		expect(new Set([plain.code, withA.code, withB.code]).size).toBe(3);
		expect(withAAgain.code).toBe(withA.code);
		expect(plainAgain.code).toBe(plain.code);
	});
});
