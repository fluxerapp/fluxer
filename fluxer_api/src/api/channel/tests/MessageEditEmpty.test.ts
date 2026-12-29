// SPDX-License-Identifier: AGPL-3.0-or-later

import {createTestAccount} from '@app/api/auth/tests/AuthTestUtils';
import {createGuild, setupTestGuildWithMembers} from '@app/api/channel/tests/ChannelTestUtils';
import {sendWithImage} from '@app/api/channel/tests/CrosspostWorkerTestUtils';
import {ensureSessionStarted} from '@app/api/message/tests/MessageTestUtils';
import {type ApiTestHarness, createApiTestHarness} from '@app/api/test/ApiTestHarness';
import {createBuilder} from '@app/api/test/TestRequestBuilder';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import type {MessageResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {afterAll, beforeAll, beforeEach, describe, expect, it} from 'vitest';

describe('Message edits that would leave a message empty', () => {
	let harness: ApiTestHarness;

	beforeAll(async () => {
		harness = await createApiTestHarness();
	});

	beforeEach(async () => {
		await harness.reset();
	});

	afterAll(async () => {
		await harness?.shutdown();
	});

	async function createMessage(body: Record<string, unknown>) {
		const account = await createTestAccount(harness);
		const guild = await createGuild(harness, account.token, 'Message edit empty');
		await ensureSessionStarted(harness, account.token);
		const messagesPath = `/channels/${guild.system_channel_id!}/messages`;
		const message = await createBuilder<MessageResponse>(harness, account.token)
			.post(messagesPath)
			.body(body)
			.execute();
		return {token: account.token, messagePath: `${messagesPath}/${message.id}`};
	}

	it('rejects clearing the content of a text-only message when flags are sent', async () => {
		const {token, messagePath} = await createMessage({content: 'only text'});

		await createBuilder(harness, token)
			.patch(messagePath)
			.body({content: '', flags: 0})
			.expect(400, APIErrorCodes.CANNOT_SEND_EMPTY_MESSAGE)
			.execute();
	});

	it('rejects removing the embeds of an embed-only message when flags are sent', async () => {
		const {token, messagePath} = await createMessage({embeds: [{title: 'only embed'}]});

		await createBuilder(harness, token)
			.patch(messagePath)
			.body({embeds: [], flags: 0})
			.expect(400, APIErrorCodes.CANNOT_SEND_EMPTY_MESSAGE)
			.execute();
	});

	it('keeps the content when only flags are edited', async () => {
		const {token, messagePath} = await createMessage({content: 'still here'});

		const edited = await createBuilder<MessageResponse>(harness, token).patch(messagePath).body({flags: 0}).execute();

		expect(edited.content).toBe('still here');
	});

	it('allows clearing the content when an embed remains', async () => {
		const {token, messagePath} = await createMessage({content: 'goodbye text', embeds: [{title: 'still here'}]});

		const edited = await createBuilder<MessageResponse>(harness, token)
			.patch(messagePath)
			.body({content: '', flags: 0})
			.execute();

		expect(edited.content).toBe('');
		expect(edited.embeds).toHaveLength(1);
		expect(edited.embeds?.[0]?.title).toBe('still here');
	});

	it('rejects a moderator removing the only attachment of a message without other content', async () => {
		const {owner, members, systemChannel} = await setupTestGuildWithMembers(harness, 1);
		const member = members[0]!;
		await ensureSessionStarted(harness, owner.token);
		await ensureSessionStarted(harness, member.token);
		const message = await sendWithImage(harness, member.token, systemChannel.id, {});

		await createBuilder(harness, owner.token)
			.patch(`/channels/${systemChannel.id}/messages/${message.id}`)
			.body({attachments: [], flags: 0})
			.expect(400, APIErrorCodes.CANNOT_SEND_EMPTY_MESSAGE)
			.execute();
	});
});
