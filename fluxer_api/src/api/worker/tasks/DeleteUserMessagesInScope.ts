// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID, createGuildID, createUserID} from '@app/api/BrandedTypes';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const SnowflakeString = z.string().regex(/^\d{1,20}$/);
const PayloadSchema = z.object({
	userId: SnowflakeString,
	channelIds: z.array(SnowflakeString).min(1).optional(),
	guildId: SnowflakeString.optional(),
});

const deleteUserMessagesInScope: WorkerTaskHandler = async (payload, helpers) => {
	const validated = PayloadSchema.parse(payload);
	const userId = createUserID(BigInt(validated.userId));
	const {channelService} = getWorkerDependencies();
	const startedAt = Date.now();
	const deleted = await channelService.userMessageDeletion.deleteUserMessagesInScope(userId, {
		...(validated.channelIds && {channelIds: validated.channelIds.map((id) => createChannelID(BigInt(id)))}),
		...(validated.guildId && {guildId: createGuildID(BigInt(validated.guildId))}),
	});
	helpers.logger.info(
		{
			userId: validated.userId,
			guildId: validated.guildId,
			channelIds: validated.channelIds,
			deleted,
			durationMs: Date.now() - startedAt,
		},
		'Deleted user messages in scope',
	);
};

export default deleteUserMessagesInScope;
