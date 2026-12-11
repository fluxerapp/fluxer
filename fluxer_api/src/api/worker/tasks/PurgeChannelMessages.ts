// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID} from '@app/api/BrandedTypes';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const PayloadSchema = z.object({channelId: z.string().regex(/^\d{1,20}$/)});

const purgeChannelMessages: WorkerTaskHandler = async (payload, helpers) => {
	const channelId = createChannelID(BigInt(PayloadSchema.parse(payload).channelId));
	const {channelRepository, channelService} = getWorkerDependencies();
	if (await channelRepository.channelData.findUnique(channelId)) {
		throw new Error(`Channel ${channelId} still exists, its messages are not purged yet`);
	}
	const startedAt = Date.now();
	await channelService.attachments.purgeChannelAttachments(channelId);
	await channelRepository.messages.deleteAllChannelMessages(channelId);
	helpers.logger.info(
		{channelId: channelId.toString(), durationMs: Date.now() - startedAt},
		'Purged messages of deleted channel',
	);
};

export default purgeChannelMessages;
