// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID, UserID} from '@app/api/BrandedTypes';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';

export async function enqueueOpenPollVoteRemoval(
	workerService: IWorkerService<WorkerTaskName>,
	userId: UserID,
	guildId: GuildID | null,
): Promise<void> {
	const payload = {
		userId: userId.toString(),
		guildId: guildId?.toString() ?? null,
		requestedAt: new Date().toISOString(),
	};
	await workerService.addJob('removeOpenPollVotes', payload, {
		jobKey: `poll-votes-remove:${payload.guildId ?? 'all'}:${payload.userId}`,
	});
}
