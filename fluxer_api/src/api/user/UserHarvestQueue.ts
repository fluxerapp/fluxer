// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import {Logger} from '@app/api/Logger';
import {UserHarvest} from '@app/api/user/UserHarvestModel';
import {UserHarvestRepository} from '@app/api/user/UserHarvestRepository';
import {serializeSelfMessageFilter} from '@app/api/worker/utils/SelfMessageFilterPayload';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {HarvestCreationResponse} from '@fluxer/schema/src/domains/user/UserHarvestSchemas';
import type {HarvestSelfDataRequest} from '@fluxer/schema/src/domains/user/UserRequestSchemas';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';

export async function queueUserHarvest(params: {
	userId: UserID;
	filter: HarvestSelfDataRequest | null;
	snowflakeService: ISnowflakeService;
	workerService: IWorkerService<WorkerTaskName>;
}): Promise<HarvestCreationResponse> {
	const {userId, filter} = params;
	const harvestId = await params.snowflakeService.generate();
	const harvest = new UserHarvest({
		user_id: userId,
		harvest_id: harvestId,
		requested_at: new Date(),
		started_at: null,
		completed_at: null,
		failed_at: null,
		storage_key: null,
		file_size: null,
		progress_percent: 0,
		progress_step: 'Queued',
		error_message: null,
		download_url_expires_at: null,
	});
	const harvestRepository = new UserHarvestRepository();
	await harvestRepository.create(harvest);
	try {
		await params.workerService.addJob('harvestUserData', {
			userId: userId.toString(),
			harvestId: harvestId.toString(),
			...(filter
				? {
						filter: serializeSelfMessageFilter(filter),
					}
				: {}),
		});
	} catch (error) {
		await harvestRepository
			.markUnqueuedAsTerminallyFailed(harvest, 'Export job could not be queued')
			.catch((markError) => Logger.error({err: markError, userId, harvestId}, 'Failed to close unqueued harvest'));
		throw error;
	}
	return {
		harvest_id: harvest.harvestId.toString(),
		status: harvest.getStatus(),
		created_at: harvest.requestedAt.toISOString(),
	};
}
