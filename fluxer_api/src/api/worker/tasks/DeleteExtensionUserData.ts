// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import {deleteExtensionUserData, EXTENSION_WAIT_DELAYS_MS} from '@app/api/extension/ExtensionLifecycle';
import {JobFailedError, type WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const PayloadSchema = z.object({
	userId: z.string().regex(/^\d+$/),
	retry: z.number().int().nonnegative().optional(),
});

export function extensionUserDeletionJobKey(userId: string, retry = 0): string {
	return retry === 0 ? `extension-user-delete:${userId}` : `extension-user-delete:${userId}:retry:${retry}`;
}

const deleteExtensionUserDataTask: WorkerTaskHandler = async (payload, helpers) => {
	const {userId, retry = 0} = PayloadSchema.parse(payload);
	try {
		await deleteExtensionUserData(createUserID(BigInt(userId)));
	} catch (error) {
		const delay = EXTENSION_WAIT_DELAYS_MS[retry];
		if (delay === undefined) {
			throw new JobFailedError(`Hook data of user ${userId} was not deleted after ${retry} retries`);
		}
		helpers.logger.warn({userId, retry, error}, 'Hook data deletion failed, trying again later');
		await helpers.addJob(
			'deleteExtensionUserData',
			{userId, retry: retry + 1},
			{runAt: new Date(Date.now() + delay), jobKey: extensionUserDeletionJobKey(userId, retry + 1)},
		);
	}
};

export default deleteExtensionUserDataTask;
