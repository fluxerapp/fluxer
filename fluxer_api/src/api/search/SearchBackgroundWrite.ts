// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {trackSearchTask} from '@app/api/search/SearchTaskTracker';

interface SearchWriteOptions {
	key?: string;
	context?: Record<string, unknown>;
}

const pendingWritesByKey = new Map<string, Promise<void>>();

export function runSearchWrite(
	failureMessage: string,
	task: () => Promise<unknown>,
	options: SearchWriteOptions = {},
): void {
	const {key, context} = options;
	const previous = key === undefined ? undefined : pendingWritesByKey.get(key);
	const write = (previous ?? Promise.resolve()).then(task).then(
		() => undefined,
		(error: unknown) => {
			Logger.error({...context, error}, failureMessage);
		},
	);
	if (key !== undefined) {
		pendingWritesByKey.set(key, write);
		void write.then(() => {
			if (pendingWritesByKey.get(key) === write) {
				pendingWritesByKey.delete(key);
			}
		});
	}
	trackSearchTask(write);
}
