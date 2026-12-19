// SPDX-License-Identifier: AGPL-3.0-or-later

import {publicStatsAvailable, recordPublicStats} from '@app/api/public_stats/PublicStatsStore';
import {getDefaultPostgresClient} from '@pkgs/postgres/src/Client';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

const recordPublicStatsTask: WorkerTaskHandler = async (_payload, helpers) => {
	if (!publicStatsAvailable()) return;
	const {users, recorded} = await recordPublicStats(getDefaultPostgresClient());
	helpers.logger.debug({users, recorded}, 'Recorded public statistics');
};

export default recordPublicStatsTask;
