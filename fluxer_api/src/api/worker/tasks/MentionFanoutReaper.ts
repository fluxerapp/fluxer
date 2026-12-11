// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {isLive, MentionFanoutRegistry} from '@app/api/worker/tasks/MentionFanoutRegistry';
import {enqueueMentionFanoutSnapshot} from '@app/api/worker/tasks/MentionFanoutSnapshot';
import {enqueueMentionGuildRunner} from '@app/api/worker/tasks/MentionGuildRunner';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {registerCounter, registerGauge} from '@fluxer/hono/src/middleware/Metrics';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

const SNAPSHOT_STALL_MS = 60_000;

const requeued = registerCounter(
	'fluxer_api_mention_fanout_reaper_requeued_total',
	'Bulk mention jobs queued again, by kind',
);
let liveEvents = 0;
let backlogRows = 0;
let oldestLiveSeconds = 0;
registerGauge(
	'fluxer_api_mention_fanout_active',
	'Bulk mentions still running at the last reaper pass',
	() => liveEvents,
);
registerGauge(
	'fluxer_api_mention_fanout_backlog_members',
	'Audience members of bulk mentions still running at the last reaper pass',
	() => backlogRows,
);
registerGauge(
	'fluxer_api_mention_fanout_oldest_live_seconds',
	'Age of the oldest bulk mention still running at the last reaper pass',
	() => oldestLiveSeconds,
);

const mentionFanoutReaper: WorkerTaskHandler = async (_payload, helpers) => {
	const {kvClient} = getWorkerDependencies();
	const registry = new MentionFanoutRegistry();
	const now = Date.now();
	let live = 0;
	let backlog = 0;
	let oldestMs = now;
	for (const guildId of await registry.listRecentGuilds()) {
		const events = (await registry.loadGuild(guildId)).events.filter(isLive);
		if (events.length === 0) continue;
		await registry.touchGuild(guildId);
		live += events.length;
		for (const event of events) {
			backlog += event.audience;
			oldestMs = Math.min(oldestMs, snowflakeToDate(event.messageId).getTime());
			if (event.status === 'snapshot' && now - event.updatedAt > SNAPSHOT_STALL_MS) {
				await enqueueMentionFanoutSnapshot(helpers.addJob, event);
				requeued.inc('kind="snapshot"');
			}
		}
		const runnable = events.some((event) => event.status === 'ready' || event.status === 'active');
		if (!runnable || (await kvClient.exists(`mention_fanout:runner:${guildId}`)) > 0) continue;
		await enqueueMentionGuildRunner(helpers.addJob, guildId);
		requeued.inc('kind="runner"');
		Logger.info({guildId: guildId.toString(), live: events.length}, 'Queued an idle guild mention runner again');
	}
	liveEvents = live;
	backlogRows = backlog;
	oldestLiveSeconds = Math.round((now - oldestMs) / 1000);
};

export default mentionFanoutReaper;
