// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {mentionFanoutRunnersEnabled} from '@app/api/worker/tasks/MentionFanoutControl';
import {MentionFanoutRegistry} from '@app/api/worker/tasks/MentionFanoutRegistry';
import {enqueueMentionGuildRunner} from '@app/api/worker/tasks/MentionGuildRunner';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {registerCounter, registerGauge} from '@fluxer/hono/src/middleware/Metrics';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

const STALL_MS = 60_000;

const requeued = registerCounter('mention_fanout_reaper_requeued_total', 'Stalled guild mention runners queued again');
let activeEvents = 0;
registerGauge('mention_fanout_active', 'Bulk mentions still running at the last reaper pass', () => activeEvents);

const mentionFanoutReaper: WorkerTaskHandler = async (_payload, helpers) => {
	const {kvClient} = getWorkerDependencies();
	if (!(await mentionFanoutRunnersEnabled(kvClient))) return;
	const registry = new MentionFanoutRegistry();
	const now = Date.now();
	let active = 0;
	for (const guildId of await registry.listRecentGuilds()) {
		const live = (await registry.listGuild(guildId)).filter(
			(event) => event.status === 'pending' || event.status === 'active',
		);
		active += live.length;
		if (!live.some((event) => now - event.updatedAt > STALL_MS)) continue;
		if ((await kvClient.exists(`mention_fanout:runner:${guildId}`)) > 0) continue;
		await enqueueMentionGuildRunner(helpers.addJob, guildId);
		requeued.inc();
		Logger.warn({guildId: guildId.toString(), live: live.length}, 'Queued a stalled guild mention runner again');
	}
	activeEvents = active;
};

export default mentionFanoutReaper;
