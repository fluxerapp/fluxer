// SPDX-License-Identifier: AGPL-3.0-or-later

import {isQueuedEmailSettled, SEND_EMAIL_TASK} from '@app/api/email/EmailOutbox';
import {Logger} from '@app/api/Logger';
import type {JetStreamWorkerQueue} from '@app/api/worker/JetStreamWorkerQueue';
import {registerGauge} from '@fluxer/hono/src/middleware/Metrics';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

const SAMPLE_INTERVAL_MS = 30_000;
const SAMPLE_SIZE = 20;
const SCAN_LIMIT = 200;

let depth = 0;
let oldestUnsentSeconds = 0;

registerGauge(
	'fluxer_api_email_outbox_depth',
	'Queued emails not yet acknowledged by the email worker lane',
	() => depth,
);
registerGauge(
	'fluxer_api_email_outbox_oldest_unsent_seconds',
	'Age of the oldest queued email still waiting to be sent among the first stored ones, counted from when it was first queued',
	() => oldestUnsentSeconds,
);

export function startEmailOutboxSampler(
	queue: JetStreamWorkerQueue,
	consumerName: string,
	cache: ICacheService,
): () => void {
	let running = false;
	const sample = async () => {
		if (running) return;
		running = true;
		try {
			const {pending, payloads} = await queue.sampleBacklog(consumerName, SEND_EMAIL_TASK, SCAN_LIMIT);
			const now = Date.now();
			const ages: Array<number> = [];
			for (const payload of payloads) {
				if (ages.length >= SAMPLE_SIZE) break;
				if (await isQueuedEmailSettled(payload, cache, now)) continue;
				const queuedAt = typeof payload.queuedAt === 'string' ? Date.parse(payload.queuedAt) : Number.NaN;
				if (Number.isFinite(queuedAt)) ages.push(Math.max(0, (now - queuedAt) / 1000));
			}
			depth = pending;
			oldestUnsentSeconds = ages.length > 0 ? Math.round(Math.max(...ages)) : 0;
		} catch (error) {
			Logger.warn({error}, 'Could not sample the email outbox backlog');
		} finally {
			running = false;
		}
	};
	void sample();
	const timer = setInterval(() => void sample(), SAMPLE_INTERVAL_MS);
	timer.unref();
	return () => clearInterval(timer);
}
