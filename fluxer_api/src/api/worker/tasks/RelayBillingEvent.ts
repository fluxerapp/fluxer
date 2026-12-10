// SPDX-License-Identifier: AGPL-3.0-or-later

import {applyExtensionEffects, parseExtensionEffects} from '@app/api/extension/ExtensionEffects';
import {extensionsWithLifecycle, getExtension, requestExtension} from '@app/api/extension/Extensions';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';
import {z} from 'zod';

const RELAY_WINDOW_MS = ms('3 days');
const FIRST_RETRY_MS = ms('30 seconds');
const LONGEST_RETRY_MS = ms('1 hour');

const relayFailuresTotal = registerCounter(
	'fluxer_api_billing_event_relay_failures_total',
	'Billing events a hook did not take, by hook and outcome',
);

const PayloadSchema = z.object({
	extension: z.string(),
	event_id: z.string(),
	body: z.string(),
	first_at: z.number().int(),
	attempt: z.number().int().nonnegative().default(0),
});

const ReplySchema = z.object({ok: z.literal(true), effects: z.unknown().optional()});

function relayJobKey(extension: string, eventId: string, attempt: number): string {
	return `relay-billing-event:${extension}:${eventId}:${attempt}`;
}

export async function relayBillingEventToExtensions(
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
	body: string,
): Promise<void> {
	const extensions = extensionsWithLifecycle('billing.event');
	if (extensions.length === 0) return;
	const eventId = z.object({id: z.string()}).parse(JSON.parse(body)).id;
	const firstAt = Date.now();
	for (const extension of extensions) {
		await workerService.addJob(
			'relayBillingEvent',
			{extension: extension.name, event_id: eventId, body, first_at: firstAt, attempt: 0},
			{jobKey: relayJobKey(extension.name, eventId, 0)},
		);
	}
}

const relayBillingEvent: WorkerTaskHandler = async (payload, helpers) => {
	const job = PayloadSchema.parse(payload);
	const extension = getExtension(job.extension);
	if (!extension?.lifecycle.has('billing.event')) {
		helpers.logger.warn({extension: job.extension}, 'The hook no longer takes billing events, dropping one');
		return;
	}
	try {
		const reply = ReplySchema.parse(
			await requestExtension(extension, {v: 1, op: 'billing.event', event: JSON.parse(job.body)}),
		);
		await applyExtensionEffects(extension, parseExtensionEffects(extension, reply.effects));
	} catch (error) {
		const retryAt = Date.now() + Math.min(FIRST_RETRY_MS * 2 ** job.attempt, LONGEST_RETRY_MS);
		if (retryAt - job.first_at > RELAY_WINDOW_MS) {
			relayFailuresTotal.inc(`extension="${extension.name}",outcome="dropped"`);
			helpers.logger.error(
				{error, extension: extension.name, eventId: job.event_id, attempts: job.attempt + 1},
				'A hook did not take a billing event within 3 days, giving up on it',
			);
			return;
		}
		relayFailuresTotal.inc(`extension="${extension.name}",outcome="retry"`);
		helpers.logger.warn(
			{error, extension: extension.name, eventId: job.event_id, attempt: job.attempt},
			'A hook did not take a billing event, trying again later',
		);
		await helpers.addJob(
			'relayBillingEvent',
			{...job, attempt: job.attempt + 1},
			{runAt: new Date(retryAt), jobKey: relayJobKey(extension.name, job.event_id, job.attempt + 1)},
		);
	}
};

export default relayBillingEvent;
