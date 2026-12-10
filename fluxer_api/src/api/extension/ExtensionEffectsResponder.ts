// SPDX-License-Identifier: AGPL-3.0-or-later

import {applyExtensionEffects, parseExtensionEffects} from '@app/api/extension/ExtensionEffects';
import {type Extension, getExtensionConnectionManager, getExtensions} from '@app/api/extension/Extensions';
import {Logger} from '@app/api/Logger';
import type {Msg, Subscription} from '@nats-io/transport-node';
import {z} from 'zod';

const QUEUE = 'fluxer-api-extension-effects';

const EffectsRequestSchema = z.object({
	v: z.literal(1),
	op: z.literal('effects'),
	extension: z.string(),
	effects: z.unknown(),
});

const encoder = new TextEncoder();
const decoder = new TextDecoder();

let subscriptions: Array<Subscription> = [];

async function answer(extension: Extension, message: Msg): Promise<unknown> {
	const request = EffectsRequestSchema.safeParse(JSON.parse(decoder.decode(message.data)));
	if (!request.success || request.data.extension !== extension.name) {
		return {ok: false, error: 'invalid_request'};
	}
	try {
		await applyExtensionEffects(extension, parseExtensionEffects(extension, request.data.effects));
		return {ok: true};
	} catch (error) {
		Logger.warn({error, extension: extension.name}, '[hooks] effects failed');
		return {ok: false, error: 'failed'};
	}
}

function listen(extension: Extension, subscription: Subscription): void {
	void (async () => {
		for await (const message of subscription) {
			void answer(extension, message)
				.catch(() => ({ok: false, error: 'failed'}))
				.then((reply) => message.respond(encoder.encode(JSON.stringify(reply))));
		}
	})();
}

export async function startExtensionEffectsResponders(): Promise<number> {
	const listening = getExtensions().flatMap((extension) =>
		extension.effectsSubject ? [{extension, subject: extension.effectsSubject}] : [],
	);
	if (listening.length === 0) return 0;
	const manager = getExtensionConnectionManager();
	if (manager.isClosed()) await manager.connect();
	const connection = manager.getConnection();
	for (const {extension, subject} of listening) {
		const subscription = connection.subscribe(subject, {queue: QUEUE});
		subscriptions.push(subscription);
		listen(extension, subscription);
	}
	return listening.length;
}

export function stopExtensionEffectsResponders(): void {
	for (const subscription of subscriptions) subscription.unsubscribe();
	subscriptions = [];
}
