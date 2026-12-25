// SPDX-License-Identifier: AGPL-3.0-or-later

import {type VoiceTimerCommand, VoiceTimerCommandKind, type VoiceTimerTick} from './VoiceTimerProtocol';

const workerScope = globalThis as unknown as DedicatedWorkerGlobalScope;
const timeouts = new Map<number, number>();
const intervals = new Map<number, number>();

function tick(id: number): void {
	const message: VoiceTimerTick = {id};
	workerScope.postMessage(message);
}

function disarm(id: number): void {
	const timeout = timeouts.get(id);
	if (timeout != null) {
		timeouts.delete(id);
		workerScope.clearTimeout(timeout);
	}
	const interval = intervals.get(id);
	if (interval != null) {
		intervals.delete(id);
		workerScope.clearInterval(interval);
	}
}

workerScope.addEventListener('message', (event: MessageEvent<VoiceTimerCommand>) => {
	const command = event.data;
	if (command.kind === VoiceTimerCommandKind.DISARM) {
		disarm(command.id);
		return;
	}
	disarm(command.id);
	if (command.repeat) {
		intervals.set(
			command.id,
			workerScope.setInterval(() => tick(command.id), command.delayMs),
		);
		return;
	}
	timeouts.set(
		command.id,
		workerScope.setTimeout(() => {
			timeouts.delete(command.id);
			tick(command.id);
		}, command.delayMs),
	);
});
