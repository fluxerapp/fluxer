// SPDX-License-Identifier: AGPL-3.0-or-later

import type {CallEmitter} from '@app/features/voice/call/CallModel';

type Listener = (...args: Array<never>) => void;

interface Registration<L> {
	readonly listener: L;
	readonly once: boolean;
}

export class CallEventEmitter<Events extends {[K in keyof Events]: Listener}> implements CallEmitter<Events> {
	private readonly registrations = new Map<keyof Events, Array<Registration<Events[keyof Events]>>>();

	on<E extends keyof Events>(event: E, listener: Events[E]): this {
		return this.add(event, listener, false);
	}

	once<E extends keyof Events>(event: E, listener: Events[E]): this {
		return this.add(event, listener, true);
	}

	off<E extends keyof Events>(event: E, listener: Events[E]): this {
		const registrations = this.registrations.get(event);
		if (registrations === undefined) return this;
		const index = registrations.findIndex((registration) => registration.listener === listener);
		if (index >= 0) registrations.splice(index, 1);
		if (registrations.length === 0) this.registrations.delete(event);
		return this;
	}

	removeAllListeners(event?: keyof Events): this {
		if (event === undefined) this.registrations.clear();
		else this.registrations.delete(event);
		return this;
	}

	listenerCount(event: keyof Events): number {
		return this.registrations.get(event)?.length ?? 0;
	}

	emit<E extends keyof Events>(event: E, ...args: Parameters<Events[E]>): boolean {
		const registrations = this.registrations.get(event);
		if (registrations === undefined || registrations.length === 0) return false;
		for (const registration of [...registrations]) {
			if (registration.once) this.off(event, registration.listener as Events[E]);
			(registration.listener as (...listenerArgs: Parameters<Events[E]>) => void)(...args);
		}
		return true;
	}

	private add<E extends keyof Events>(event: E, listener: Events[E], once: boolean): this {
		const registrations = this.registrations.get(event) ?? [];
		registrations.push({listener, once});
		this.registrations.set(event, registrations);
		return this;
	}
}
