// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceTimers} from './VoiceGatewaySocketContracts';
import {type VoiceTimerCommand, VoiceTimerCommandKind, type VoiceTimerTick} from './VoiceTimerProtocol';

export interface VoiceTimerChannel {
	postMessage(command: VoiceTimerCommand): void;
	addEventListener(type: 'message', listener: (event: {readonly data: unknown}) => void): void;
	addEventListener(type: 'error', listener: () => void): void;
	terminate(): void;
}

export interface VoiceTimerClockEnvironment {
	readonly createChannel: (() => VoiceTimerChannel) | null;
	readonly fallback: VoiceTimers;
}

interface ArmedTimer {
	readonly handler: () => void;
	readonly delayMs: number;
	readonly repeat: boolean;
	readonly armedAt: number;
	fallbackHandle: number | null;
}

function isTick(data: unknown): data is VoiceTimerTick {
	return typeof data === 'object' && data !== null && typeof (data as {id?: unknown}).id === 'number';
}

export class VoiceTimerClock implements VoiceTimers {
	private readonly armed = new Map<number, ArmedTimer>();
	private channel: VoiceTimerChannel | null = null;
	private channelFailed: boolean;
	private nextId = 1;

	constructor(private readonly environment: VoiceTimerClockEnvironment) {
		this.channelFailed = environment.createChannel == null;
	}

	now(): number {
		return this.environment.fallback.now();
	}

	wallNow(): number {
		return this.environment.fallback.wallNow();
	}

	setTimeout(handler: () => void, delayMs: number): number {
		return this.arm(handler, delayMs, false);
	}

	clearTimeout(handle: number): void {
		this.disarm(handle);
	}

	setInterval(handler: () => void, intervalMs: number): number {
		return this.arm(handler, intervalMs, true);
	}

	clearInterval(handle: number): void {
		this.disarm(handle);
	}

	private arm(handler: () => void, delayMs: number, repeat: boolean): number {
		const id = this.nextId++;
		const timer: ArmedTimer = {handler, delayMs, repeat, armedAt: this.now(), fallbackHandle: null};
		this.armed.set(id, timer);
		const channel = this.openChannel();
		if (channel == null) {
			this.armFallback(id, timer, delayMs);
		} else {
			channel.postMessage({kind: VoiceTimerCommandKind.ARM, id, delayMs, repeat});
		}
		return id;
	}

	private disarm(id: number): void {
		const timer = this.armed.get(id);
		if (timer == null) {
			return;
		}
		this.armed.delete(id);
		if (timer.fallbackHandle != null) {
			this.clearFallback(timer);
			return;
		}
		this.channel?.postMessage({kind: VoiceTimerCommandKind.DISARM, id});
	}

	private openChannel(): VoiceTimerChannel | null {
		if (this.channel != null || this.channelFailed) {
			return this.channel;
		}
		const createChannel = this.environment.createChannel;
		if (createChannel == null) {
			this.channelFailed = true;
			return null;
		}
		let channel: VoiceTimerChannel;
		try {
			channel = createChannel();
		} catch {
			this.channelFailed = true;
			return null;
		}
		channel.addEventListener('message', (event) => this.onTick(channel, event.data));
		channel.addEventListener('error', () => this.failOver(channel));
		this.channel = channel;
		return channel;
	}

	private onTick(channel: VoiceTimerChannel, data: unknown): void {
		if (channel !== this.channel || !isTick(data)) {
			return;
		}
		const timer = this.armed.get(data.id);
		if (timer == null) {
			return;
		}
		if (!timer.repeat) {
			this.armed.delete(data.id);
		}
		timer.handler();
	}

	private failOver(channel: VoiceTimerChannel): void {
		if (channel !== this.channel) {
			return;
		}
		this.channel = null;
		this.channelFailed = true;
		channel.terminate();
		const now = this.now();
		for (const [id, timer] of this.armed) {
			const delayMs = timer.repeat ? timer.delayMs : Math.max(0, timer.armedAt + timer.delayMs - now);
			this.armFallback(id, timer, delayMs);
		}
	}

	private armFallback(id: number, timer: ArmedTimer, delayMs: number): void {
		const fallback = this.environment.fallback;
		if (timer.repeat) {
			timer.fallbackHandle = fallback.setInterval(timer.handler, timer.delayMs);
			return;
		}
		timer.fallbackHandle = fallback.setTimeout(() => {
			this.armed.delete(id);
			timer.handler();
		}, delayMs);
	}

	private clearFallback(timer: ArmedTimer): void {
		const handle = timer.fallbackHandle;
		if (handle == null) {
			return;
		}
		timer.fallbackHandle = null;
		if (timer.repeat) {
			this.environment.fallback.clearInterval(handle);
		} else {
			this.environment.fallback.clearTimeout(handle);
		}
	}
}
