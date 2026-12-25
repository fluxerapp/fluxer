// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	NATIVE_SCREEN_AUDIO_PUBLICATION_ENDED,
	type NativeScreenAudioCapture,
	type NativeScreenAudioFailure,
} from './NativeScreenShare';

export type NativeScreenAudioRetarget = 'unchanged' | 'updated' | 'unsupported';

export const NATIVE_SCREEN_AUDIO_RESTART_DELAY_MS = 1000;
export const NATIVE_SCREEN_AUDIO_REBIND_FAILED = 'rebind-failed';

export interface NativeScreenAudioSession<Target> {
	retargetInPlace(target: Target): Promise<NativeScreenAudioRetarget>;
	stop(): Promise<void>;
	onUnrequestedEnd(listener: (end: NativeScreenAudioFailure) => void): () => void;
}

export type NativeScreenAudioStart<Target> = (target: Target) => Promise<NativeScreenAudioSession<Target> | null>;

export interface NativeScreenAudioSlotTimers {
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
}

const GLOBAL_TIMERS: NativeScreenAudioSlotTimers = {
	setTimeout: (callback, delayMs) => globalThis.setTimeout(callback, delayMs),
	clearTimeout: (handle) => globalThis.clearTimeout(handle as ReturnType<typeof globalThis.setTimeout>),
};

export class NativeScreenAudioSlot<Target> implements NativeScreenAudioCapture {
	private current: NativeScreenAudioSession<Target> | null = null;
	private stopped = false;
	private held = false;
	private queue: Promise<unknown> = Promise.resolve();
	private released: Promise<void> = Promise.resolve();
	private lastTarget: Target | null = null;
	private generation = 0;
	private restartedSession = false;
	private restartTimer: unknown = null;
	private unsubscribeEnd: () => void = () => {};
	private readonly failureListeners = new Set<(failure: NativeScreenAudioFailure) => void>();

	constructor(
		private readonly start: NativeScreenAudioStart<Target>,
		private readonly timers: NativeScreenAudioSlotTimers = GLOBAL_TIMERS,
	) {}

	get session(): NativeScreenAudioSession<Target> | null {
		return this.current;
	}

	retarget(target: Target): Promise<boolean> {
		return this.enqueue(() => this.retargetNow(target), false);
	}

	release(): Promise<void> {
		return this.enqueue(() => this.releaseNow(), undefined);
	}

	hold(): void {
		if (this.stopped) return;
		this.held = true;
		this.releaseNow();
	}

	rebind(): Promise<boolean> {
		return this.enqueue(() => this.rebindNow(), false);
	}

	stop(): void {
		if (this.stopped) return;
		this.stopped = true;
		this.failureListeners.clear();
		this.releaseNow();
	}

	publicationEnded(): void {
		if (this.stopped) return;
		this.releaseNow();
		this.fail({reason: NATIVE_SCREEN_AUDIO_PUBLICATION_ENDED, detail: null});
	}

	whenReleased(): Promise<void> {
		return this.queue.then(() => this.released);
	}

	onFailed(listener: (failure: NativeScreenAudioFailure) => void): () => void {
		if (this.stopped) return () => {};
		this.failureListeners.add(listener);
		return () => {
			this.failureListeners.delete(listener);
		};
	}

	private enqueue<Result>(task: () => Promise<Result>, fallback: Result): Promise<Result> {
		const run = this.queue.then(task, task).catch(() => fallback);
		this.queue = run;
		return run;
	}

	private async retargetNow(target: Target): Promise<boolean> {
		if (this.stopped) return false;
		const session = this.current;
		if (session !== null) {
			const result = await session.retargetInPlace(target).catch((): NativeScreenAudioRetarget => 'unsupported');
			if (this.current === session && result !== 'unsupported') {
				this.lastTarget = target;
				return true;
			}
		}
		await this.releaseNow();
		return this.startNow(target);
	}

	private async rebindNow(): Promise<boolean> {
		this.held = false;
		const target = this.lastTarget;
		if (this.stopped || target === null) return false;
		await this.releaseNow();
		if (await this.startNow(target)) return true;
		if (!this.stopped) this.fail({reason: NATIVE_SCREEN_AUDIO_REBIND_FAILED, detail: null});
		return false;
	}

	private async startNow(target: Target): Promise<boolean> {
		if (this.stopped) return false;
		if (this.held) {
			this.lastTarget = target;
			return true;
		}
		const next = await this.start(target).catch(() => null);
		if (next === null) return false;
		if (this.stopped) {
			this.chainStop(next);
			await this.released;
			return false;
		}
		if (this.held) {
			this.chainStop(next);
			this.lastTarget = target;
			return true;
		}
		this.lastTarget = target;
		this.adopt(next, false);
		return true;
	}

	private adopt(session: NativeScreenAudioSession<Target>, restarted: boolean): void {
		this.generation += 1;
		const generation = this.generation;
		this.current = session;
		this.restartedSession = restarted;
		this.unsubscribeEnd = session.onUnrequestedEnd((end) => this.onSessionEnded(generation, end));
	}

	private forget(): NativeScreenAudioSession<Target> | null {
		const session = this.current;
		this.current = null;
		this.generation += 1;
		this.unsubscribeEnd();
		this.unsubscribeEnd = () => {};
		if (this.restartTimer !== null) {
			this.timers.clearTimeout(this.restartTimer);
			this.restartTimer = null;
		}
		return session;
	}

	private onSessionEnded(generation: number, end: NativeScreenAudioFailure): void {
		if (this.stopped || generation !== this.generation) return;
		const restarted = this.restartedSession;
		const ended = this.forget();
		if (ended !== null) this.chainStop(ended);
		const target = this.lastTarget;
		if (restarted || target === null) {
			this.fail(end);
			return;
		}
		const scheduled = this.generation;
		this.restartTimer = this.timers.setTimeout(() => {
			this.restartTimer = null;
			void this.enqueue(() => this.restartNow(scheduled, target, end), undefined);
		}, NATIVE_SCREEN_AUDIO_RESTART_DELAY_MS);
	}

	private async restartNow(scheduled: number, target: Target, end: NativeScreenAudioFailure): Promise<void> {
		await this.released;
		if (this.stopped || this.generation !== scheduled) return;
		const next = await this.start(target).catch(() => null);
		if (this.stopped || this.generation !== scheduled) {
			if (next !== null) this.chainStop(next);
			return;
		}
		if (next === null) {
			this.fail(end);
			return;
		}
		this.adopt(next, true);
	}

	private fail(end: NativeScreenAudioFailure): void {
		for (const listener of [...this.failureListeners]) {
			listener(end);
		}
	}

	private chainStop(session: NativeScreenAudioSession<Target>): void {
		const previous = this.released;
		this.released = previous.then(() => session.stop()).catch(() => {});
	}

	private releaseNow(): Promise<void> {
		const session = this.forget();
		if (session !== null) this.chainStop(session);
		return this.released;
	}
}
