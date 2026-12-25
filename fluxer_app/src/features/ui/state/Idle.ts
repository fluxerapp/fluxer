// SPDX-License-Identifier: AGPL-3.0-or-later

import {IS_DEV} from '@app/features/platform/types/Env';
import {isElectron} from '@app/features/ui/utils/ElectronRuntime';
import {makeAutoObservable} from 'mobx';

const IDLE_DURATION_MS = 1000 * (IS_DEV ? 10 : 60 * 10);
const IDLE_CHECK_INTERVAL_MS = Math.min(Math.floor(IDLE_DURATION_MS * 0.25), 30_000);
const SYSTEM_IDLE_RETRY_DELAY_MS = 60_000;
const SYSTEM_IDLE_ZERO_READINGS_LIMIT = 4;

interface DesktopIdleApi {
	getSystemIdleTimeMs?: () => Promise<number>;
}

function getDesktopIdleApi(): Required<DesktopIdleApi> | null {
	if (!isElectron()) return null;
	const electronApi = (
		window as {
			electron?: DesktopIdleApi | null;
		}
	).electron;
	return typeof electronApi?.getSystemIdleTimeMs === 'function'
		? {getSystemIdleTimeMs: electronApi.getSystemIdleTimeMs.bind(electronApi)}
		: null;
}

function normalizeIdleTimeMs(value: number): number | null {
	if (!Number.isFinite(value) || value < 0) return null;
	return Math.floor(value);
}

class Idle {
	idle = false;
	afk = false;
	private afkThresholdMs = IDLE_DURATION_MS;
	private voiceAfkTimeoutMs: number | null = null;
	private lastLocalActivityTime = Date.now();
	private lastSystemActivityTime = 0;
	private lastTrustedSystemActivityTime = 0;
	private lastNonZeroSystemIdleTime = Date.now();
	private consecutiveZeroSystemIdleReadings = 0;
	private checkInterval: NodeJS.Timeout | null = null;
	private checkIntervalMs = 0;
	private systemIdleCheckInFlight = false;
	private lastSystemIdleFailureAt = 0;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		this.startIdleCheck();
	}

	private startIdleCheck(): void {
		if (typeof setInterval !== 'function') return;
		const intervalMs =
			this.voiceAfkTimeoutMs === null
				? IDLE_CHECK_INTERVAL_MS
				: Math.max(
						1000,
						Math.min(
							IDLE_CHECK_INTERVAL_MS,
							Math.floor(this.getZeroSystemIdleWindowMs() / SYSTEM_IDLE_ZERO_READINGS_LIMIT),
						),
					);
		if (this.checkInterval !== null && intervalMs === this.checkIntervalMs) return;
		if (this.checkInterval !== null) clearInterval(this.checkInterval);
		this.checkIntervalMs = intervalMs;
		this.checkInterval = setInterval(() => {
			this.updateIdleState();
		}, intervalMs);
	}

	destroy(): void {
		if (this.checkInterval !== null) {
			clearInterval(this.checkInterval);
			this.checkInterval = null;
		}
	}

	recordActivity(): void {
		this.lastLocalActivityTime = Date.now();
		this.applyInactiveDuration(0);
	}

	isIdle(): boolean {
		return this.idle;
	}

	isAfk(): boolean {
		return this.afk;
	}

	setAfkTimeoutMs(afkThresholdMs: number): void {
		if (afkThresholdMs === this.afkThresholdMs) return;
		this.afkThresholdMs = afkThresholdMs;
		this.restartIdleCheck();
		this.updateIdleStateFromLocalActivity();
	}

	setVoiceAfkTimeoutMs(voiceAfkTimeoutMs: number | null): void {
		if (voiceAfkTimeoutMs === this.voiceAfkTimeoutMs) return;
		this.voiceAfkTimeoutMs = voiceAfkTimeoutMs;
		this.restartIdleCheck();
	}

	getIdleSince(): number {
		return this.idle ? this.getLastActivityTime() : 0;
	}

	getInactiveDurationMs(now = Date.now()): number {
		return Math.max(0, now - this.getLastActivityTime());
	}

	private restartIdleCheck(): void {
		if (this.checkInterval === null) return;
		this.startIdleCheck();
	}

	private getZeroSystemIdleWindowMs(): number {
		return Math.min(IDLE_DURATION_MS, this.afkThresholdMs, this.voiceAfkTimeoutMs ?? IDLE_DURATION_MS);
	}

	private getLastActivityTime(): number {
		return Math.max(this.lastLocalActivityTime, this.lastSystemActivityTime);
	}

	private updateIdleState(): void {
		const desktopIdleApi = getDesktopIdleApi();
		if (
			desktopIdleApi &&
			!this.systemIdleCheckInFlight &&
			Date.now() - this.lastSystemIdleFailureAt >= SYSTEM_IDLE_RETRY_DELAY_MS
		) {
			void this.updateIdleStateFromSystem(desktopIdleApi);
			return;
		}
		this.updateIdleStateFromLocalActivity();
	}

	private updateIdleStateFromLocalActivity(): void {
		this.applyInactiveDuration(this.getInactiveDurationMs());
	}

	private async updateIdleStateFromSystem(desktopIdleApi: Required<DesktopIdleApi>): Promise<void> {
		this.systemIdleCheckInFlight = true;
		try {
			const idleTimeMs = normalizeIdleTimeMs(await desktopIdleApi.getSystemIdleTimeMs());
			const now = Date.now();
			if (idleTimeMs === null) {
				this.lastSystemIdleFailureAt = now;
			} else if (idleTimeMs > 0) {
				this.lastNonZeroSystemIdleTime = now;
				this.consecutiveZeroSystemIdleReadings = 0;
				this.lastTrustedSystemActivityTime = Math.max(this.lastTrustedSystemActivityTime, now - idleTimeMs);
				this.lastSystemActivityTime = Math.max(this.lastSystemActivityTime, this.lastTrustedSystemActivityTime);
			} else if (this.voiceAfkTimeoutMs === null) {
				if (now - this.lastNonZeroSystemIdleTime < Math.min(IDLE_DURATION_MS, this.afkThresholdMs)) {
					this.lastSystemActivityTime = now;
				}
			} else {
				this.consecutiveZeroSystemIdleReadings++;
				if (this.isZeroSystemIdleStuck(now)) {
					this.lastSystemActivityTime = this.lastTrustedSystemActivityTime;
				} else {
					this.lastSystemActivityTime = now;
				}
			}
		} catch {
			this.lastSystemIdleFailureAt = Date.now();
		} finally {
			this.systemIdleCheckInFlight = false;
		}
		this.updateIdleStateFromLocalActivity();
	}

	private isZeroSystemIdleStuck(now: number): boolean {
		return (
			this.consecutiveZeroSystemIdleReadings >= SYSTEM_IDLE_ZERO_READINGS_LIMIT &&
			now - this.lastNonZeroSystemIdleTime >= this.getZeroSystemIdleWindowMs()
		);
	}

	private applyInactiveDuration(inactiveDurationMs: number): void {
		this.idle = inactiveDurationMs >= IDLE_DURATION_MS;
		this.afk = inactiveDurationMs >= this.afkThresholdMs;
	}
}

export default new Idle();
