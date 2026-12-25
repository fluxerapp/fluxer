// SPDX-License-Identifier: AGPL-3.0-or-later

import {CpuPressure} from './core/ClientCoreBinding';

export const RECEIVE_BUDGET_PRESSURE_SAMPLE_INTERVAL_MS = 1_000;
export const RECEIVE_BUDGET_DOWNLINK_CLAMP_MBPS = 10;

const CPU_PRESSURES: ReadonlySet<string> = new Set(Object.values(CpuPressure));

export function isCpuPressure(value: unknown): value is CpuPressure {
	return typeof value === 'string' && CPU_PRESSURES.has(value);
}

export interface PressureRecordLike {
	readonly source: string;
	readonly state: string;
}

export interface PressureObserverLike {
	observe(source: 'cpu', options?: {readonly sampleInterval?: number}): Promise<void>;
	disconnect(): void;
}

export type PressureObserverFactory = (
	callback: (records: ReadonlyArray<PressureRecordLike>) => void,
) => PressureObserverLike;

interface PressureObserverConstructor {
	new (callback: (records: ReadonlyArray<PressureRecordLike>) => void): PressureObserverLike;
	readonly knownSources?: ReadonlyArray<string>;
}

export function platformPressureObserverFactory(scope: object = globalThis): PressureObserverFactory | null {
	const Observer = (scope as {readonly PressureObserver?: PressureObserverConstructor}).PressureObserver;
	if (typeof Observer !== 'function') {
		return null;
	}
	const known = Observer.knownSources;
	if (Array.isArray(known) && !known.includes('cpu')) {
		return null;
	}
	return (callback) => new Observer(callback);
}

export class ReceiveBudgetPressure {
	private observer: PressureObserverLike | null = null;
	private generation = 0;
	private last: CpuPressure = CpuPressure.NOMINAL;

	constructor(
		private readonly factory: PressureObserverFactory | null,
		private readonly onPressure: (pressure: CpuPressure) => void,
	) {}

	get observing(): boolean {
		return this.observer != null;
	}

	get pressure(): CpuPressure {
		return this.last;
	}

	start(): void {
		if (this.observer != null || this.factory == null) {
			return;
		}
		const generation = ++this.generation;
		let observer: PressureObserverLike;
		try {
			observer = this.factory((records) => {
				if (generation === this.generation) {
					this.onRecords(records);
				}
			});
		} catch {
			return;
		}
		this.observer = observer;
		let observing: Promise<void>;
		try {
			observing = observer.observe('cpu', {sampleInterval: RECEIVE_BUDGET_PRESSURE_SAMPLE_INTERVAL_MS});
		} catch {
			this.stop();
			return;
		}
		observing.catch(() => {
			if (generation === this.generation) {
				this.stop();
			}
		});
	}

	stop(): void {
		this.generation += 1;
		const observer = this.observer;
		this.observer = null;
		observer?.disconnect();
		this.report(CpuPressure.NOMINAL);
	}

	private onRecords(records: ReadonlyArray<PressureRecordLike>): void {
		let latest: CpuPressure | null = null;
		for (const record of records) {
			if (record.source === 'cpu' && isCpuPressure(record.state)) {
				latest = record.state;
			}
		}
		if (latest != null) {
			this.report(latest);
		}
	}

	private report(pressure: CpuPressure): void {
		if (pressure === this.last) {
			return;
		}
		this.last = pressure;
		this.onPressure(pressure);
	}
}

export interface NetworkInformationLike {
	readonly downlink?: number;
	addEventListener(type: 'change', listener: () => void): void;
	removeEventListener(type: 'change', listener: () => void): void;
}

export function platformNetworkInformation(scope: object = globalThis): NetworkInformationLike | null {
	const navigator = (scope as {readonly navigator?: {readonly connection?: NetworkInformationLike}}).navigator;
	const connection = navigator?.connection;
	return connection != null && typeof connection.addEventListener === 'function' ? connection : null;
}

export function downlinkEstimateBps(downlinkMbps: unknown): number | null {
	if (typeof downlinkMbps !== 'number' || !Number.isFinite(downlinkMbps) || downlinkMbps <= 0) {
		return null;
	}
	if (downlinkMbps >= RECEIVE_BUDGET_DOWNLINK_CLAMP_MBPS) {
		return null;
	}
	return Math.round(downlinkMbps * 1_000_000);
}

export class ReceiveBudgetDownlink {
	private started = false;
	private last: number | null = null;
	private readonly onChange = (): void => {
		this.report(downlinkEstimateBps(this.connection?.downlink));
	};

	constructor(
		private readonly connection: NetworkInformationLike | null,
		private readonly onDownlink: (bps: number | null) => void,
	) {}

	get estimateBps(): number | null {
		return this.last;
	}

	start(): void {
		if (this.started || this.connection == null) {
			return;
		}
		this.started = true;
		this.connection.addEventListener('change', this.onChange);
		this.onChange();
	}

	stop(): void {
		if (!this.started || this.connection == null) {
			return;
		}
		this.started = false;
		this.connection.removeEventListener('change', this.onChange);
		this.report(null);
	}

	private report(bps: number | null): void {
		if (bps === this.last) {
			return;
		}
		this.last = bps;
		this.onDownlink(bps);
	}
}
