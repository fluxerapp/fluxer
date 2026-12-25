// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type Counter,
	type Histogram,
	type LabeledGauge,
	type LabeledHistogram,
	registerCounter,
	registerGauge,
	registerHistogram,
	registerLabeledGauge,
	registerLabeledHistogram,
} from '@fluxer/hono/src/middleware/Metrics';

interface Deferred {
	register(): void;
}

const waiting = new Set<Deferred>();
let registerOnCreate = false;

function track(metric: Deferred): void {
	if (registerOnCreate) metric.register();
	else waiting.add(metric);
}

export function registerDeferredMetrics(): void {
	registerOnCreate = true;
	for (const metric of waiting) metric.register();
	waiting.clear();
}

export class DeferredCounter {
	private counter: Counter | null = null;

	constructor(
		private readonly name: string,
		private readonly help: string,
	) {
		track(this);
	}

	register(): void {
		this.registered();
	}

	inc(labelKey = '', amount = 1): void {
		this.registered().inc(labelKey, amount);
	}

	private registered(): Counter {
		this.counter ??= registerCounter(this.name, this.help);
		return this.counter;
	}
}

export class DeferredHistogram {
	private histogram: Histogram | null = null;

	constructor(
		private readonly name: string,
		private readonly help: string,
		private readonly buckets: Array<number>,
	) {
		track(this);
	}

	register(): void {
		this.registered();
	}

	observe(value: number): void {
		this.registered().observe(value);
	}

	private registered(): Histogram {
		this.histogram ??= registerHistogram(this.name, this.help, this.buckets);
		return this.histogram;
	}
}

export class DeferredLabeledHistogram {
	private histogram: LabeledHistogram | null = null;

	constructor(
		private readonly name: string,
		private readonly help: string,
		private readonly buckets: Array<number>,
	) {
		track(this);
	}

	register(): void {
		this.registered();
	}

	observe(labelKey: string, value: number): void {
		this.registered().observe(labelKey, value);
	}

	private registered(): LabeledHistogram {
		this.histogram ??= registerLabeledHistogram(this.name, this.help, this.buckets);
		return this.histogram;
	}
}

export class DeferredLabeledGauge {
	private gauge: LabeledGauge | null = null;

	constructor(
		private readonly name: string,
		private readonly help: string,
	) {
		track(this);
	}

	register(): void {
		this.registered();
	}

	set(labelKey: string, value: number): void {
		this.registered().set(labelKey, value);
	}

	replace(values: ReadonlyMap<string, number>): void {
		this.registered().replace(values);
	}

	private registered(): LabeledGauge {
		this.gauge ??= registerLabeledGauge(this.name, this.help);
		return this.gauge;
	}
}

export class DeferredGauge {
	private shown = false;

	constructor(
		private readonly name: string,
		private readonly help: string,
		private readonly valueFn: () => number,
	) {
		track(this);
	}

	register(): void {
		if (this.shown) return;
		registerGauge(this.name, this.help, this.valueFn);
		this.shown = true;
	}
}
