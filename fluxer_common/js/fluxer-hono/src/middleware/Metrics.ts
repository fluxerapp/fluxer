// SPDX-License-Identifier: AGPL-3.0-or-later

import {monitorEventLoopDelay} from 'node:perf_hooks';
import {CLIENT_CLOSED_REQUEST_STATUS, isRequestBodyAborted} from '@fluxer/errors/src/error_handling/ClientAbort';
import {resolveRoutePattern} from '@fluxer/errors/src/error_handling/RoutePattern';
import {isLoopbackIpAddress} from '@fluxer/ip_utils/src/IpAddress';
import type {HttpBindings} from '@hono/node-server';
import {type Context, type Handler, Hono, type MiddlewareHandler} from 'hono';

const SKIP_PATHS = new Set(['/_health', '/_healthz', '/_metrics']);

function isLoopbackPeer(env: unknown): boolean {
	const remoteAddress = (env as Partial<HttpBindings> | null | undefined)?.incoming?.socket?.remoteAddress;
	if (typeof remoteAddress !== 'string' || remoteAddress === '') {
		return false;
	}
	return isLoopbackIpAddress(remoteAddress);
}

const DEFAULT_BUCKETS = [0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10];
const SLOW_REQUEST_SECONDS = 5;

const REQUEST_METRICS_CLASSES = ['interactive', 'upload', 'attachments', 'aborted'] as const;
type RequestMetricsClass = (typeof REQUEST_METRICS_CLASSES)[number];

const requestMetricsClasses = new WeakMap<Context, RequestMetricsClass>();

export function setRequestMetricsClass(c: Context, requestClass: RequestMetricsClass): void {
	requestMetricsClasses.set(c, requestClass);
}

function resolveRequestMetricsClass(c: Context): RequestMetricsClass {
	if (c.res.status === CLIENT_CLOSED_REQUEST_STATUS || isRequestBodyAborted(c)) {
		return 'aborted';
	}
	return requestMetricsClasses.get(c) ?? 'interactive';
}

function escapeLabelValue(value: string): string {
	return value.replace(/\\/g, '\\\\').replace(/"/g, '\\"').replace(/\n/g, '\\n');
}

function statusClass(status: number): string {
	if (status < 200) return '1xx';
	if (status < 300) return '2xx';
	if (status < 400) return '3xx';
	if (status < 500) return '4xx';
	return '5xx';
}

export class Counter {
	private labels = new Map<string, number>();

	inc(labelKey: string = '', amount = 1): void {
		this.labels.set(labelKey, (this.labels.get(labelKey) ?? 0) + amount);
	}

	render(name: string, help: string): string {
		const lines: Array<string> = [];
		lines.push(`# HELP ${name} ${help}`);
		lines.push(`# TYPE ${name} counter`);
		if (this.labels.size === 0) {
			lines.push(`${name} 0`);
		} else {
			for (const [key, value] of this.labels) {
				if (key === '') {
					lines.push(`${name} ${value}`);
				} else {
					lines.push(`${name}{${key}} ${value}`);
				}
			}
		}
		return lines.join('\n');
	}
}

export class Histogram {
	private readonly buckets: Array<number>;
	private readonly counts: Array<number>;
	private sum = 0;
	private count = 0;

	constructor(buckets: Array<number>) {
		this.buckets = [...buckets].sort((a, b) => a - b);
		this.counts = new Array<number>(this.buckets.length).fill(0);
	}

	observe(value: number): void {
		this.sum += value;
		this.count += 1;
		for (let i = 0; i < this.buckets.length; i++) {
			if (value <= this.buckets[i]) {
				this.counts[i] += 1;
			}
		}
	}

	render(name: string, help: string): string {
		return [`# HELP ${name} ${help}`, `# TYPE ${name} histogram`, this.renderSamples(name)].join('\n');
	}

	renderSamples(name: string, labelKey = ''): string {
		const prefix = labelKey === '' ? '' : `${labelKey},`;
		const suffix = labelKey === '' ? '' : `{${labelKey}}`;
		const lines: Array<string> = [];
		for (let i = 0; i < this.buckets.length; i++) {
			lines.push(`${name}_bucket{${prefix}le="${this.buckets[i]}"} ${this.counts[i]}`);
		}
		lines.push(`${name}_bucket{${prefix}le="+Inf"} ${this.count}`);
		lines.push(`${name}_sum${suffix} ${this.sum}`);
		lines.push(`${name}_count${suffix} ${this.count}`);
		return lines.join('\n');
	}
}

class ClassedHistogram {
	private readonly histograms = new Map<RequestMetricsClass, Histogram>(
		REQUEST_METRICS_CLASSES.map((requestClass) => [requestClass, new Histogram(DEFAULT_BUCKETS)]),
	);

	observe(requestClass: RequestMetricsClass, value: number): void {
		this.histograms.get(requestClass)!.observe(value);
	}

	render(name: string, help: string): string {
		const lines = [`# HELP ${name} ${help}`, `# TYPE ${name} histogram`];
		for (const [requestClass, histogram] of this.histograms) {
			lines.push(histogram.renderSamples(name, `class="${requestClass}"`));
		}
		return lines.join('\n');
	}
}

export class LabeledHistogram {
	private readonly series = new Map<string, Histogram>();

	constructor(private readonly buckets: Array<number>) {}

	observe(labelKey: string, value: number): void {
		let histogram = this.series.get(labelKey);
		if (histogram === undefined) {
			histogram = new Histogram(this.buckets);
			this.series.set(labelKey, histogram);
		}
		histogram.observe(value);
	}

	render(name: string, help: string): string {
		const lines = [`# HELP ${name} ${help}`, `# TYPE ${name} histogram`];
		for (const [labelKey, histogram] of this.series) {
			lines.push(histogram.renderSamples(name, labelKey));
		}
		return lines.join('\n');
	}
}

export class Gauge {
	private valueFn: () => number;

	constructor(valueFn: () => number) {
		this.valueFn = valueFn;
	}

	render(name: string, help: string): string {
		const lines: Array<string> = [];
		lines.push(`# HELP ${name} ${help}`);
		lines.push(`# TYPE ${name} gauge`);
		lines.push(`${name} ${this.valueFn()}`);
		return lines.join('\n');
	}
}

export class LabeledGauge {
	private labels = new Map<string, number>();

	set(labelKey: string, value: number): void {
		this.labels.set(labelKey, value);
	}

	replace(values: ReadonlyMap<string, number>): void {
		this.labels = new Map(values);
	}

	render(name: string, help: string): string {
		const lines: Array<string> = [];
		lines.push(`# HELP ${name} ${help}`);
		lines.push(`# TYPE ${name} gauge`);
		for (const [key, value] of this.labels) {
			lines.push(key === '' ? `${name} ${value}` : `${name}{${key}} ${value}`);
		}
		return lines.join('\n');
	}
}

const registeredSections = new Set<() => string>();

export function registerMetricsSection(render: () => string): () => void {
	registeredSections.add(render);
	return () => {
		registeredSections.delete(render);
	};
}

function renderRegisteredSections(): Array<string> {
	const rendered: Array<string> = [];
	for (const render of registeredSections) {
		const text = render().trim();
		if (text !== '') rendered.push(text);
	}
	return rendered;
}

interface RegisteredMetric {
	help: string;
	metric: Counter | Histogram | LabeledHistogram | Gauge | LabeledGauge;
}

const registeredMetrics = new Map<string, RegisteredMetric>();

function register<T extends Counter | Histogram | LabeledHistogram | Gauge | LabeledGauge>(
	name: string,
	help: string,
	create: () => T,
	kind: new (...args: Array<never>) => T,
): T {
	const existing = registeredMetrics.get(name);
	if (existing !== undefined) {
		if (!(existing.metric instanceof kind)) {
			throw new Error(`metric ${name} is already registered with another type`);
		}
		return existing.metric;
	}
	const metric = create();
	registeredMetrics.set(name, {help, metric});
	return metric;
}

export function registerCounter(name: string, help: string): Counter {
	return register(name, help, () => new Counter(), Counter);
}

export function registerHistogram(name: string, help: string, buckets: Array<number> = DEFAULT_BUCKETS): Histogram {
	return register(name, help, () => new Histogram(buckets), Histogram);
}

export function registerLabeledHistogram(
	name: string,
	help: string,
	buckets: Array<number> = DEFAULT_BUCKETS,
): LabeledHistogram {
	return register(name, help, () => new LabeledHistogram(buckets), LabeledHistogram);
}

export function registerGauge(name: string, help: string, valueFn: () => number): Gauge {
	return register(name, help, () => new Gauge(valueFn), Gauge);
}

export function registerLabeledGauge(name: string, help: string): LabeledGauge {
	return register(name, help, () => new LabeledGauge(), LabeledGauge);
}

function renderRegisteredMetrics(): Array<string> {
	return [...registeredMetrics].map(([name, {help, metric}]) => metric.render(name, help));
}

const METRICS_CONTENT_TYPE = 'text/plain; version=0.0.4; charset=utf-8';

type MetricsRenderer = () => string;

function renderMetricsText(sections: Array<string>): string {
	return `${[...sections, ...renderRegisteredMetrics()].join('\n\n')}\n`;
}

function metricsResponse(c: Context, body: string): Response {
	return c.text(body, 200, {'Content-Type': METRICS_CONTENT_TYPE});
}

function createLoopbackMetricsHandler(render: MetricsRenderer): Handler {
	return (c) => {
		if (!isLoopbackPeer(c.env)) {
			return c.text('FORBIDDEN', 403, {'Content-Type': 'text/plain'});
		}
		return metricsResponse(c, render());
	};
}

export function renderRegisteredMetricsText(): string {
	return renderMetricsText([]);
}

export function createMetricsPortApp(render: MetricsRenderer): Hono {
	const app = new Hono();
	app.get('/_metrics', (c) => metricsResponse(c, render()));
	return app;
}

interface MetricsState {
	requestsTotal: Counter;
	errorsTotal: Counter;
	slowRequestsTotal: Counter;
	requestDuration: ClassedHistogram;
	uptime: Gauge;
}

interface MetricsResult {
	middleware: MiddlewareHandler;
	metricsHandler: Handler;
	renderMetrics: MetricsRenderer;
	state: MetricsState;
}

function renderEventLoopDelay(name: string, delay: ReturnType<typeof monitorEventLoopDelay>): string {
	const lines = [`# HELP ${name} Event loop delay since the previous scrape, by quantile`, `# TYPE ${name} gauge`];
	for (const quantile of [0.5, 0.99, 1]) {
		lines.push(`${name}{quantile="${quantile}"} ${delay.count === 0 ? 0 : delay.percentile(quantile * 100) / 1e9}`);
	}
	delay.reset();
	return lines.join('\n');
}

export function createMetricsMiddleware(serviceName: string): MetricsResult {
	const prefix = `fluxer_${serviceName}`;
	const startTime = performance.now();

	const requestsTotal = new Counter();
	const errorsTotal = new Counter();
	const slowRequestsTotal = new Counter();
	const requestDuration = new ClassedHistogram();
	const uptime = new Gauge(() => (performance.now() - startTime) / 1000);
	const eventLoopDelay = monitorEventLoopDelay({resolution: 10});
	eventLoopDelay.enable();

	const state: MetricsState = {requestsTotal, errorsTotal, slowRequestsTotal, requestDuration, uptime};

	const middleware: MiddlewareHandler = async (c, next) => {
		if (SKIP_PATHS.has(c.req.path)) {
			await next();
			return;
		}

		const start = performance.now();
		await next();
		const durationSeconds = (performance.now() - start) / 1000;

		const method = c.req.method;
		const status = c.res.status;
		const cls = statusClass(status);

		const requestClass = resolveRequestMetricsClass(c);

		requestsTotal.inc(`method="${method}",status="${cls}"`);
		requestDuration.observe(requestClass, durationSeconds);
		if (durationSeconds > SLOW_REQUEST_SECONDS) {
			const route = escapeLabelValue(resolveRoutePattern(c));
			slowRequestsTotal.inc(`method="${method}",route="${route}",class="${requestClass}"`);
		}

		if (status >= 500) {
			errorsTotal.inc(`method="${method}"`);
		}
	};

	const renderMetrics: MetricsRenderer = () =>
		renderMetricsText([
			requestsTotal.render(`${prefix}_http_requests_total`, 'Total HTTP requests'),
			requestDuration.render(`${prefix}_http_request_duration_seconds`, 'HTTP request duration in seconds'),
			errorsTotal.render(`${prefix}_http_errors_total`, 'Total HTTP 5xx errors'),
			slowRequestsTotal.render(
				`${prefix}_http_slow_requests_total`,
				`HTTP requests that took longer than ${SLOW_REQUEST_SECONDS} seconds`,
			),
			uptime.render(`${prefix}_uptime_seconds`, 'Process uptime in seconds'),
			renderEventLoopDelay(`${prefix}_event_loop_delay_seconds`, eventLoopDelay),
			...renderRegisteredSections(),
		]);
	const metricsHandler = createLoopbackMetricsHandler(renderMetrics);

	return {middleware, metricsHandler, renderMetrics, state};
}
