// SPDX-License-Identifier: AGPL-3.0-or-later

import {DEFAULT_KV_TIMEOUT_MS, KV_BULK_COMMAND_TIMEOUT_MS, KV_COMMAND_TIMEOUT_MS} from '@fluxer/constants/src/Timeouts';

const DEFAULT_KV_POOL_SIZE = 4;

export interface IKVLogger {
	debug(obj: object, msg?: string): void;
	error(obj: object, msg?: string): void;
}

export type KVClientMode = 'standalone' | 'cluster';

export interface KVClientConfig {
	url: string;
	mode?: KVClientMode;
	timeoutMs?: number;
	commandTimeoutMs?: number;
	bulkCommandTimeoutMs?: number;
	poolSize?: number;
	logger?: IKVLogger;
}

export interface ResolvedKVClientConfig {
	url: string;
	mode: KVClientMode;
	timeoutMs: number;
	commandTimeoutMs: number;
	bulkCommandTimeoutMs: number;
	poolSize: number;
	logger: IKVLogger;
}

const noopLogger: IKVLogger = {
	debug() {},
	error() {},
};

export function resolveKVClientConfig(config: KVClientConfig | string): ResolvedKVClientConfig {
	const options: KVClientConfig = typeof config === 'string' ? {url: config} : config;
	return {
		url: normalizeUrl(options.url),
		mode: options.mode ?? 'standalone',
		timeoutMs: options.timeoutMs ?? DEFAULT_KV_TIMEOUT_MS,
		commandTimeoutMs: requirePositiveInteger('commandTimeoutMs', options.commandTimeoutMs ?? KV_COMMAND_TIMEOUT_MS),
		bulkCommandTimeoutMs: requirePositiveInteger(
			'bulkCommandTimeoutMs',
			options.bulkCommandTimeoutMs ?? KV_BULK_COMMAND_TIMEOUT_MS,
		),
		poolSize: requirePositiveInteger('poolSize', options.poolSize ?? DEFAULT_KV_POOL_SIZE),
		logger: options.logger ?? noopLogger,
	};
}

function requirePositiveInteger(name: string, value: number): number {
	if (!Number.isSafeInteger(value) || value < 1) {
		throw new Error(`KV client ${name} must be a positive integer`);
	}
	return value;
}

function normalizeUrl(url: string): string {
	const trimmed = url.trim();
	if (trimmed.length === 0) {
		throw new Error('KV client URL must not be empty');
	}
	const query = new URLSearchParams(trimmed.match(/^[^?#]*(\?[^#]*)/)?.[1]);
	if (query.has('stringNumbers')) {
		throw new Error('KV client URLs do not support stringNumbers; numeric replies are required');
	}
	return trimmed;
}
