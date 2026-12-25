// SPDX-License-Identifier: AGPL-3.0-or-later

export const WORKER_CACHE_PREFIX = 'fluxer';
export const APP_SHELL_BUILD_META_NAME = 'fluxer-build';
export const WORKER_NAVIGATION_CACHE_PREFIX = `${WORKER_CACHE_PREFIX}-navigation-`;

export function workerCacheNames(version: string): readonly [string, string, string] {
	return [
		`${WORKER_CACHE_PREFIX}-precache-${version}`,
		`${WORKER_NAVIGATION_CACHE_PREFIX}${version}`,
		`${WORKER_CACHE_PREFIX}-workers-${version}`,
	];
}

export function shouldDeleteWorkerCache(cacheName: string, expectedCaches: ReadonlySet<string>): boolean {
	return cacheName.startsWith(`${WORKER_CACHE_PREFIX}-`) && !expectedCaches.has(cacheName);
}
