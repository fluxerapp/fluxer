// SPDX-License-Identifier: AGPL-3.0-or-later

import {attachmentCacheKey, stripAttachmentSignature} from '@app/features/messaging/utils/AttachmentCdnUrl';
import {retainImage} from '@app/features/messaging/utils/ImageRetention';
import {
	freshRoundSpacingMs,
	MEDIA_RETRY_DELAYS_MS,
	MEDIA_RETRY_FRESH_ROUND_FAILURES,
	MEDIA_RETRY_FRESH_ROUNDS_MAX,
	mediaRetryDelayMs,
} from '@app/features/messaging/utils/MediaRetryConstants';
import {LRUCache} from 'lru-cache';

export interface CachedImageSize {
	width: number;
	height: number;
}

interface ImageSubscriber {
	onLoad: () => void;
	onError: (() => void) | undefined;
}

interface ImageCacheEntry {
	key: string;
	src: string;
	loaded: boolean;
	width: number;
	height: number;
	image: HTMLImageElement | null;
	subscribers: Set<ImageSubscriber>;
	failures: number;
	failedUntil: number;
	loadTimeoutId: number;
}

const MAX_CACHE_ENTRIES = 1000;
const MAX_IMAGE_SOURCE_LENGTH = 16 * 1024;
const MAX_PENDING_IMAGE_CALLBACKS_PER_LOAD = 256;
const IMAGE_LOAD_TIMEOUT_MS = 30_000;
const RECOVERY_WAKE_INTERVAL_MS = 1000;
const IMAGE_STUCK_FAILURES = 2;

interface RecoveryWaiter {
	onLoad: () => void;
	onStuck: (() => void) | undefined;
	element: (() => Element | null) | undefined;
}

interface ImageRecovery {
	readonly key: string;
	src: string;
	readonly waiters: Set<RecoveryWaiter>;
	timeoutId: number;
	cancelLoad: (() => void) | null;
}

export interface AwaitImageOptions {
	onStuck?: () => void;
	element?: () => Element | null;
}

const recoveries = new Map<string, ImageRecovery>();
const wakeListeners = new Set<(fresh: boolean) => void>();
let recoveryWakeListenersInstalled = false;
let lastWakeAt = Number.NEGATIVE_INFINITY;
let wakeTimerId = 0;
let wakePendingFresh = false;

const loadedPaths = new Map<string, number>();

interface FreshRoundBudget {
	rounds: number;
	notBefore: number;
}

const freshRoundBudgets = new LRUCache<string, FreshRoundBudget>({max: MAX_CACHE_ENTRIES});

const imageCache = new LRUCache<string, ImageCacheEntry>({
	max: MAX_CACHE_ENTRIES,
	disposeAfter: (entry: ImageCacheEntry) => {
		forgetLoadedPath(entry);
		abandonEntry(entry);
	},
});

function identityKey(src: string): string {
	return stripAttachmentSignature(src);
}

function pathKeyOf(entry: ImageCacheEntry): string | null {
	return attachmentCacheKey(entry.src);
}

function noteLoadedPath(entry: ImageCacheEntry): void {
	const path = pathKeyOf(entry);
	if (path !== null) loadedPaths.set(path, (loadedPaths.get(path) ?? 0) + 1);
}

function forgetLoadedPath(entry: ImageCacheEntry): void {
	if (!entry.loaded) return;
	const path = pathKeyOf(entry);
	if (path === null) return;
	const count = (loadedPaths.get(path) ?? 0) - 1;
	if (count > 0) loadedPaths.set(path, count);
	else loadedPaths.delete(path);
}

const imageSourceEncoder = new TextEncoder();

const acceptsImageSource = (src: string | null | undefined): src is string =>
	typeof src === 'string' &&
	src.length > 0 &&
	src.length <= MAX_IMAGE_SOURCE_LENGTH &&
	imageSourceEncoder.encode(src).byteLength <= MAX_IMAGE_SOURCE_LENGTH;

const isLoadedImage = (image: HTMLImageElement | null | undefined): image is HTMLImageElement =>
	image?.complete === true && image.naturalWidth > 0;

const imageHasSource = (image: HTMLImageElement, src: string): boolean => {
	if (image.currentSrc.length > 0) {
		try {
			return image.currentSrc === new URL(src, image.ownerDocument.baseURI).href;
		} catch {
			return image.currentSrc === src;
		}
	}
	if (image.getAttribute('src') === src) return true;
	return image.src === src;
};

const isCoolingDown = (entry: ImageCacheEntry): boolean => entry.failedUntil > Date.now();

const hasGivenUp = (entry: ImageCacheEntry): boolean => entry.failedUntil === Number.POSITIVE_INFINITY;

const isLoadInFlight = (entry: ImageCacheEntry): boolean => entry.image != null;

export function isOnScreen(element: Element): boolean {
	const view = element.ownerDocument.defaultView;
	if (!element.isConnected || view == null || element.ownerDocument.visibilityState === 'hidden') return false;
	const rect = element.getBoundingClientRect();
	if (rect.width === 0 && rect.height === 0) return false;
	return rect.bottom > 0 && rect.right > 0 && rect.top < view.innerHeight && rect.left < view.innerWidth;
}

function detachImageLoad(entry: ImageCacheEntry): void {
	if (entry.loadTimeoutId !== 0) {
		window.clearTimeout(entry.loadTimeoutId);
		entry.loadTimeoutId = 0;
	}
	if (entry.image != null) {
		entry.image.onload = null;
		entry.image.onerror = null;
		entry.image = null;
	}
}

function runCallbacks(callbacks: ReadonlyArray<() => void>): void {
	const failures: Array<unknown> = [];
	for (const callback of callbacks) {
		try {
			callback();
		} catch (error) {
			failures.push(error);
		}
	}
	if (failures.length > 0) throw new AggregateError(failures, 'Image load callbacks failed');
}

function notifySubscribers(entry: ImageCacheEntry, loaded: boolean): void {
	const subscribers = [...entry.subscribers];
	entry.subscribers.clear();
	runCallbacks(subscribers.map((subscriber) => (loaded ? subscriber.onLoad : (subscriber.onError ?? (() => {})))));
}

function abandonEntry(entry: ImageCacheEntry): void {
	detachImageLoad(entry);
	notifySubscribers(entry, false);
}

function failEntry(entry: ImageCacheEntry): void {
	entry.failures += 1;
	const delay = mediaRetryDelayMs(entry.failures);
	entry.failedUntil = delay === null ? Number.POSITIVE_INFINITY : Date.now() + delay;
	abandonEntry(entry);
}

function settleLoaded(entry: ImageCacheEntry, image: HTMLImageElement): void {
	retainImage(image);
	detachImageLoad(entry);
	if (!entry.loaded) noteLoadedPath(entry);
	const recovered = entry.failures > 0;
	entry.loaded = true;
	entry.width = image.naturalWidth;
	entry.height = image.naturalHeight;
	entry.failures = 0;
	entry.failedUntil = 0;
	freshRoundBudgets.delete(entry.key);
	try {
		notifySubscribers(entry, true);
	} finally {
		resolveRecovery(entry.key);
		if (recovered) wakeRecoveries(false);
	}
}

function startImageLoad(entry: ImageCacheEntry): void {
	const image = new Image();
	image.decoding = 'async';
	entry.image = image;
	entry.loadTimeoutId = window.setTimeout(() => {
		entry.loadTimeoutId = 0;
		failEntry(entry);
	}, IMAGE_LOAD_TIMEOUT_MS);
	image.onload = () => {
		detachImageLoad(entry);
		if (isLoadedImage(image)) settleLoaded(entry, image);
		else failEntry(entry);
	};
	image.onerror = () => {
		detachImageLoad(entry);
		failEntry(entry);
	};
	image.src = entry.src;
}

function createEntry(src: string): ImageCacheEntry {
	const entry: ImageCacheEntry = {
		key: identityKey(src),
		src,
		loaded: false,
		width: 0,
		height: 0,
		image: null,
		subscribers: new Set(),
		failures: 0,
		failedUntil: 0,
		loadTimeoutId: 0,
	};
	imageCache.set(entry.key, entry);
	return entry;
}

function entryFor(src: string): ImageCacheEntry | undefined {
	return imageCache.get(identityKey(src));
}

function peekEntry(src: string): ImageCacheEntry | undefined {
	return imageCache.peek(identityKey(src));
}

function rejectImageLoad(onError: (() => void) | undefined): () => void {
	if (onError) onError();
	return () => {};
}

export function hasImage(src: string | null | undefined): boolean {
	if (!acceptsImageSource(src)) return false;
	const entry = entryFor(src);
	return entry?.loaded === true && entry.src === src;
}

export function loadedSrcFor(src: string | null | undefined): string | null {
	if (!acceptsImageSource(src)) return null;
	const entry = entryFor(src);
	return entry?.loaded === true ? entry.src : null;
}

export function hasLoadedImageAtPath(src: string): boolean {
	const path = attachmentCacheKey(src);
	return path !== null && loadedPaths.has(path);
}

export function hasFailedImage(src: string | null | undefined): boolean {
	if (!acceptsImageSource(src)) return false;
	const entry = peekEntry(src);
	return entry != null && entry.src === src && isCoolingDown(entry);
}

export function getImageSize(src: string | null | undefined): CachedImageSize | undefined {
	if (!acceptsImageSource(src)) return undefined;
	const entry = entryFor(src);
	if (entry == null || !entry.loaded || entry.width <= 0 || entry.height <= 0) return undefined;
	return {width: entry.width, height: entry.height};
}

export function rememberImage(src: string | null | undefined, image: HTMLImageElement): void {
	if (!acceptsImageSource(src) || !imageHasSource(image, src) || !isLoadedImage(image)) return;
	const entry = entryFor(src) ?? createEntry(src);
	if (entry.loaded) return;
	entry.src = src;
	settleLoaded(entry, image);
}

export function loadImage(src: string | null | undefined, onLoad: () => void, onError?: () => void): () => void {
	if (!acceptsImageSource(src)) return rejectImageLoad(onError);
	const cached = entryFor(src);
	if (cached?.loaded === true) {
		onLoad();
		return () => {};
	}
	if (cached != null && cached.src !== src && !isLoadInFlight(cached)) {
		cached.failures = 0;
		cached.failedUntil = 0;
	}
	if (cached != null && (isCoolingDown(cached) || cached.subscribers.size >= MAX_PENDING_IMAGE_CALLBACKS_PER_LOAD)) {
		return rejectImageLoad(onError);
	}
	const entry = cached ?? createEntry(src);
	const subscriber: ImageSubscriber = {onLoad, onError};
	entry.subscribers.add(subscriber);
	if (!isLoadInFlight(entry)) {
		entry.src = src;
		entry.failedUntil = 0;
		startImageLoad(entry);
	}
	return () => {
		entry.subscribers.delete(subscriber);
	};
}

export function reportImageError(src: string | null | undefined): void {
	if (!acceptsImageSource(src)) return;
	const entry = entryFor(src) ?? createEntry(src);
	if (isLoadInFlight(entry) || isCoolingDown(entry)) return;
	forgetLoadedPath(entry);
	entry.loaded = false;
	entry.width = 0;
	entry.height = 0;
	failEntry(entry);
}

export function awaitImage(
	src: string | null | undefined,
	onLoad: () => void,
	options: AwaitImageOptions = {},
): () => void {
	if (!acceptsImageSource(src)) return () => {};
	if (hasImage(src)) {
		onLoad();
		return () => {};
	}
	const recovery = recoveries.get(identityKey(src)) ?? createRecovery(src);
	recovery.src = src;
	const waiter: RecoveryWaiter = {onLoad, onStuck: options.onStuck, element: options.element};
	recovery.waiters.add(waiter);
	const entry = imageCache.peek(recovery.key);
	if (entry != null && hasGivenUp(entry) && entry.failures >= IMAGE_STUCK_FAILURES) options.onStuck?.();
	if (recovery.timeoutId === 0 && recovery.cancelLoad == null) attemptRecovery(recovery);
	return () => {
		recovery.waiters.delete(waiter);
		if (recovery.waiters.size === 0) stopRecovery(recovery);
	};
}

function createRecovery(src: string): ImageRecovery {
	installRecoveryWakeListeners();
	const recovery: ImageRecovery = {key: identityKey(src), src, waiters: new Set(), timeoutId: 0, cancelLoad: null};
	recoveries.set(recovery.key, recovery);
	return recovery;
}

function clearRecoveryWork(recovery: ImageRecovery): void {
	if (recovery.timeoutId !== 0) {
		window.clearTimeout(recovery.timeoutId);
		recovery.timeoutId = 0;
	}
	const cancelLoad = recovery.cancelLoad;
	recovery.cancelLoad = null;
	cancelLoad?.();
}

function stopRecovery(recovery: ImageRecovery): void {
	clearRecoveryWork(recovery);
	if (recoveries.get(recovery.key) === recovery) recoveries.delete(recovery.key);
}

function resolveRecovery(key: string): void {
	const recovery = recoveries.get(key);
	if (recovery == null) return;
	const waiters = [...recovery.waiters];
	recovery.waiters.clear();
	stopRecovery(recovery);
	runCallbacks(waiters.map((waiter) => waiter.onLoad));
}

function reportStuck(recovery: ImageRecovery): void {
	const entry = imageCache.peek(recovery.key);
	if (entry == null || entry.failures < IMAGE_STUCK_FAILURES) return;
	const callbacks: Array<() => void> = [];
	for (const waiter of recovery.waiters) if (waiter.onStuck) callbacks.push(waiter.onStuck);
	runCallbacks(callbacks);
}

function scheduleRecovery(recovery: ImageRecovery): void {
	if (recoveries.get(recovery.key) !== recovery) return;
	const entry = imageCache.peek(recovery.key);
	if (entry != null && hasGivenUp(entry)) return;
	const delay = entry != null && isCoolingDown(entry) ? entry.failedUntil - Date.now() : MEDIA_RETRY_DELAYS_MS[0];
	recovery.timeoutId = window.setTimeout(() => {
		recovery.timeoutId = 0;
		attemptRecovery(recovery);
	}, delay);
}

function attemptRecovery(recovery: ImageRecovery): void {
	clearRecoveryWork(recovery);
	if (hasImage(recovery.src)) {
		resolveRecovery(recovery.key);
		return;
	}
	const entry = imageCache.peek(recovery.key);
	if (entry != null && isCoolingDown(entry)) {
		scheduleRecovery(recovery);
		return;
	}
	let settled = false;
	const cancelLoad = loadImage(
		recovery.src,
		() => {
			settled = true;
		},
		() => {
			settled = true;
			recovery.cancelLoad = null;
			scheduleRecovery(recovery);
			reportStuck(recovery);
		},
	);
	if (!settled) recovery.cancelLoad = cancelLoad;
}

function isRecoveryOnScreen(recovery: ImageRecovery): boolean {
	for (const waiter of recovery.waiters) {
		const element = waiter.element?.();
		if (waiter.element == null || (element != null && isOnScreen(element))) return true;
	}
	return false;
}

export function claimFreshRound(src: string): boolean {
	const key = identityKey(src);
	const now = Date.now();
	const budget = freshRoundBudgets.get(key) ?? {rounds: 0, notBefore: 0};
	if (budget.rounds >= MEDIA_RETRY_FRESH_ROUNDS_MAX || now < budget.notBefore) return false;
	freshRoundBudgets.set(key, {rounds: budget.rounds + 1, notBefore: now + freshRoundSpacingMs(budget.rounds)});
	return true;
}

export function forgetFreshRounds(src: string): void {
	freshRoundBudgets.delete(identityKey(src));
}

function grantFreshRounds(): void {
	for (const recovery of [...recoveries.values()]) {
		if (!isRecoveryOnScreen(recovery)) continue;
		if (!claimFreshRound(recovery.src)) continue;
		const entry = imageCache.peek(recovery.key);
		if (entry != null) entry.failures = Math.min(entry.failures, MEDIA_RETRY_FRESH_ROUND_FAILURES);
		if (recovery.cancelLoad != null) continue;
		if (entry != null) entry.failedUntil = 0;
		attemptRecovery(recovery);
	}
	runCallbacks([...wakeListeners].map((listener) => () => listener(true)));
}

function wakeRecoveries(fresh: boolean): void {
	wakePendingFresh ||= fresh;
	const wait = lastWakeAt + RECOVERY_WAKE_INTERVAL_MS - Date.now();
	if (wait > 0) {
		if (wakeTimerId === 0) {
			wakeTimerId = window.setTimeout(() => {
				wakeTimerId = 0;
				wakeRecoveries(false);
			}, wait);
		}
		return;
	}
	lastWakeAt = Date.now();
	const grant = wakePendingFresh;
	wakePendingFresh = false;
	if (grant) grantFreshRounds();
	else expediteRecoveries();
}

function expediteRecoveries(): void {
	for (const recovery of [...recoveries.values()]) {
		if (recovery.cancelLoad != null) continue;
		const entry = imageCache.peek(recovery.key);
		if (entry == null || hasGivenUp(entry)) continue;
		entry.failedUntil = 0;
		attemptRecovery(recovery);
	}
	runCallbacks([...wakeListeners].map((listener) => () => listener(false)));
}

function installRecoveryWakeListeners(): void {
	if (recoveryWakeListenersInstalled || typeof window === 'undefined') return;
	recoveryWakeListenersInstalled = true;
	window.addEventListener('online', () => wakeRecoveries(true));
	onNetworkChange(() => wakeRecoveries(false));
	document.addEventListener('visibilitychange', () => {
		if (document.visibilityState === 'visible') wakeRecoveries(true);
	});
}

export function onRecoveryWake(listener: (fresh: boolean) => void): () => void {
	installRecoveryWakeListeners();
	wakeListeners.add(listener);
	return () => {
		wakeListeners.delete(listener);
	};
}

export function onNetworkChange(listener: () => void): void {
	const connection = (navigator as Navigator & {connection?: EventTarget}).connection;
	connection?.addEventListener('change', listener);
}

export function pinImage(src: string | null | undefined): () => void {
	return loadImage(src, () => {});
}

export function warmImage(src: string | null | undefined): void {
	loadImage(src, () => {});
}
