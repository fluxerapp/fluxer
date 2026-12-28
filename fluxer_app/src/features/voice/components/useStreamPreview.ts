// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {http} from '@app/features/platform/transport/RestTransport';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {parseStreamKey} from '@app/features/voice/components/StreamKeys';
import {fluxerVoicePrivacy} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {
	STREAM_PREVIEW_CONTENT_TYPE_JPEG,
	STREAM_PREVIEW_INITIAL_UPLOAD_INTERVAL_MS,
	STREAM_PREVIEW_INITIAL_UPLOAD_MAX_ATTEMPTS,
	STREAM_PREVIEW_REFRESH_INTERVAL_MS,
} from '@fluxer/constants/src/StreamConstants';
import {
	STREAM_PREVIEW_E2EE_CONTENT_TYPE,
	type StreamPreviewBinding,
	type StreamPreviewOpener,
	viewStreamPreview,
} from '@fluxer/voice_client/policy';
import {useMemo, useSyncExternalStore} from 'react';

const logger = new Logger('useStreamPreview');
const PREVIEW_CACHE_MAX = 24;
const PREVIEW_ACCEPT = `${STREAM_PREVIEW_E2EE_CONTENT_TYPE}, ${STREAM_PREVIEW_CONTENT_TYPE_JPEG}`;

type StreamPreviewTimerHandle = number | NodeJS.Timeout;

type StreamPreviewStatus = 'inactive' | 'idle' | 'loading' | 'ready' | 'missing' | 'locked' | 'error';

export interface StreamPreviewState {
	previewUrl: string | null;
	isPreviewLoading: boolean;
	previewStatus: StreamPreviewStatus;
	isPreviewUnavailable: boolean;
	isPreviewLocked: boolean;
}

interface PreviewRecord {
	streamKey: string;
	status: Exclude<StreamPreviewStatus, 'inactive'>;
	url: string | null;
	fetchedAt: number;
	missingAttemptCount: number;
	lockedAttemptCount: number;
	nextFetchAt: number;
	lastUsedAt: number;
	promise: Promise<void> | null;
	timerId: StreamPreviewTimerHandle | null;
	timerTargetAt: number;
	subscribers: Set<() => void>;
}

const isCacheFresh = (fetchedAt: number) => Date.now() - fetchedAt < STREAM_PREVIEW_REFRESH_INTERVAL_MS;

const INACTIVE_PREVIEW_STATE: StreamPreviewState = {
	previewUrl: null,
	isPreviewLoading: false,
	previewStatus: 'inactive',
	isPreviewUnavailable: true,
	isPreviewLocked: false,
};

const previewRecords = new Map<string, PreviewRecord>();

function createPreviewRecord(streamKey: string): PreviewRecord {
	return {
		streamKey,
		status: 'idle',
		url: null,
		fetchedAt: 0,
		missingAttemptCount: 0,
		lockedAttemptCount: 0,
		nextFetchAt: 0,
		lastUsedAt: Date.now(),
		promise: null,
		timerId: null,
		timerTargetAt: 0,
		subscribers: new Set(),
	};
}

function getPreviewRecord(streamKey: string): PreviewRecord {
	let record = previewRecords.get(streamKey);
	if (!record) {
		record = createPreviewRecord(streamKey);
		previewRecords.set(streamKey, record);
	}
	record.lastUsedAt = Date.now();
	return record;
}

function clearPreviewTimer(record: PreviewRecord): void {
	if (record.timerId !== null) {
		clearTimeout(record.timerId);
		record.timerId = null;
		record.timerTargetAt = 0;
	}
}

function clearPreviewUrl(record: PreviewRecord): void {
	if (!record.url) return;
	URL.revokeObjectURL(record.url);
	record.url = null;
}

function prunePreviewRecords(): void {
	for (const [streamKey, record] of previewRecords) {
		if (record.subscribers.size === 0 && record.promise === null && record.url === null) {
			clearPreviewTimer(record);
			previewRecords.delete(streamKey);
		}
	}
	const recordsWithUrls = Array.from(previewRecords.values()).filter((record) => record.url !== null);
	if (recordsWithUrls.length <= PREVIEW_CACHE_MAX) return;
	recordsWithUrls.sort((a, b) => a.lastUsedAt - b.lastUsedAt);
	let urlRecordCount = recordsWithUrls.length;
	for (const record of recordsWithUrls) {
		if (urlRecordCount <= PREVIEW_CACHE_MAX) break;
		if (record.subscribers.size > 0) continue;
		clearPreviewUrl(record);
		record.status = 'idle';
		record.fetchedAt = 0;
		urlRecordCount -= 1;
		if (record.promise === null) {
			previewRecords.delete(record.streamKey);
		}
	}
}

function notifyPreviewRecord(record: PreviewRecord): void {
	for (const subscriber of record.subscribers) {
		subscriber();
	}
}

function getPreviewRecordState(record: PreviewRecord): StreamPreviewState {
	const isMissingDuringInitialRetry =
		record.status === 'missing' &&
		record.url === null &&
		record.missingAttemptCount < STREAM_PREVIEW_INITIAL_UPLOAD_MAX_ATTEMPTS;
	return {
		previewUrl: record.url,
		isPreviewLoading: record.status === 'loading' || isMissingDuringInitialRetry,
		previewStatus: record.status,
		isPreviewUnavailable:
			record.url === null && (record.status === 'missing' || record.status === 'locked' || record.status === 'error'),
		isPreviewLocked: record.url === null && record.status === 'locked',
	};
}

function isSamePreviewState(a: StreamPreviewState, b: StreamPreviewState): boolean {
	return (
		a.previewUrl === b.previewUrl &&
		a.isPreviewLoading === b.isPreviewLoading &&
		a.previewStatus === b.previewStatus &&
		a.isPreviewUnavailable === b.isPreviewUnavailable &&
		a.isPreviewLocked === b.isPreviewLocked
	);
}

const IDLE_PREVIEW_STATE: StreamPreviewState = {
	previewUrl: null,
	isPreviewLoading: false,
	previewStatus: 'idle',
	isPreviewUnavailable: false,
	isPreviewLocked: false,
};

const previewRecordSnapshots = new WeakMap<PreviewRecord, StreamPreviewState>();

function readPreviewSnapshot(streamKey: string): StreamPreviewState {
	const record = previewRecords.get(streamKey);
	if (record === undefined) return IDLE_PREVIEW_STATE;
	const previous = previewRecordSnapshots.get(record) ?? IDLE_PREVIEW_STATE;
	const next = getPreviewRecordState(record);
	if (isSamePreviewState(previous, next)) return previous;
	previewRecordSnapshots.set(record, next);
	return next;
}

function schedulePreviewFetch(record: PreviewRecord, delayMs: number): void {
	if (record.subscribers.size === 0) return;
	const delay = Math.max(0, delayMs);
	const targetAt = Date.now() + delay;
	if (record.timerId !== null && record.timerTargetAt <= targetAt) return;
	clearPreviewTimer(record);
	record.timerTargetAt = targetAt;
	record.timerId = setTimeout(() => {
		record.timerId = null;
		record.timerTargetAt = 0;
		void fetchPreviewRecord(record);
	}, delay);
}

function scheduleNextPreviewFetch(record: PreviewRecord): void {
	if (record.subscribers.size === 0) return;
	const now = Date.now();
	if (record.status === 'ready' && record.fetchedAt > 0) {
		schedulePreviewFetch(record, Math.max(0, record.fetchedAt + STREAM_PREVIEW_REFRESH_INTERVAL_MS - now));
		return;
	}
	if (record.nextFetchAt > 0) {
		schedulePreviewFetch(record, Math.max(0, record.nextFetchAt - now));
		return;
	}
	schedulePreviewFetch(record, 0);
}

function markPreviewReady(record: PreviewRecord, url: string, contentType: string): void {
	clearPreviewUrl(record);
	record.url = url;
	record.status = 'ready';
	record.fetchedAt = Date.now();
	record.nextFetchAt = record.fetchedAt + STREAM_PREVIEW_REFRESH_INTERVAL_MS;
	record.missingAttemptCount = 0;
	record.lockedAttemptCount = 0;
	record.lastUsedAt = record.fetchedAt;
	logger.debug('useStreamPreview: preview ready', {
		contentType,
		streamKey: record.streamKey,
	});
	notifyPreviewRecord(record);
	prunePreviewRecords();
}

function markPreviewMissing(record: PreviewRecord, status: number | null): void {
	clearPreviewUrl(record);
	const now = Date.now();
	record.status = 'missing';
	record.fetchedAt = now;
	record.lastUsedAt = now;
	record.missingAttemptCount += 1;
	const shouldFastRetry = record.missingAttemptCount < STREAM_PREVIEW_INITIAL_UPLOAD_MAX_ATTEMPTS;
	record.nextFetchAt =
		now + (shouldFastRetry ? STREAM_PREVIEW_INITIAL_UPLOAD_INTERVAL_MS : STREAM_PREVIEW_REFRESH_INTERVAL_MS);
	logger.debug('useStreamPreview: preview missing', {
		attempt: record.missingAttemptCount,
		nextFetchInMs: record.nextFetchAt - now,
		status,
		streamKey: record.streamKey,
	});
	notifyPreviewRecord(record);
	prunePreviewRecords();
}

function markPreviewLocked(record: PreviewRecord): void {
	const now = Date.now();
	record.status = record.url === null ? 'locked' : 'ready';
	record.fetchedAt = 0;
	record.lastUsedAt = now;
	record.lockedAttemptCount += 1;
	const shouldFastRetry = record.lockedAttemptCount < STREAM_PREVIEW_INITIAL_UPLOAD_MAX_ATTEMPTS;
	record.nextFetchAt =
		now + (shouldFastRetry ? STREAM_PREVIEW_INITIAL_UPLOAD_INTERVAL_MS : STREAM_PREVIEW_REFRESH_INTERVAL_MS);
	logger.debug('useStreamPreview: preview sealed for a group this client is not in', {
		attempt: record.lockedAttemptCount,
		streamKey: record.streamKey,
	});
	notifyPreviewRecord(record);
}

function previewOpening(streamKey: string): {opener: StreamPreviewOpener | null; binding: StreamPreviewBinding | null} {
	const parsed = parseStreamKey(streamKey);
	const engine = VoiceRuntime.engine;
	if (engine === null || parsed?.channelId == null || engine.channelId !== parsed.channelId) {
		return {opener: null, binding: null};
	}
	const opener = fluxerVoicePrivacy(engine.room)?.streamPreviews ?? null;
	const uploaderUserId = engine.connectionVoiceStates[parsed.connectionId]?.user_id ?? null;
	if (opener === null || uploaderUserId === null) return {opener: null, binding: null};
	return {opener, binding: {channelId: parsed.channelId, streamKey, uploaderUserId}};
}

function markPreviewError(record: PreviewRecord, error: unknown): void {
	const now = Date.now();
	record.status = 'error';
	record.fetchedAt = now;
	record.lastUsedAt = now;
	record.nextFetchAt = now + STREAM_PREVIEW_REFRESH_INTERVAL_MS;
	logger.error('preview fetch failed', error);
	notifyPreviewRecord(record);
}

function isMissingPreviewError(error: unknown): error is HttpError {
	return error instanceof HttpError && error.status === 404;
}

async function fetchPreviewRecord(record: PreviewRecord): Promise<void> {
	if (record.promise) return record.promise;
	if (record.url && isCacheFresh(record.fetchedAt)) {
		record.status = 'ready';
		notifyPreviewRecord(record);
		scheduleNextPreviewFetch(record);
		return;
	}
	clearPreviewTimer(record);
	if (record.status === 'idle') {
		record.status = 'loading';
		notifyPreviewRecord(record);
	}
	const fluxerVoice = isFluxerVoiceSwitchOn();
	const promise = (async () => {
		try {
			const response = await http.get<ArrayBuffer>(
				Endpoints.STREAM_PREVIEW(record.streamKey),
				fluxerVoice ? {parse: 'binary', headers: {Accept: PREVIEW_ACCEPT}} : {parse: 'binary'},
			);
			logger.debug('useStreamPreview: HTTP response', {
				ok: response.ok,
				status: response.status,
				hasBody: !!response.body,
				streamKey: record.streamKey,
			});
			if (!response.ok || !response.body) {
				markPreviewMissing(record, response.status);
				return;
			}
			const contentType = response.headers['content-type'] || STREAM_PREVIEW_CONTENT_TYPE_JPEG;
			if (!fluxerVoice) {
				markPreviewReady(record, URL.createObjectURL(new Blob([response.body], {type: contentType})), contentType);
				return;
			}
			const view = await viewStreamPreview({
				contentType,
				body: new Uint8Array(response.body),
				...previewOpening(record.streamKey),
			});
			if (view.kind === 'locked') {
				markPreviewLocked(record);
				return;
			}
			const blob = new Blob([view.bytes], {type: STREAM_PREVIEW_CONTENT_TYPE_JPEG});
			const url = URL.createObjectURL(blob);
			markPreviewReady(record, url, contentType);
		} catch (err) {
			if (isMissingPreviewError(err)) {
				markPreviewMissing(record, err.status);
				return;
			}
			markPreviewError(record, err);
		}
	})();
	record.promise = promise;
	await promise.finally(() => {
		if (record.promise === promise) {
			record.promise = null;
		}
		scheduleNextPreviewFetch(record);
		prunePreviewRecords();
	});
}

function startPreviewRecord(record: PreviewRecord): void {
	record.lastUsedAt = Date.now();
	if (record.url && isCacheFresh(record.fetchedAt)) {
		record.status = 'ready';
		notifyPreviewRecord(record);
		scheduleNextPreviewFetch(record);
		return;
	}
	if (record.promise) {
		record.status = 'loading';
		notifyPreviewRecord(record);
		return;
	}
	scheduleNextPreviewFetch(record);
}

interface StreamPreviewSource {
	readonly subscribe: (listener: () => void) => () => void;
	readonly getSnapshot: () => StreamPreviewState;
}

const readInactivePreview = (): StreamPreviewState => INACTIVE_PREVIEW_STATE;

const INACTIVE_PREVIEW_SOURCE: StreamPreviewSource = {
	subscribe: () => () => {},
	getSnapshot: readInactivePreview,
};

function createStreamPreviewSource(streamKey: string): StreamPreviewSource {
	return {
		subscribe: (listener) => {
			const record = getPreviewRecord(streamKey);
			record.subscribers.add(listener);
			startPreviewRecord(record);
			return () => {
				record.subscribers.delete(listener);
				if (record.subscribers.size === 0) {
					clearPreviewTimer(record);
				}
				prunePreviewRecords();
			};
		},
		getSnapshot: () => readPreviewSnapshot(streamKey),
	};
}

export function useStreamPreview(enabled: boolean, streamKey: string): StreamPreviewState {
	const previewKey = enabled && streamKey ? streamKey : null;
	const source = useMemo(
		() => (previewKey === null ? INACTIVE_PREVIEW_SOURCE : createStreamPreviewSource(previewKey)),
		[previewKey],
	);
	return useSyncExternalStore(source.subscribe, source.getSnapshot, readInactivePreview);
}
