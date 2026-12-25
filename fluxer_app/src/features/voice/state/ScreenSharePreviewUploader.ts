// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {wrapDesktopLocalUploadURL} from '@app/features/messaging/utils/DesktopResourceUrl';
import {http} from '@app/features/platform/transport/RestTransport';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {deferUntilModulesLoaded} from '@app/features/platform/utils/DeferUntilModulesLoaded';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import Users from '@app/features/user/state/Users';
import {getStreamKey, parseStreamKey} from '@app/features/voice/components/StreamKeys';
import {fluxerVoicePrivacy} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import ScreenSharePreviewSession from '@app/features/voice/state/ScreenSharePreviewSession';
import {buildPreviewBlobFromRgba, buildPreviewBlobFromVideo} from '@app/features/voice/utils/previewEncoding';
import {
	getUploadUrlExpiresAtMs,
	isUploadUrlFresh,
	StreamPreviewUploadScheduler,
	type StreamPreviewUploadUrlCacheEntryLike,
} from '@app/features/voice/utils/StreamPreviewUploadPolicy';
import {
	STREAM_PREVIEW_CONTENT_TYPE_JPEG,
	STREAM_PREVIEW_REFRESH_INTERVAL_MS,
} from '@fluxer/constants/src/StreamConstants';
import type {StreamPreviewUploadUrlResponseSchema} from '@fluxer/schema/src/domains/channel/ChannelRequestSchemas';
import type {StreamPreviewKeys} from '@fluxer/voice_client/livekit';
import {nativeScreenShareOf} from '@fluxer/voice_client/livekit';
import {STREAM_PREVIEW_E2EE_CONTENT_TYPE} from '@fluxer/voice_client/policy';
import {type Room, RoomEvent, Track} from 'livekit-client';
import {reaction} from 'mobx';

const logger = new Logger('ScreenSharePreviewUploader');

const LOCAL_TRACK_EVENTS: ReadonlyArray<RoomEvent> = [RoomEvent.LocalTrackPublished, RoomEvent.LocalTrackUnpublished];
const SCREEN_SHARE_PREVIEW_CAPTURE_TIMEOUT_MS = 2_000;
const STREAM_PREVIEW_JOIN_RECAPTURE_MIN_MS = 2_000;

interface StreamPreviewUploadUrlCacheEntry extends StreamPreviewUploadUrlCacheEntryLike {
	streamKey: string;
	response: StreamPreviewUploadUrlResponseSchema;
	expiresAtMs: number;
}

interface ScreenSharePreviewUploadTarget {
	streamKey: string;
	channelId: string;
}

interface CapturedPreview {
	readonly jpeg: Blob;
	readonly capturedAtMs: number;
	readonly joins: number;
}

type PreviewFrameSource = 'capture' | 'reseal';

function shouldRefreshPreviewUploadUrlStatus(status: number): boolean {
	return status === 401 || status === 403;
}

function shouldRefreshPreviewUploadUrl(error: unknown): boolean {
	return error instanceof HttpError && shouldRefreshPreviewUploadUrlStatus(error.status);
}

function isVideoReadyForPreviewUpload(videoEl: HTMLVideoElement | null): videoEl is HTMLVideoElement {
	return videoEl != null && videoEl.readyState >= 2 && videoEl.videoWidth > 0 && videoEl.videoHeight > 0;
}

function isScreensharePreviewUploadSessionActive(streamKey: string, channelId: string | undefined): boolean {
	if (!channelId) return false;
	const parsedStreamKey = parseStreamKey(streamKey);
	if (!parsedStreamKey) return false;
	if (parsedStreamKey.channelId !== channelId) return false;
	if (parsedStreamKey.connectionId !== MediaEngine.connectionId) return false;
	if (MediaEngine.channelId !== channelId) return false;
	if (!MediaEngine.connected) return false;
	return LocalVoiceState.getSelfStream();
}

function streamPreviewKeys(): StreamPreviewKeys | null {
	return fluxerVoicePrivacy(MediaEngine.room)?.streamPreviews ?? null;
}

async function sealPreview(
	keys: StreamPreviewKeys,
	target: ScreenSharePreviewUploadTarget,
	preview: CapturedPreview,
): Promise<{body: Blob; epoch: bigint} | null> {
	const uploaderUserId = Users.currentUserId;
	if (uploaderUserId === null) return null;
	const plaintext = new Uint8Array(await preview.jpeg.arrayBuffer());
	const epoch = keys.currentEpoch;
	if (epoch === null || keys.joins !== preview.joins) return null;
	const envelope = await keys.seal(
		{channelId: target.channelId, streamKey: target.streamKey, uploaderUserId},
		plaintext,
	);
	if (envelope === null) return null;
	return {body: new Blob([envelope], {type: STREAM_PREVIEW_E2EE_CONTENT_TYPE}), epoch};
}

function getLocalScreenShareMediaStreamTrack(): MediaStreamTrack | null {
	const publication = MediaEngine.room?.localParticipant.getTrackPublication(Track.Source.ScreenShare);
	const mediaStreamTrack = publication?.track?.mediaStreamTrack;
	if (!mediaStreamTrack || mediaStreamTrack.readyState === 'ended') return null;
	return mediaStreamTrack;
}

function waitForFirstFrame(videoEl: HTMLVideoElement): Promise<boolean> {
	return new Promise((resolve) => {
		const videoReadyEvents = ['loadeddata', 'canplay', 'playing', 'resize'] as const;
		let frameCallbackHandle: number | null = null;
		let timeoutId: number | null = null;
		let done = false;
		const finish = (ready: boolean) => {
			if (done) return;
			done = true;
			if (timeoutId !== null) window.clearTimeout(timeoutId);
			for (const eventName of videoReadyEvents) {
				videoEl.removeEventListener(eventName, onVideoReady);
			}
			if (frameCallbackHandle !== null) {
				videoEl.cancelVideoFrameCallback?.(frameCallbackHandle);
			}
			resolve(ready);
		};
		const onVideoReady = () => {
			if (isVideoReadyForPreviewUpload(videoEl)) finish(true);
		};
		for (const eventName of videoReadyEvents) {
			videoEl.addEventListener(eventName, onVideoReady);
		}
		if (videoEl.requestVideoFrameCallback) {
			frameCallbackHandle = videoEl.requestVideoFrameCallback(() => {
				frameCallbackHandle = null;
				onVideoReady();
			});
		}
		timeoutId = window.setTimeout(
			() => finish(isVideoReadyForPreviewUpload(videoEl)),
			SCREEN_SHARE_PREVIEW_CAPTURE_TIMEOUT_MS,
		);
		onVideoReady();
	});
}

function resolveUploadTarget(): ScreenSharePreviewUploadTarget | null {
	if (!MediaEngine.connected || !LocalVoiceState.getSelfStream()) return null;
	const channelId = MediaEngine.channelId;
	const connectionId = MediaEngine.connectionId;
	if (!channelId || !connectionId) return null;
	if (!getLocalScreenShareMediaStreamTrack()) return null;
	return {streamKey: getStreamKey(MediaEngine.guildId, channelId, connectionId), channelId};
}

function startScreenSharePreviewUploadSession({streamKey, channelId}: ScreenSharePreviewUploadTarget): () => void {
	const uploadInFlightRef = {current: false};
	const initialUploadAttemptsRef = {current: 0};
	const hasUploadedPreviewRef = {current: false};
	const lastNoPayloadLogAtRef = {current: 0};
	const uploadUrlRef: {current: StreamPreviewUploadUrlCacheEntry | null} = {current: null};
	const sealedEpochRef: {current: bigint | null} = {current: null};
	let sealedJoins: number | null = null;
	let lastJoinCaptureAtMs: number | null = null;
	let joinTimerId: number | null = null;
	const lastCaptureRef: {current: CapturedPreview | null} = {current: null};
	const sealingKeys = streamPreviewKeys();
	logger.debug('useScreensharePreviewUploader: starting upload schedule', {streamKey, channelId});
	ScreenSharePreviewSession.attachStream(streamKey);
	let disposed = false;
	let pendingUploadAfterCurrent: PreviewFrameSource | null = null;
	const scheduler = new StreamPreviewUploadScheduler();
	const isUploadActive = () => {
		if (disposed) return false;
		return isScreensharePreviewUploadSessionActive(streamKey, channelId);
	};
	const captureFrame = async (): Promise<Blob | null> => {
		const track = getLocalScreenShareMediaStreamTrack();
		if (!track) return null;
		const nativeShare = nativeScreenShareOf(track);
		if (nativeShare !== null) {
			const snapshot = await nativeShare.snapshotPreview();
			return snapshot === null ? null : await buildPreviewBlobFromRgba(snapshot);
		}
		const captureVideoEl = document.createElement('video');
		captureVideoEl.muted = true;
		captureVideoEl.playsInline = true;
		captureVideoEl.srcObject = new MediaStream([track]);
		try {
			captureVideoEl.play().catch((error: unknown) => {
				logger.debug('Screen share preview capture video did not start playing', {streamKey, error});
			});
			if (!(await waitForFirstFrame(captureVideoEl))) return null;
			return await buildPreviewBlobFromVideo(captureVideoEl);
		} finally {
			captureVideoEl.pause();
			captureVideoEl.srcObject = null;
		}
	};
	const sealingJoins = (): number => sealingKeys?.joins ?? 0;
	const previewFrame = async (source: PreviewFrameSource): Promise<CapturedPreview | null> => {
		const cached = lastCaptureRef.current;
		if (
			source === 'reseal' &&
			cached !== null &&
			cached.joins === sealingJoins() &&
			Date.now() - cached.capturedAtMs < STREAM_PREVIEW_REFRESH_INTERVAL_MS
		) {
			return cached;
		}
		const capturedAtMs = Date.now();
		const joins = sealingJoins();
		if (cached !== null && cached.joins !== joins) lastJoinCaptureAtMs = capturedAtMs;
		const jpeg = await captureFrame();
		if (jpeg === null) return null;
		const captured = {jpeg, capturedAtMs, joins};
		if (!disposed) lastCaptureRef.current = captured;
		return captured;
	};
	const uploadContentType = sealingKeys === null ? STREAM_PREVIEW_CONTENT_TYPE_JPEG : STREAM_PREVIEW_E2EE_CONTENT_TYPE;
	const getPreviewUploadUrl = async (): Promise<StreamPreviewUploadUrlResponseSchema> => {
		const cachedUploadUrl = uploadUrlRef.current;
		if (isUploadUrlFresh(cachedUploadUrl, streamKey, Date.now())) {
			return cachedUploadUrl.response;
		}
		const response = await http.post<StreamPreviewUploadUrlResponseSchema>(
			Endpoints.STREAM_PREVIEW_UPLOAD_URL(streamKey),
			{
				body: {
					channel_id: channelId,
					content_type: uploadContentType,
				},
			},
		);
		const uploadUrlResponse = response.body;
		uploadUrlRef.current = {
			streamKey,
			response: uploadUrlResponse,
			expiresAtMs: getUploadUrlExpiresAtMs(uploadUrlResponse, Date.now()),
		};
		return uploadUrlResponse;
	};
	const uploadPreviewWithPresignedUrl = async (body: Blob): Promise<boolean> => {
		for (let attempt = 0; attempt < 2; attempt += 1) {
			if (!isUploadActive()) return false;
			let uploadUrlResponse: StreamPreviewUploadUrlResponseSchema;
			try {
				uploadUrlResponse = await getPreviewUploadUrl();
			} catch (err) {
				if (shouldRefreshPreviewUploadUrl(err)) {
					uploadUrlRef.current = null;
				}
				throw err;
			}
			if (!isUploadActive()) return false;
			const contentType = uploadUrlResponse.content_type || uploadContentType;
			if (body.size > uploadUrlResponse.max_bytes) {
				logger.warn('Skipping oversized screenshare preview upload', {
					streamKey,
					size: body.size,
					maxBytes: uploadUrlResponse.max_bytes,
				});
				return false;
			}
			try {
				const response = await http.put(wrapDesktopLocalUploadURL(uploadUrlResponse.upload_url), {
					body,
					auth: 'none',
					headers: {'Content-Type': contentType},
				});
				if (response.ok) ScreenSharePreviewSession.noteUploaded(streamKey);
				if (!isUploadActive()) return false;
				if (response.ok) {
					return true;
				}
				if (shouldRefreshPreviewUploadUrlStatus(response.status)) {
					uploadUrlRef.current = null;
				}
				if (!isUploadActive()) return false;
				if (attempt === 1) {
					return false;
				}
			} catch (err) {
				if (shouldRefreshPreviewUploadUrl(err)) {
					uploadUrlRef.current = null;
				}
				if (!isUploadActive()) return false;
				if (attempt === 1) {
					throw err;
				}
			}
		}
		return false;
	};
	const uploadPreview = async (source: PreviewFrameSource = 'capture'): Promise<boolean> => {
		if (!isUploadActive()) return false;
		if (uploadInFlightRef.current) {
			pendingUploadAfterCurrent = pendingUploadAfterCurrent === 'capture' ? 'capture' : source;
			return false;
		}
		if (ScreenSharePreviewSession.arePreviewsDisabled()) {
			logger.debug('useScreensharePreviewUploader: stream previews disabled');
			return false;
		}
		uploadInFlightRef.current = true;
		try {
			if (!hasUploadedPreviewRef.current) {
				initialUploadAttemptsRef.current += 1;
			}
			const frame = await previewFrame(source);
			const capturedBlob = frame?.jpeg ?? null;
			if (!isUploadActive()) return false;
			const sealed =
				frame !== null && sealingKeys !== null ? await sealPreview(sealingKeys, {streamKey, channelId}, frame) : null;
			if (!isUploadActive()) return false;
			const previewBlob = sealingKeys === null ? capturedBlob : (sealed?.body ?? null);
			if (!previewBlob) {
				const now = Date.now();
				if (now - lastNoPayloadLogAtRef.current > 10_000) {
					lastNoPayloadLogAtRef.current = now;
					logger.debug('useScreensharePreviewUploader: no preview payload', {streamKey});
				}
				return false;
			}
			logger.debug('useScreensharePreviewUploader: uploading with presigned URL', {
				streamKey,
				size: previewBlob.size,
			});
			const uploaded = await uploadPreviewWithPresignedUrl(previewBlob);
			logger.debug('useScreensharePreviewUploader: upload result', {ok: uploaded});
			if (uploaded && isUploadActive()) {
				hasUploadedPreviewRef.current = true;
				sealedEpochRef.current = sealed?.epoch ?? null;
				sealedJoins = frame?.joins ?? null;
			}
			return uploaded;
		} catch (err) {
			if (isUploadActive()) {
				logger.error('Failed to upload screenshare preview', err);
			}
			return false;
		} finally {
			uploadInFlightRef.current = false;
			const pending = pendingUploadAfterCurrent;
			pendingUploadAfterCurrent = null;
			if (pending !== null && isUploadActive()) void uploadPreview(pending);
		}
	};
	let timeoutId: number | null = null;
	const uploadProgress = () => ({
		hasUploadedOnce: hasUploadedPreviewRef.current,
		initialAttempts: initialUploadAttemptsRef.current,
	});
	const nextUploadDelayMs = () => scheduler.nextUploadDelayMs(uploadProgress());
	const clearDriverTimer = () => {
		if (timeoutId !== null) {
			window.clearTimeout(timeoutId);
			timeoutId = null;
		}
	};
	const scheduleDriver = (delayMs: number) => {
		if (!isUploadActive()) return;
		if (ScreenSharePreviewSession.arePreviewsDisabled()) return;
		clearDriverTimer();
		timeoutId = window.setTimeout(() => {
			timeoutId = null;
			if (!isUploadActive()) return;
			void uploadPreview().finally(() => {
				scheduleDriver(nextUploadDelayMs());
			});
		}, delayMs);
	};
	const startUploads = () => {
		scheduleDriver(0);
	};
	const clearJoinTimer = () => {
		if (joinTimerId !== null) {
			window.clearTimeout(joinTimerId);
			joinTimerId = null;
		}
	};
	const stopUploads = () => {
		pendingUploadAfterCurrent = null;
		clearDriverTimer();
		clearJoinTimer();
	};
	const resealForKeys = (keys: StreamPreviewKeys) => {
		const cached = lastCaptureRef.current;
		const sinceJoinCaptureMs =
			lastJoinCaptureAtMs === null ? Number.POSITIVE_INFINITY : Date.now() - lastJoinCaptureAtMs;
		if (cached !== null && cached.joins !== keys.joins && sinceJoinCaptureMs < STREAM_PREVIEW_JOIN_RECAPTURE_MIN_MS) {
			if (joinTimerId === null) {
				joinTimerId = window.setTimeout(() => {
					joinTimerId = null;
					if (!isUploadActive() || ScreenSharePreviewSession.arePreviewsDisabled()) return;
					void uploadPreview('reseal');
				}, STREAM_PREVIEW_JOIN_RECAPTURE_MIN_MS - sinceJoinCaptureMs);
			}
			return;
		}
		clearJoinTimer();
		void uploadPreview('reseal');
	};
	const disposePreviewsDisabledReaction = safeReaction(
		() => ScreenSharePreviewSession.arePreviewsDisabled(),
		(previewsDisabled) => {
			if (!isUploadActive()) return;
			if (previewsDisabled) {
				stopUploads();
				uploadUrlRef.current = null;
				lastCaptureRef.current = null;
			} else {
				startUploads();
			}
		},
	);
	const disposeEpochWatch =
		sealingKeys?.subscribe(() => {
			if (!isUploadActive() || ScreenSharePreviewSession.arePreviewsDisabled()) return;
			const epoch = sealingKeys.currentEpoch;
			if (epoch === null || (epoch === sealedEpochRef.current && sealedJoins === sealingKeys.joins)) return;
			resealForKeys(sealingKeys);
		}) ?? null;
	if (!ScreenSharePreviewSession.arePreviewsDisabled()) {
		startUploads();
	}
	return () => {
		disposed = true;
		disposeEpochWatch?.();
		disposePreviewsDisabledReaction();
		stopUploads();
		uploadUrlRef.current = null;
		lastCaptureRef.current = null;
	};
}

class ScreenSharePreviewUploader {
	private started = false;
	private activeStreamKey: string | null = null;
	private disposeSession: (() => void) | null = null;
	private currentRoom: Room | null = null;
	private readonly handleLocalTrackChange = () => this.sync();

	start(): void {
		if (this.started) return;
		this.started = true;
		logger.debug('Starting screen-share preview uploader');
		deferUntilModulesLoaded(() => this.bootstrap());
	}

	private bootstrap(): void {
		logger.debug('Bootstrapping screen-share preview uploader');
		reaction(
			() => MediaEngine.room,
			(room) => this.bindRoom(room),
			{fireImmediately: true, name: 'ScreenSharePreviewUploader.roomBinding'},
		);
		MediaEngine.subscribe(() => this.sync());
		LocalVoiceState.subscribe(() => this.sync());
	}

	private bindRoom(room: Room | null): void {
		if (this.currentRoom) {
			for (const event of LOCAL_TRACK_EVENTS) {
				this.currentRoom.off(event, this.handleLocalTrackChange);
			}
		}
		this.currentRoom = room;
		if (room) {
			for (const event of LOCAL_TRACK_EVENTS) {
				room.on(event, this.handleLocalTrackChange);
			}
		}
		this.sync();
	}

	private sync(): void {
		const target = resolveUploadTarget();
		const nextStreamKey = target?.streamKey ?? null;
		if (nextStreamKey === this.activeStreamKey) return;
		this.disposeSession?.();
		this.disposeSession = null;
		this.activeStreamKey = nextStreamKey;
		if (target) {
			this.disposeSession = startScreenSharePreviewUploadSession(target);
		}
	}
}

const instance = new ScreenSharePreviewUploader();

export function startScreenSharePreviewUploader(): void {
	instance.start();
}
