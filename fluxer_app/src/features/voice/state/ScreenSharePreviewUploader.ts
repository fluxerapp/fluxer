// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {wrapDesktopLocalUploadURL} from '@app/features/messaging/utils/DesktopResourceUrl';
import {http} from '@app/features/platform/transport/RestTransport';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {deferUntilModulesLoaded} from '@app/features/platform/utils/DeferUntilModulesLoaded';
import PrivacyPreferences from '@app/features/user/state/PrivacyPreferences';
import {getStreamKey, parseStreamKey} from '@app/features/voice/components/StreamKeys';
import {buildPreviewBlobFromVideo} from '@app/features/voice/components/voice_participant_tile/previewEncoding';
import {
	getUploadUrlExpiresAtMs,
	isUploadUrlFresh,
	StreamPreviewUploadScheduler,
	type StreamPreviewUploadUrlCacheEntryLike,
} from '@app/features/voice/components/voice_participant_tile/StreamPreviewUploadPolicy';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import {STREAM_PREVIEW_CONTENT_TYPE_JPEG} from '@fluxer/constants/src/StreamConstants';
import type {StreamPreviewUploadUrlResponseSchema} from '@fluxer/schema/src/domains/channel/ChannelRequestSchemas';
import {type Room, RoomEvent, Track} from 'livekit-client';
import {reaction} from 'mobx';

const logger = new Logger('ScreenSharePreviewUploader');

const LOCAL_TRACK_EVENTS: ReadonlyArray<RoomEvent> = [RoomEvent.LocalTrackPublished, RoomEvent.LocalTrackUnpublished];
const SCREEN_SHARE_PREVIEW_CAPTURE_TIMEOUT_MS = 2_000;

interface StreamPreviewUploadUrlCacheEntry extends StreamPreviewUploadUrlCacheEntryLike {
	streamKey: string;
	response: StreamPreviewUploadUrlResponseSchema;
	expiresAtMs: number;
}

interface ScreenSharePreviewUploadTarget {
	streamKey: string;
	channelId: string;
}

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
	logger.debug('useScreensharePreviewUploader: starting upload schedule', {streamKey, channelId});
	let disposed = false;
	let pendingUploadAfterCurrent = false;
	let deletePreviewAfterCurrentUpload = false;
	const scheduler = new StreamPreviewUploadScheduler();
	const isUploadActive = () => {
		if (disposed) return false;
		return isScreensharePreviewUploadSessionActive(streamKey, channelId);
	};
	const captureFrame = async (): Promise<Blob | null> => {
		const track = getLocalScreenShareMediaStreamTrack();
		if (!track) return null;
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
	const deletePreview = () => {
		http.delete(Endpoints.STREAM_PREVIEW(streamKey)).catch((error: unknown) => {
			logger.warn('Failed to delete screenshare preview', {streamKey, error});
		});
	};
	const removePreview = () => {
		uploadUrlRef.current = null;
		deletePreview();
		if (uploadInFlightRef.current) {
			deletePreviewAfterCurrentUpload = true;
		}
	};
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
					content_type: STREAM_PREVIEW_CONTENT_TYPE_JPEG,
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
			const contentType = uploadUrlResponse.content_type || STREAM_PREVIEW_CONTENT_TYPE_JPEG;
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
	const uploadPreview = async (): Promise<boolean> => {
		if (!isUploadActive()) return false;
		if (uploadInFlightRef.current) {
			pendingUploadAfterCurrent = true;
			return false;
		}
		if (PrivacyPreferences.getDisableStreamPreviews()) {
			logger.debug('useScreensharePreviewUploader: stream previews disabled by user preference');
			return false;
		}
		uploadInFlightRef.current = true;
		try {
			if (!hasUploadedPreviewRef.current) {
				initialUploadAttemptsRef.current += 1;
			}
			const previewBlob = await captureFrame();
			if (!isUploadActive()) return false;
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
			}
			return uploaded;
		} catch (err) {
			if (isUploadActive()) {
				logger.error('Failed to upload screenshare preview', err);
			}
			return false;
		} finally {
			uploadInFlightRef.current = false;
			if (deletePreviewAfterCurrentUpload) {
				deletePreviewAfterCurrentUpload = false;
				if (PrivacyPreferences.getDisableStreamPreviews()) {
					uploadUrlRef.current = null;
					deletePreview();
				}
			}
			if (pendingUploadAfterCurrent && isUploadActive()) {
				pendingUploadAfterCurrent = false;
				void uploadPreview();
			} else {
				pendingUploadAfterCurrent = false;
			}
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
		if (PrivacyPreferences.getDisableStreamPreviews()) return;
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
	const stopUploads = () => {
		pendingUploadAfterCurrent = false;
		clearDriverTimer();
	};
	const disposePreviewsDisabledReaction = reaction(
		() => PrivacyPreferences.getDisableStreamPreviews(),
		(previewsDisabled) => {
			if (!isUploadActive()) return;
			if (previewsDisabled) {
				stopUploads();
				removePreview();
			} else {
				startUploads();
			}
		},
	);
	if (!PrivacyPreferences.getDisableStreamPreviews()) {
		startUploads();
	}
	return () => {
		disposed = true;
		disposePreviewsDisabledReaction();
		stopUploads();
		uploadUrlRef.current = null;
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
