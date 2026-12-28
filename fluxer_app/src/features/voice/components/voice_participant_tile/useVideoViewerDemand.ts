// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {observeResize} from '@app/features/platform/utils/SharedResizeObserver';
import type {RemoteTrackPublication} from '@app/features/voice/call/CallModel';
import {resolveDevicePixelRatio} from '@app/features/voice/DevicePixelRatio';
import {
	applyScreenShareViewerDemand,
	isWithinScreenShareViewerDemandDeadBand,
	measureScreenShareViewerDemand,
	releaseScreenShareViewerDemand,
	SCREEN_SHARE_VIEWER_DEMAND_DEBOUNCE_MS,
	type ScreenSharePublicationOperation,
	type ScreenShareViewerDemandDimensions,
} from '@app/features/voice/utils/ScreenShareSubscriptionPolicy';
import type React from 'react';
import {useEffect, useRef} from 'react';

const logger = new Logger('VideoViewerDemand');

let nextVideoViewerDemandKey = 0;

export function useVideoViewerDemand({
	enabled,
	publication,
	videoRef,
	label,
	onError,
}: {
	enabled: boolean;
	publication: RemoteTrackPublication | null | undefined;
	videoRef: React.RefObject<HTMLVideoElement | null>;
	label: string;
	onError?: (operation: ScreenSharePublicationOperation, label: string, error: unknown) => void;
}): void {
	const viewerKeyRef = useRef<string | null>(null);
	if (viewerKeyRef.current === null) {
		nextVideoViewerDemandKey += 1;
		viewerKeyRef.current = `video-viewer-${nextVideoViewerDemandKey}`;
	}
	const viewerKey = viewerKeyRef.current;
	const trackSid = publication?.trackSid ?? null;
	const onErrorRef = useRef(onError);
	onErrorRef.current = onError;
	useEffect(() => {
		if (!enabled || !publication || !trackSid) return;
		const element = videoRef.current;
		if (!element) return;
		const handleError = (operation: ScreenSharePublicationOperation, errorLabel: string, error: unknown) => {
			logger.error(`${operation} failed for ${errorLabel}`, error);
			onErrorRef.current?.(operation, errorLabel, error);
		};
		const timers = element.ownerDocument.defaultView ?? window;
		let applied: ScreenShareViewerDemandDimensions | null = null;
		let timeoutId: number | null = null;
		const apply = () => {
			timeoutId = null;
			const target = videoRef.current;
			const next = measureScreenShareViewerDemand(
				target,
				resolveDevicePixelRatio(target?.ownerDocument.defaultView ?? null),
			);
			if (!next || isWithinScreenShareViewerDemandDeadBand(applied, next)) return;
			applied = next;
			applyScreenShareViewerDemand({publication, label, viewerKey, dimensions: next, onError: handleError});
		};
		const schedule = () => {
			if (timeoutId !== null) return;
			timeoutId = timers.setTimeout(apply, SCREEN_SHARE_VIEWER_DEMAND_DEBOUNCE_MS);
		};
		schedule();
		const stopObserving = typeof ResizeObserver === 'undefined' ? null : observeResize(element, schedule);
		return () => {
			if (timeoutId !== null) {
				timers.clearTimeout(timeoutId);
			}
			stopObserving?.();
			releaseScreenShareViewerDemand({publication, label, trackSid, viewerKey, onError: handleError});
		};
	}, [enabled, publication, trackSid, videoRef, viewerKey, label]);
}

export function useCameraViewerDemand({
	fluxerVoiceRoom,
	isCameraTile,
	isLocalParticipant,
	isPlaceholder,
	hasVideo,
	publication,
	videoRef,
}: {
	fluxerVoiceRoom: boolean;
	isCameraTile: boolean;
	isLocalParticipant: boolean;
	isPlaceholder: boolean;
	hasVideo: boolean;
	publication: RemoteTrackPublication | null | undefined;
	videoRef: React.RefObject<HTMLVideoElement | null>;
}): void {
	useVideoViewerDemand({
		enabled:
			fluxerVoiceRoom &&
			isCameraTile &&
			!isLocalParticipant &&
			!isPlaceholder &&
			hasVideo &&
			publication?.isSubscribed === true,
		publication,
		videoRef,
		label: 'camera video publication',
	});
}
