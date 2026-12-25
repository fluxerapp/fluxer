// SPDX-License-Identifier: AGPL-3.0-or-later

import {watchVideoElementRenderedFrame} from '@app/features/voice/components/VideoElementFrameState';
import {selectVoiceParticipantTileFirstFrame} from '@app/features/voice/components/VoiceParticipantTileStateMachine';
import {remoteVideoFirstPaint} from '@fluxer/voice_client/livekit';
import type React from 'react';
import {useEffect, useRef, useState} from 'react';

export interface TileFirstFrameOptions {
	expected: boolean;
	videoMounted: boolean;
	resetKey: string;
	videoRef: React.RefObject<HTMLVideoElement | null>;
	track: MediaStreamTrack | null;
	onFirstPaint: (() => void) | null;
}

export interface TileFirstFrame {
	painted: boolean;
	showIndicator: boolean;
}

interface IndicatorClock {
	awaitingSinceMs: number | null;
	indicatorShownSinceMs: number | null;
}

function nowMs(): number {
	return performance.now();
}

export function watchTileFirstPaint(
	video: React.RefObject<HTMLVideoElement | null>,
	track: MediaStreamTrack | null,
	awaitNextFrame: boolean,
	onPainted: () => void,
): () => void {
	const firstPaint = track === null ? null : remoteVideoFirstPaint(track);
	const element = video.current;
	if (firstPaint === null && !(awaitNextFrame && element?.requestVideoFrameCallback != null)) {
		return watchVideoElementRenderedFrame({videoRef: video, onFrame: onPainted});
	}
	let disposed = false;
	let frameHandle: number | null = null;
	const presentNext = (): void => {
		if (disposed) return;
		if (element?.requestVideoFrameCallback == null) {
			disposed = true;
			onPainted();
			return;
		}
		frameHandle = element.requestVideoFrameCallback(() => {
			frameHandle = null;
			if (disposed) return;
			disposed = true;
			onPainted();
		});
	};
	if (firstPaint === null || firstPaint.painted) {
		presentNext();
		return () => {
			disposed = true;
			if (frameHandle !== null) element?.cancelVideoFrameCallback(frameHandle);
		};
	}
	const unsubscribe = firstPaint.subscribe(() => {
		unsubscribe();
		presentNext();
	});
	return () => {
		disposed = true;
		unsubscribe();
		if (frameHandle !== null) element?.cancelVideoFrameCallback(frameHandle);
	};
}

export function useTileFirstFrame({
	expected,
	videoMounted,
	resetKey,
	videoRef,
	track,
	onFirstPaint,
}: TileFirstFrameOptions): TileFirstFrame {
	const [paintedKey, setPaintedKey] = useState<string | null>(null);
	const [, setTick] = useState(0);
	const clockRef = useRef<IndicatorClock>({awaitingSinceMs: null, indicatorShownSinceMs: null});
	const onFirstPaintRef = useRef(onFirstPaint);
	onFirstPaintRef.current = onFirstPaint;
	const paintedElementRef = useRef<HTMLVideoElement | null>(null);
	const armed = expected && videoMounted;
	if (!armed && paintedKey !== null) {
		setPaintedKey(null);
	}
	const painted = armed && paintedKey === resetKey;

	useEffect(() => {
		if (!armed || paintedKey === resetKey) return;
		const element = videoRef.current;
		const awaitNextFrame = element !== null && element === paintedElementRef.current;
		if (!awaitNextFrame) paintedElementRef.current = null;
		return watchTileFirstPaint(videoRef, track, awaitNextFrame, () => {
			paintedElementRef.current = element;
			setPaintedKey(resetKey);
			onFirstPaintRef.current?.();
		});
	}, [armed, paintedKey, resetKey, track, videoRef]);

	const clock = clockRef.current;
	const awaiting = expected && !painted;
	const now = nowMs();
	if (awaiting && clock.awaitingSinceMs === null) {
		clock.awaitingSinceMs = now;
	}
	if (!awaiting) {
		clock.awaitingSinceMs = null;
	}
	if (painted) {
		clock.indicatorShownSinceMs = null;
	}
	const view = selectVoiceParticipantTileFirstFrame({
		expected,
		painted,
		awaitingSinceMs: clock.awaitingSinceMs,
		indicatorShownSinceMs: clock.indicatorShownSinceMs,
		nowMs: now,
	});
	if (view.showIndicator && clock.indicatorShownSinceMs === null) {
		clock.indicatorShownSinceMs = now;
	}
	if (!view.showIndicator && !awaiting) {
		clock.indicatorShownSinceMs = null;
	}
	const nextChangeAtMs = view.nextChangeAtMs;

	useEffect(() => {
		if (nextChangeAtMs === null) return;
		const timers = videoRef.current?.ownerDocument.defaultView ?? window;
		const timer = timers.setTimeout(() => setTick((tick) => tick + 1), Math.max(0, nextChangeAtMs - nowMs()));
		return () => timers.clearTimeout(timer);
	}, [nextChangeAtMs, videoRef]);

	return {painted, showIndicator: view.showIndicator};
}
