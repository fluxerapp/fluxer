// SPDX-License-Identifier: AGPL-3.0-or-later

import {isTrackReference, type TrackReferenceOrPlaceholder} from '@app/features/voice/call/CallHooks';
import {TrackEvent} from '@app/features/voice/call/CallModel';
import {useLiveKitStreamTrackElementInfo} from '@app/features/voice/components/livekit_participant_tile/LiveKitStreamTrackInfo';
import {StreamTrackPresentedFrames} from '@app/features/voice/components/StreamTrackPresentedFrames';
import {useStoreVersion} from '@app/features/voice/engine/Store';
import {
	mergeVoiceMediaGraphTrackInfo,
	selectVoiceMediaGraphStreamTrackInfo,
	type VoiceMediaGraphNativeStatsTarget,
	type VoiceMediaGraphPartialTrackInfo,
	type VoiceMediaGraphStatsView,
	type VoiceMediaGraphTrackInfo,
} from '@app/features/voice/engine/VoiceMediaGraphStats';
import type {VoiceMediaGraphStatsTrackTarget} from '@app/features/voice/engine/VoiceMediaGraphStatsObservations';
import {voiceMediaGraphStore} from '@app/features/voice/engine/VoiceMediaGraphStore';
import {asVoiceTrackSource, VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {useEffect, useMemo, useState} from 'react';

export type StreamTrackInfo = VoiceMediaGraphTrackInfo;

type NativeStreamTrackInfoTarget = VoiceMediaGraphNativeStatsTarget;

type UseStreamTrackInfoOptions = NativeStreamTrackInfoTarget;

type PartialStreamTrackInfo = VoiceMediaGraphPartialTrackInfo;

function isPositiveDimension(value: number | undefined): value is number {
	return typeof value === 'number' && Number.isFinite(value) && value > 0;
}

function publicationTrackInfo(trackRef: TrackReferenceOrPlaceholder | null): StreamTrackInfo | null {
	if (!trackRef || !isTrackReference(trackRef)) return null;
	if (asVoiceTrackSource(trackRef.source) !== VoiceTrackSource.ScreenShare) return null;
	const dimensions = trackRef.publication?.dimensions;
	if (!isPositiveDimension(dimensions?.width) || !isPositiveDimension(dimensions?.height)) return null;
	return {width: dimensions.width, height: dimensions.height, fps: 0};
}

function isScreenShareStatsTarget(trackRef: TrackReferenceOrPlaceholder | null, options?: NativeStreamTrackInfoTarget) {
	if (options?.nativeSource != null) {
		return asVoiceTrackSource(options.nativeSource) === VoiceTrackSource.ScreenShare;
	}
	if (!trackRef || !isTrackReference(trackRef)) return false;
	return asVoiceTrackSource(trackRef.source) === VoiceTrackSource.ScreenShare;
}

function mergeStreamTrackInfo(
	primary: StreamTrackInfo | null,
	fallback: PartialStreamTrackInfo | null,
): StreamTrackInfo | null {
	return mergeVoiceMediaGraphTrackInfo(primary, fallback);
}

function resolveStreamTrackStatsInfo(
	view: VoiceMediaGraphStatsView,
	target: VoiceMediaGraphStatsTrackTarget,
): PartialStreamTrackInfo | null {
	return selectVoiceMediaGraphStreamTrackInfo(view, target);
}

function screenShareVideoTrack(trackRef: TrackReferenceOrPlaceholder | null) {
	if (!trackRef || !isTrackReference(trackRef)) return null;
	if (asVoiceTrackSource(trackRef.source) !== VoiceTrackSource.ScreenShare) return null;
	return trackRef.publication?.videoTrack ?? null;
}

type ScreenShareVideoTrack = NonNullable<ReturnType<typeof screenShareVideoTrack>>;

interface PresentedStreamTrackInfo {
	readonly track: ScreenShareVideoTrack;
	readonly info: StreamTrackInfo | null;
}

export function useStreamTrackInfo(
	trackRef: TrackReferenceOrPlaceholder | null,
	options?: UseStreamTrackInfoOptions,
): StreamTrackInfo | null {
	const fluxerVoice = isFluxerVoiceSwitchOn();
	const liveKitInfo = useLiveKitStreamTrackElementInfo(fluxerVoice ? null : trackRef);
	const activeVideoTrack = fluxerVoice ? screenShareVideoTrack(trackRef) : null;
	const [presented, setPresented] = useState<PresentedStreamTrackInfo | null>(null);
	if (presented !== null && presented.track !== activeVideoTrack) setPresented(null);
	const graphVersion = useStoreVersion(voiceMediaGraphStore);
	useEffect(() => {
		if (activeVideoTrack === null) return;
		const videoTrack = activeVideoTrack;
		const presentedFrames = new StreamTrackPresentedFrames((info) => setPresented({track: videoTrack, info}));
		function sync() {
			presentedFrames.sync(videoTrack.attachedElements);
		}
		sync();
		videoTrack.on(TrackEvent.ElementAttached, sync);
		videoTrack.on(TrackEvent.ElementDetached, sync);
		return () => {
			videoTrack.off(TrackEvent.ElementAttached, sync);
			videoTrack.off(TrackEvent.ElementDetached, sync);
			presentedFrames.stop();
		};
	}, [activeVideoTrack]);
	const info = presented !== null && presented.track === activeVideoTrack ? presented.info : null;
	const statsInfo = useMemo(() => {
		if (!isScreenShareStatsTarget(trackRef, options)) return null;
		const publicationTrackSid = isTrackReference(trackRef) ? trackRef.publication?.trackSid : null;
		const mediaTrackId = isTrackReference(trackRef) ? trackRef.publication?.videoTrack?.mediaStreamTrack.id : null;
		return resolveStreamTrackStatsInfo(voiceMediaGraphStore.graph, {
			trackSid: options?.nativeTrackSid ?? publicationTrackSid,
			trackIdentifier: mediaTrackId,
			participantIdentity: options?.participantIdentity ?? null,
			source: VoiceTrackSource.ScreenShare,
			kind: 'video',
		});
	}, [trackRef, options?.nativeSource, options?.nativeTrackSid, options?.participantIdentity, graphVersion]);
	if (!fluxerVoice) return mergeStreamTrackInfo(liveKitInfo, statsInfo);
	return mergeStreamTrackInfo(info, statsInfo) ?? publicationTrackInfo(trackRef);
}
