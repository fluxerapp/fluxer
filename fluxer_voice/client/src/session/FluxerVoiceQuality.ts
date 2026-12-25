// SPDX-License-Identifier: AGPL-3.0-or-later

import {type LayerGrant, type SsrcAssignment, VideoTrack} from '../media/core/ClientCoreBinding';
import {
	PumpDegradation,
	type PumpLayerLimit,
	type PumpLimitsAck,
	type PumpMediaLimits,
	type PumpSourceLimit,
} from '../media/MediaPumpProtocol';
import type {SSRC} from '../protocol/MediaEngineTypes';
import type {ReadyStream} from '../protocol/VoiceProtocol';
import {VoiceVideoSource} from '../protocol/VoiceProtocol';
import {
	type VoiceMediaLimitLayer,
	type VoiceMediaLimits,
	type VoiceQosClaim,
	VoiceQosDegradation,
	type VoiceQosMode,
	VoiceQosReason,
	type VoiceQosTier,
} from '../protocol/VoiceQos';

const WIDE_ASPECT_NUMERATOR = 16;
const WIDE_ASPECT_DENOMINATOR = 9;

export interface FluxerVoiceSentVideo {
	readonly width: number;
	readonly height: number;
	readonly framerate: number;
	readonly bitrateBps: number;
}

export interface FluxerVoiceSourceQuality {
	readonly maxBitrateBps: number;
	readonly maxFramerate: number;
	readonly maxPixels: number | null;
	readonly maxLongEdge: number | null;
	readonly active: boolean;
	readonly sent: FluxerVoiceSentVideo | null;
}

export interface FluxerVoiceQualityLimits {
	readonly negotiated: boolean;
	readonly revision: number | null;
	readonly reason: VoiceQosReason | null;
	readonly mode: VoiceQosMode | null;
	readonly tier: VoiceQosTier | null;
	readonly camera: FluxerVoiceSourceQuality | null;
	readonly screen: FluxerVoiceSourceQuality | null;
	readonly micMaxBitrateBps: number | null;
	readonly screenAudioMaxBitrateBps: number | null;
}

export const FluxerVoiceQualityNotice = Object.freeze({
	ENTITLEMENT: VoiceQosReason.ENTITLEMENT,
	CHANNEL: VoiceQosReason.CHANNEL,
	COMMUNITY: VoiceQosReason.COMMUNITY,
	STAFF: VoiceQosReason.STAFF,
	NODE_BUSY: VoiceQosReason.NODE_BUSY,
	OVER_LIMIT: VoiceQosReason.OVER_LIMIT,
	RESTORED: VoiceQosReason.RESTORED,
} as const);

export type FluxerVoiceQualityNotice = (typeof FluxerVoiceQualityNotice)[keyof typeof FluxerVoiceQualityNotice];

export function heightLimitPixels(maxHeight: number): {readonly maxPixels: number; readonly maxLongEdge: number} {
	return {
		maxPixels: Math.floor((maxHeight * maxHeight * WIDE_ASPECT_NUMERATOR) / WIDE_ASPECT_DENOMINATOR),
		maxLongEdge: Math.floor((maxHeight * WIDE_ASPECT_NUMERATOR) / WIDE_ASPECT_DENOMINATOR),
	};
}

export function readyStreamGrantSize(stream: ReadyStream): Pick<LayerGrant, 'maxPixels' | 'maxLongEdge'> {
	const fromHeight = stream.max_height == null ? null : heightLimitPixels(stream.max_height);
	return {
		maxPixels: stream.max_pixels ?? fromHeight?.maxPixels ?? null,
		maxLongEdge: stream.max_long_edge ?? fromHeight?.maxLongEdge ?? null,
	};
}

function pumpDegradation(degradation: VoiceQosDegradation): PumpDegradation {
	switch (degradation) {
		case VoiceQosDegradation.MAINTAIN_RESOLUTION:
			return PumpDegradation.MAINTAIN_RESOLUTION;
		case VoiceQosDegradation.MAINTAIN_FRAMERATE:
			return PumpDegradation.MAINTAIN_FRAMERATE;
		case VoiceQosDegradation.BALANCED:
			return PumpDegradation.BALANCED;
	}
}

function sourceTrack(source: VoiceVideoSource): VideoTrack {
	return source === VoiceVideoSource.SCREEN ? VideoTrack.SCREEN : VideoTrack.CAMERA;
}

function layerSize(limit: VoiceMediaLimitLayer): Pick<LayerGrant, 'maxPixels' | 'maxLongEdge'> {
	const resolution = limit.maxResolution;
	const pixels = resolution == null ? null : resolution.width * resolution.height;
	const maxPixels =
		limit.maxPixels == null ? pixels : pixels == null ? limit.maxPixels : Math.min(pixels, limit.maxPixels);
	return {
		maxPixels,
		maxLongEdge: resolution == null ? null : Math.max(resolution.width, resolution.height),
	};
}

export interface FluxerVoiceAppliedLimits {
	readonly grants: ReadonlyArray<LayerGrant>;
	readonly inactive: ReadonlySet<string>;
	readonly pump: PumpMediaLimits;
}

export function layerGrantKey(track: VideoTrack, layer: number): string {
	return `${track}:${layer}`;
}

export function applyMediaLimits(
	ssrcs: ReadonlyArray<SsrcAssignment>,
	grants: ReadonlyArray<LayerGrant>,
	limits: VoiceMediaLimits,
): FluxerVoiceAppliedLimits {
	const layerOf = new Map<SSRC, {readonly track: VideoTrack; readonly layer: number}>();
	for (const assignment of ssrcs) {
		if (assignment.kind.kind === 'video') {
			layerOf.set(assignment.ssrc, {track: assignment.kind.track, layer: assignment.kind.layer});
		}
	}
	const next = new Map<string, LayerGrant>(grants.map((grant) => [layerGrantKey(grant.track, grant.layer), grant]));
	const inactive = new Set<string>();
	const sources: Array<PumpSourceLimit> = [];
	for (const source of limits.sources) {
		const track = sourceTrack(source.source);
		sources.push({source: track, degradation: pumpDegradation(source.degradation), active: source.active});
		for (const limit of source.layers) {
			const owner = layerOf.get(limit.ssrc);
			if (owner == null || owner.track !== track) {
				continue;
			}
			const key = layerGrantKey(owner.track, owner.layer);
			const current = next.get(key);
			if (current == null) {
				continue;
			}
			const sendable = source.active && limit.active && limit.maxBitrateBps > 0 && limit.maxFramerate > 0;
			if (!sendable) {
				inactive.add(key);
			}
			next.set(key, {
				track: owner.track,
				layer: owner.layer,
				maxBitrateBps: limit.maxBitrateBps > 0 ? limit.maxBitrateBps : current.maxBitrateBps,
				maxFramerate: limit.maxFramerate > 0 ? limit.maxFramerate : current.maxFramerate,
				...layerSize(limit),
			});
		}
		if (!source.active) {
			for (const grant of next.values()) {
				if (grant.track === track) {
					inactive.add(layerGrantKey(grant.track, grant.layer));
				}
			}
		}
	}
	const nextGrants = grants.map((grant) => next.get(layerGrantKey(grant.track, grant.layer)) ?? grant);
	const layers: Array<PumpLayerLimit> = nextGrants.map((grant) => ({
		track: grant.track,
		layer: grant.layer,
		maxBitrateBps: grant.maxBitrateBps,
		maxFramerate: grant.maxFramerate,
		maxPixels: grant.maxPixels ?? null,
		maxLongEdge: grant.maxLongEdge ?? null,
		active: !inactive.has(layerGrantKey(grant.track, grant.layer)),
	}));
	return {
		grants: nextGrants,
		inactive,
		pump: {
			revision: limits.revision,
			layers,
			sources,
			microphoneMaxBps: limits.audio.micMaxBitrateBps,
			screenAudioMaxBps: limits.audio.screenAudioMaxBitrateBps,
		},
	};
}

function sourceQuality(
	track: VideoTrack,
	grants: ReadonlyArray<LayerGrant>,
	inactive: ReadonlySet<string>,
	ack: PumpLimitsAck | null,
): FluxerVoiceSourceQuality | null {
	const own = grants.filter((grant) => grant.track === track);
	if (own.length === 0) {
		return null;
	}
	const live = own.filter((grant) => !inactive.has(layerGrantKey(grant.track, grant.layer)));
	const counted = live.length === 0 ? own : live;
	const top = counted.reduce((best, grant) => (grant.layer > best.layer ? grant : best));
	const sentLayers = (ack?.layers ?? []).filter((layer) => layer.track === track);
	const sentTop = sentLayers.reduce<(typeof sentLayers)[number] | null>(
		(best, layer) => (best == null || layer.width * layer.height > best.width * best.height ? layer : best),
		null,
	);
	return {
		maxBitrateBps: live.reduce((sum, grant) => sum + grant.maxBitrateBps, 0),
		maxFramerate: Math.max(...counted.map((grant) => grant.maxFramerate)),
		maxPixels: top.maxPixels ?? null,
		maxLongEdge: top.maxLongEdge ?? null,
		active: live.length > 0,
		sent:
			sentTop == null
				? null
				: {
						width: sentTop.width,
						height: sentTop.height,
						framerate: sentTop.framerate,
						bitrateBps: sentLayers.reduce((sum, layer) => sum + layer.bitrateBps, 0),
					},
	};
}

export interface FluxerVoiceQualityInput {
	readonly negotiated: boolean;
	readonly claim: VoiceQosClaim | null;
	readonly grants: ReadonlyArray<LayerGrant>;
	readonly inactive: ReadonlySet<string>;
	readonly limits: VoiceMediaLimits | null;
	readonly ack: PumpLimitsAck | null;
}

export function fluxerVoiceQualityLimits(input: FluxerVoiceQualityInput): FluxerVoiceQualityLimits {
	const {limits, claim} = input;
	return {
		negotiated: input.negotiated,
		revision: limits?.revision ?? null,
		reason: limits?.reason ?? null,
		mode: limits?.mode ?? null,
		tier: input.negotiated ? (claim?.tier ?? null) : null,
		camera: sourceQuality(VideoTrack.CAMERA, input.grants, input.inactive, input.ack),
		screen: sourceQuality(VideoTrack.SCREEN, input.grants, input.inactive, input.ack),
		micMaxBitrateBps: limits?.audio.micMaxBitrateBps ?? claim?.micMaxBitrateBps ?? null,
		screenAudioMaxBitrateBps: limits?.audio.screenAudioMaxBitrateBps ?? claim?.screenAudioMaxBitrateBps ?? null,
	};
}

function sourceLowered(previous: FluxerVoiceSourceQuality | null, next: FluxerVoiceSourceQuality | null): boolean {
	if (previous == null || next == null) {
		return false;
	}
	const lowerSize = (before: number | null, after: number | null): boolean =>
		after != null && (before == null || after < before);
	return (
		(previous.active && !next.active) ||
		next.maxBitrateBps < previous.maxBitrateBps ||
		next.maxFramerate < previous.maxFramerate ||
		lowerSize(previous.maxPixels, next.maxPixels) ||
		lowerSize(previous.maxLongEdge, next.maxLongEdge)
	);
}

function sourceRecovered(baseline: FluxerVoiceSourceQuality | null, next: FluxerVoiceSourceQuality | null): boolean {
	if (baseline == null || next == null) {
		return true;
	}
	const atLeast = (base: number | null, after: number | null): boolean =>
		base == null ? after == null : after == null || after >= base;
	return (
		(next.active || !baseline.active) &&
		next.maxBitrateBps >= baseline.maxBitrateBps &&
		next.maxFramerate >= baseline.maxFramerate &&
		atLeast(baseline.maxPixels, next.maxPixels) &&
		atLeast(baseline.maxLongEdge, next.maxLongEdge)
	);
}

function audioLowered(before: number | null, after: number | null): boolean {
	return after != null && (before == null || after < before);
}

export function fluxerVoiceQualityLowered(previous: FluxerVoiceQualityLimits, next: FluxerVoiceQualityLimits): boolean {
	return (
		sourceLowered(previous.camera, next.camera) ||
		sourceLowered(previous.screen, next.screen) ||
		audioLowered(previous.micMaxBitrateBps, next.micMaxBitrateBps) ||
		audioLowered(previous.screenAudioMaxBitrateBps, next.screenAudioMaxBitrateBps)
	);
}

export function fluxerVoiceQualityRecovered(
	baseline: FluxerVoiceQualityLimits,
	next: FluxerVoiceQualityLimits,
): boolean {
	return (
		sourceRecovered(baseline.camera, next.camera) &&
		sourceRecovered(baseline.screen, next.screen) &&
		!audioLowered(baseline.micMaxBitrateBps, next.micMaxBitrateBps) &&
		!audioLowered(baseline.screenAudioMaxBitrateBps, next.screenAudioMaxBitrateBps)
	);
}

function noticeFor(reason: VoiceQosReason | null): FluxerVoiceQualityNotice | null {
	switch (reason) {
		case VoiceQosReason.ENTITLEMENT:
		case VoiceQosReason.CHANNEL:
		case VoiceQosReason.COMMUNITY:
		case VoiceQosReason.STAFF:
		case VoiceQosReason.NODE_BUSY:
		case VoiceQosReason.OVER_LIMIT:
			return reason;
		case VoiceQosReason.RESTORED:
		case VoiceQosReason.NETWORK:
		case null:
			return null;
	}
}

function sameLimitsSequence(
	previous: FluxerVoiceQualityLimits | null,
	next: FluxerVoiceQualityLimits,
): previous is FluxerVoiceQualityLimits {
	return (
		previous != null &&
		previous.revision != null &&
		next.revision != null &&
		next.revision > previous.revision &&
		previous.mode === next.mode
	);
}

export class FluxerVoiceQualityNotices {
	private baseline: FluxerVoiceQualityLimits | null = null;
	private previous: FluxerVoiceQualityLimits | null = null;
	private readonly shown = new Set<FluxerVoiceQualityNotice>();
	private activeValue: FluxerVoiceQualityNotice | null = null;
	private lowered = false;

	get active(): FluxerVoiceQualityNotice | null {
		return this.activeValue;
	}

	reset(): void {
		this.baseline = null;
		this.previous = null;
		this.shown.clear();
		this.activeValue = null;
		this.lowered = false;
	}

	observe(next: FluxerVoiceQualityLimits): FluxerVoiceQualityNotice | null {
		const previous = this.previous;
		this.previous = next;
		if (!next.negotiated) {
			return null;
		}
		if (this.baseline == null || next.revision == null) {
			this.baseline ??= next;
			return null;
		}
		if (previous != null && previous.revision === next.revision) {
			return null;
		}
		if (this.lowered && (next.reason === VoiceQosReason.RESTORED || fluxerVoiceQualityRecovered(this.baseline, next))) {
			this.lowered = false;
			return this.show(FluxerVoiceQualityNotice.RESTORED);
		}
		if (!sameLimitsSequence(previous, next)) {
			if (!this.lowered) {
				this.baseline = next;
			}
			return null;
		}
		const notice = noticeFor(next.reason);
		if (notice == null || !fluxerVoiceQualityLowered(previous, next)) {
			return null;
		}
		this.lowered = true;
		if (this.shown.has(notice)) {
			return null;
		}
		this.shown.add(notice);
		return this.show(notice);
	}

	ownStreamOverLimit(): FluxerVoiceQualityNotice | null {
		this.lowered = true;
		if (this.shown.has(FluxerVoiceQualityNotice.OVER_LIMIT)) {
			return null;
		}
		this.shown.add(FluxerVoiceQualityNotice.OVER_LIMIT);
		return this.show(FluxerVoiceQualityNotice.OVER_LIMIT);
	}

	dismiss(): void {
		this.activeValue = null;
	}

	private show(notice: FluxerVoiceQualityNotice): FluxerVoiceQualityNotice {
		this.activeValue = notice;
		return notice;
	}
}

export interface FluxerVoiceQualitySession {
	on(event: 'qualityLimits', listener: (limits: FluxerVoiceQualityLimits) => void): unknown;
	on(event: 'qualityOverLimit', listener: () => void): unknown;
	on(event: 'closed', listener: () => void): unknown;
}

export class FluxerVoiceQuality {
	private session: FluxerVoiceQualitySession | null = null;
	private currentValue: FluxerVoiceQualityLimits | null = null;
	private readonly notices = new FluxerVoiceQualityNotices();
	private readonly listeners = new Set<() => void>();

	get current(): FluxerVoiceQualityLimits | null {
		return this.currentValue;
	}

	get notice(): FluxerVoiceQualityNotice | null {
		return this.notices.active;
	}

	attach(session: FluxerVoiceQualitySession): void {
		this.session = session;
		session.on('qualityLimits', (limits) => {
			if (this.session !== session) {
				return;
			}
			this.currentValue = limits;
			this.notices.observe(limits);
			this.notify();
		});
		session.on('qualityOverLimit', () => {
			if (this.session === session && this.notices.ownStreamOverLimit() != null) {
				this.notify();
			}
		});
		session.on('closed', () => {
			if (this.session === session) {
				this.session = null;
				this.currentValue = null;
				this.notices.reset();
				this.notify();
			}
		});
	}

	dismissNotice(): void {
		if (this.notices.active != null) {
			this.notices.dismiss();
			this.notify();
		}
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	private notify(): void {
		for (const listener of this.listeners) {
			listener();
		}
	}
}
