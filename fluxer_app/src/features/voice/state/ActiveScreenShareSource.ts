// SPDX-License-Identifier: AGPL-3.0-or-later

import type {TrackPublishOptions} from '@app/features/voice/call/CallModel';
import type {ScreenShareLimitClass, ScreenShareTarget} from '@app/features/voice/utils/ScreenShareOptions';
import type {
	StreamSettingsShareContext,
	WindowShareAudioScope,
} from '@app/features/voice/utils/StreamSettingsUpdatePolicy';
import {
	EMPTY_FLUXER_VOICE_DISPLAY_RATE,
	type FluxerVoiceDisplayRate,
	retargetFluxerVoiceDisplayRate,
	sampleFluxerVoiceDisplayRate,
} from '@fluxer/voice_client';
import {makeAutoObservable} from 'mobx';

export type ScreenSharePortalSurface = 'window' | 'monitor';

interface ActiveScreenShareSourceOptions {
	readonly isOwnWindow?: boolean;
	readonly portalSurface?: ScreenSharePortalSurface | null;
	readonly sourceName?: string | null;
}

export type PublishedScreenShareSource = 'web' | 'wayland' | 'device' | 'app' | 'display';

export type ScreenShareIngress = 'native' | 'renderer';

class ActiveScreenShareSource {
	sourceId: string | null = null;
	ownWindow = false;
	portalWindowShare = false;
	portalSurface: ScreenSharePortalSurface | null = null;
	sourceName: string | null = null;
	publishedSource: PublishedScreenShareSource | null = null;
	windowAudioScope: WindowShareAudioScope = 'window';
	pendingWindowAudioScope: WindowShareAudioScope | null = null;
	sourceDimensions: {width: number; height: number} | null = null;
	target: ScreenShareTarget | null = null;
	frozenDegradationPreference: NonNullable<TrackPublishOptions['degradationPreference']> | null = null;
	softwareEncoderClamped = false;
	limit: ScreenShareLimitClass | null = null;
	encoding = false;
	displayRate: FluxerVoiceDisplayRate = EMPTY_FLUXER_VOICE_DISPLAY_RATE;
	loweredFrameRate: number | null = null;
	ingress: ScreenShareIngress | null = null;
	screenCastPortalMissing = false;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	setPublishedSource(
		publishedSource: PublishedScreenShareSource,
		sourceId: string | null,
		options: ActiveScreenShareSourceOptions = {},
	): void {
		this.publishedSource = publishedSource;
		this.sourceId = sourceId;
		this.ownWindow = sourceId !== null && options.isOwnWindow === true;
		this.portalWindowShare = publishedSource === 'wayland' && options.portalSurface === 'window';
		this.portalSurface = publishedSource === 'wayland' ? (options.portalSurface ?? null) : null;
		this.sourceName = options.sourceName?.trim() || null;
		this.retargetDisplayRate();
	}

	private retargetDisplayRate(): void {
		const source = this.publishedSource === null ? null : `${this.publishedSource}:${this.sourceId ?? ''}`;
		this.displayRate = retargetFluxerVoiceDisplayRate(this.displayRate, this.target?.frameRate ?? null, source);
	}

	getSourceId(): string | null {
		return this.sourceId;
	}

	isOwnWindow(): boolean {
		return this.ownWindow;
	}

	getPublishedSource(): PublishedScreenShareSource | null {
		return this.publishedSource;
	}

	getPortalSurface(): ScreenSharePortalSurface | null {
		return this.portalSurface;
	}

	getSourceName(): string | null {
		return this.sourceName;
	}

	setSourceDimensions(dimensions: {width: number; height: number} | null): void {
		this.sourceDimensions = dimensions;
	}

	getSourceDimensions(): {width: number; height: number} | null {
		return this.sourceDimensions;
	}

	setTarget(target: ScreenShareTarget | null): void {
		if (target === null) {
			this.target = null;
			this.frozenDegradationPreference = null;
			this.softwareEncoderClamped = false;
			this.limit = null;
			this.encoding = false;
			this.displayRate = EMPTY_FLUXER_VOICE_DISPLAY_RATE;
			this.loweredFrameRate = null;
			return;
		}
		const degradationPreference = this.frozenDegradationPreference ?? target.degradationPreference;
		this.frozenDegradationPreference = degradationPreference;
		this.softwareEncoderClamped = this.softwareEncoderClamped || target.softwareEncoderClamped;
		this.target = {...target, degradationPreference};
		this.encoding = false;
		this.retargetDisplayRate();
	}

	setEncoding(encoding: boolean): void {
		this.encoding = encoding;
	}

	setLimit(limit: ScreenShareLimitClass | null): void {
		this.limit = limit;
	}

	getLimit(): ScreenShareLimitClass | null {
		return this.limit;
	}

	recordDisplayFrameRate(requestedFrameRate: number | null, reportedFrameRate: number | undefined): void {
		this.displayRate = sampleFluxerVoiceDisplayRate(this.displayRate, requestedFrameRate, reportedFrameRate);
	}

	getDisplayFrameRate(): number | null {
		return this.displayRate.frameRate;
	}

	setLoweredFrameRate(frameRate: number | null): void {
		this.loweredFrameRate = frameRate;
	}

	getLoweredFrameRate(): number | null {
		return this.loweredFrameRate;
	}

	isSoftwareEncoderClamped(): boolean {
		return this.softwareEncoderClamped;
	}

	getTarget(): ScreenShareTarget | null {
		return this.target;
	}

	getWindowAudioScope(): WindowShareAudioScope {
		return this.windowAudioScope;
	}

	setWindowAudioScope(scope: WindowShareAudioScope): void {
		this.windowAudioScope = scope;
	}

	getPendingWindowAudioScope(): WindowShareAudioScope {
		return this.pendingWindowAudioScope ?? this.windowAudioScope;
	}

	setPendingWindowAudioScope(scope: WindowShareAudioScope): void {
		this.pendingWindowAudioScope = scope;
	}

	clearPendingWindowAudioScope(): void {
		this.pendingWindowAudioScope = null;
	}

	setIngress(ingress: ScreenShareIngress | null): void {
		this.ingress = ingress;
	}

	getIngress(): ScreenShareIngress | null {
		return this.ingress;
	}

	markScreenCastPortalMissing(): void {
		this.screenCastPortalMissing = true;
	}

	isScreenCastPortalMissing(): boolean {
		return this.screenCastPortalMissing;
	}

	getShareContext(): StreamSettingsShareContext | null {
		if (this.publishedSource === 'app' || this.portalWindowShare) return 'app';
		if (this.publishedSource === 'device') return 'device';
		if (this.publishedSource === null) return null;
		return 'display';
	}

	clear(): void {
		this.sourceId = null;
		this.ownWindow = false;
		this.portalWindowShare = false;
		this.portalSurface = null;
		this.sourceName = null;
		this.publishedSource = null;
		this.windowAudioScope = 'window';
		this.pendingWindowAudioScope = null;
		this.sourceDimensions = null;
		this.target = null;
		this.frozenDegradationPreference = null;
		this.softwareEncoderClamped = false;
		this.limit = null;
		this.encoding = false;
		this.displayRate = EMPTY_FLUXER_VOICE_DISPLAY_RATE;
		this.loweredFrameRate = null;
		this.ingress = null;
	}
}

export default new ActiveScreenShareSource();
