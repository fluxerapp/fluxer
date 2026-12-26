// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {
	resolveStreamAudioPref,
	type StreamAudioPref,
	sameStreamAudioPref,
	streamAudioPrefWithMute,
	streamAudioPrefWithVolume,
} from '@app/features/voice/state/StreamAudioPrefsModel';
import {
	clampRemoteVoiceVolumePercent,
	cubicStoredVoiceVolumePercent,
	recalibrateStoredVoiceVolumePercent,
} from '@app/features/voice/utils/VoiceVolumeUtils';
import {
	STREAM_AUDIO_PREFS_PRUNE_INTERVAL_MS,
	STREAM_AUDIO_PREFS_TOUCH_INTERVAL_MS,
	STREAM_AUDIO_PREFS_TTL_MS,
} from '@fluxer/constants/src/StreamConstants';
import {makeAutoObservable} from 'mobx';

const logger = new Logger('StreamAudioPrefs');

interface StreamAudioPrefsEntry {
	volume: number;
	muted: boolean;
	lastAccessed: number;
}

class StreamAudioPrefs {
	entries: Record<string, StreamAudioPrefsEntry> = {};
	byUser: Record<string, StreamAudioPref> = {};
	outputVolumeRecalibratedV1 = false;
	volumeCurveCubicV1 = false;
	audioPrefsRevision = 0;
	private pruneIntervalId: number | null = null;
	private listeners = new Set<() => void>();

	constructor() {
		makeAutoObservable<this, 'pruneIntervalId' | 'listeners' | 'notifyListeners' | 'hasAnyEntries' | 'resolve'>(
			this,
			{
				pruneIntervalId: false,
				listeners: false,
				hasEntry: false,
				getVolume: false,
				isMuted: false,
				resolve: false,
				notifyListeners: false,
				hasAnyEntries: false,
			},
			{autoBind: true},
		);
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makePersistent(this, 'StreamAudioPrefs', [
			'entries',
			'byUser',
			'outputVolumeRecalibratedV1',
			'volumeCurveCubicV1',
		]);
		this.applyOutputVolumeRecalibration();
		this.applyVolumeCurveCubic();
		if (this.hasAnyEntries()) {
			this.startPruneInterval();
		}
	}

	private applyOutputVolumeRecalibration(): void {
		if (this.outputVolumeRecalibratedV1) {
			return;
		}
		this.entries = Object.fromEntries(
			Object.entries(this.entries).map(([streamKey, entry]) => [
				streamKey,
				{...entry, volume: recalibrateStoredVoiceVolumePercent(entry.volume)},
			]),
		);
		this.outputVolumeRecalibratedV1 = true;
	}

	private applyVolumeCurveCubic(): void {
		if (this.volumeCurveCubicV1) {
			return;
		}
		this.entries = Object.fromEntries(
			Object.entries(this.entries).map(([streamKey, entry]) => [
				streamKey,
				{...entry, volume: cubicStoredVoiceVolumePercent(entry.volume)},
			]),
		);
		this.byUser = Object.fromEntries(
			Object.entries(this.byUser).map(([userId, pref]) => [
				userId,
				{...pref, volume: cubicStoredVoiceVolumePercent(pref.volume)},
			]),
		);
		this.volumeCurveCubicV1 = true;
	}

	hasEntry(streamKey: string): boolean {
		return streamKey in this.entries;
	}

	private resolve(streamKey: string, userId: string | null): StreamAudioPref {
		return resolveStreamAudioPref(this.entries, isFluxerVoiceSwitchOn() ? this.byUser : {}, streamKey, userId);
	}

	getVolume(streamKey: string, userId: string | null): number {
		return clampRemoteVoiceVolumePercent(this.resolve(streamKey, userId).volume, isFluxerVoiceSwitchOn());
	}

	isMuted(streamKey: string, userId: string | null): boolean {
		return this.resolve(streamKey, userId).muted;
	}

	setVolume(streamKey: string, userId: string, volume: number): void {
		const next = streamAudioPrefWithVolume(
			this.resolve(streamKey, userId),
			clampRemoteVoiceVolumePercent(volume, isFluxerVoiceSwitchOn()),
		);
		if (this.write(streamKey, userId, next)) {
			logger.debug('Set stream volume', {streamKey, volume: next.volume, muted: next.muted});
		}
	}

	setMuted(streamKey: string, userId: string, muted: boolean): void {
		const next = streamAudioPrefWithMute(this.resolve(streamKey, userId), muted);
		if (this.write(streamKey, userId, next)) {
			logger.debug('Set stream mute', {streamKey, muted});
		}
	}

	private write(streamKey: string, userId: string, next: StreamAudioPref): boolean {
		const keepsUser = isFluxerVoiceSwitchOn();
		const userUnchanged = !keepsUser || sameStreamAudioPref(this.byUser[userId], next);
		if (sameStreamAudioPref(this.entries[streamKey], next) && userUnchanged) {
			this.touchStream(streamKey);
			return false;
		}
		this.entries = {
			...this.entries,
			[streamKey]: {volume: next.volume, muted: next.muted, lastAccessed: Date.now()},
		};
		if (keepsUser) this.byUser = {...this.byUser, [userId]: {volume: next.volume, muted: next.muted}};
		this.audioPrefsRevision += 1;
		this.startPruneInterval();
		this.notifyListeners();
		return true;
	}

	touchStream(streamKey: string): void {
		const existing = this.entries[streamKey];
		if (!existing) return;
		const now = Date.now();
		if (now - existing.lastAccessed < STREAM_AUDIO_PREFS_TOUCH_INTERVAL_MS) return;
		this.entries = {
			...this.entries,
			[streamKey]: {
				...existing,
				lastAccessed: now,
			},
		};
		this.startPruneInterval();
	}

	private startPruneInterval(): void {
		if (this.pruneIntervalId != null) {
			return;
		}
		this.pruneIntervalId = window.setInterval(() => {
			this.pruneExpiredEntries();
		}, STREAM_AUDIO_PREFS_PRUNE_INTERVAL_MS);
	}

	private pruneExpiredEntries(): void {
		const cutoff = Date.now() - STREAM_AUDIO_PREFS_TTL_MS;
		const nextEntries = {...this.entries};
		let removedCount = 0;
		for (const [streamKey, entry] of Object.entries(this.entries)) {
			if (entry.lastAccessed < cutoff) {
				delete nextEntries[streamKey];
				removedCount += 1;
			}
		}
		if (removedCount > 0) {
			this.entries = nextEntries;
			this.audioPrefsRevision += 1;
			this.notifyListeners();
			logger.debug('Pruned stream audio prefs', {removedCount});
		}
		this.stopPruneIntervalIfIdle();
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	private notifyListeners(): void {
		for (const listener of [...this.listeners]) {
			listener();
		}
	}

	private hasAnyEntries(): boolean {
		for (const _streamKey in this.entries) {
			return true;
		}
		return false;
	}

	private stopPruneIntervalIfIdle(): void {
		if (this.hasAnyEntries()) return;
		if (this.pruneIntervalId == null) return;
		window.clearInterval(this.pruneIntervalId);
		this.pruneIntervalId = null;
	}
}

export default new StreamAudioPrefs();
