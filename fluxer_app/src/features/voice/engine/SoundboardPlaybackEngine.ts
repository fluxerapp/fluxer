// SPDX-License-Identifier: AGPL-3.0-or-later

import {wrapDesktopLocalResourceURL} from '@app/features/messaging/utils/DesktopResourceUrl';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import StreamerMode from '@app/features/streamer_mode/state/StreamerMode';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import Sound from '@app/features/ui/state/Sound';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import {waitForVoiceJoinChimeSequence} from '@app/features/voice/engine/VoiceSelfJoinChime';
import {acquireSharedVoiceAudioContext} from '@app/features/voice/engine/VoiceSharedAudioContext';
import SoundboardEffects, {type VoiceChannelEffectEmoji} from '@app/features/voice/state/SoundboardEffects';
import SoundboardPrefs from '@app/features/voice/state/SoundboardPrefs';
import VoiceRegionTeleport from '@app/features/voice/state/VoiceRegionTeleport';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {soundboardSoundUrl} from '@app/features/voice/utils/SoundboardSoundUrl';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {soundboardSoundGain} from '@app/features/voice/utils/VoiceVolumeUtils';

const logger = new Logger('SoundboardPlaybackEngine');

const BUFFER_CACHE_LIMIT = 32;
const DECODE_SAMPLE_RATE_HZ = 48_000;
const GAIN_RAMP_SECONDS = 0.01;
const MAX_CONCURRENT_SOUNDS_PER_CHANNEL = 3;

interface SoundboardEffectPlayback {
	userId: string;
	channelId: string;
	soundId: string;
	soundVolume: number;
	emoji: VoiceChannelEffectEmoji | null;
	connectedToChannel: () => boolean;
	inChannel: () => boolean;
}

interface EntrancePlayback extends SoundboardEffectPlayback {
	own: boolean;
}

interface VoiceOutputPlayback {
	stop(): void;
	setGain(value: number): void;
}

class SoundboardPlaybackEngine {
	private decodeContext: OfflineAudioContext | null = null;
	private bufferCache: Map<string, AudioBuffer> = new Map();
	private readonly playingByChannel = new Map<string, Map<string, VoiceOutputPlayback>>();

	private claimSlot(effect: SoundboardEffectPlayback): boolean {
		const playing = this.playingByChannel.get(effect.channelId);
		if (!playing) return true;
		const previous = playing.get(effect.userId);
		if (previous) {
			playing.delete(effect.userId);
			previous.stop();
		}
		return playing.size < MAX_CONCURRENT_SOUNDS_PER_CHANNEL;
	}

	private holdSlot(effect: SoundboardEffectPlayback, playback: VoiceOutputPlayback): void {
		let playing = this.playingByChannel.get(effect.channelId);
		if (!playing) {
			playing = new Map();
			this.playingByChannel.set(effect.channelId, playing);
		}
		playing.set(effect.userId, playback);
	}

	private releaseSlot(effect: SoundboardEffectPlayback, playback: VoiceOutputPlayback | null): void {
		const playing = this.playingByChannel.get(effect.channelId);
		if (!playing || playback === null || playing.get(effect.userId) !== playback) return;
		playing.delete(effect.userId);
		if (playing.size === 0) this.playingByChannel.delete(effect.channelId);
	}

	private ensureDecodeContext(): OfflineAudioContext | null {
		if (this.decodeContext) return this.decodeContext;
		if (typeof OfflineAudioContext !== 'function') return null;
		try {
			this.decodeContext = new OfflineAudioContext({numberOfChannels: 2, length: 1, sampleRate: DECODE_SAMPLE_RATE_HZ});
			return this.decodeContext;
		} catch (error) {
			logger.warn('Failed to create the soundboard decoder', {error});
			return null;
		}
	}

	private startOnVoiceOutput(
		buffer: AudioBuffer,
		gainValue: number,
		onEnded: () => void = () => {},
	): VoiceOutputPlayback | null {
		const lease = acquireSharedVoiceAudioContext();
		if (!lease) return null;
		const ctx = lease.context;
		if (ctx.state === 'suspended') {
			void ctx.resume().catch((error) => {
				logger.debug('Voice output resume rejected for a soundboard sound', {error});
			});
		}
		try {
			const source = ctx.createBufferSource();
			source.buffer = buffer;
			const gain = ctx.createGain();
			gain.gain.value = gainValue;
			source.connect(gain).connect(ctx.destination);
			let phase: 'playing' | 'stopping' | 'ended' = 'playing';
			const rampGain = (value: number) => {
				const now = ctx.currentTime;
				gain.gain.cancelScheduledValues(now);
				gain.gain.setValueAtTime(gain.gain.value, now);
				gain.gain.linearRampToValueAtTime(value, now + GAIN_RAMP_SECONDS);
			};
			const end = () => {
				if (phase === 'ended') return;
				phase = 'ended';
				source.onended = null;
				source.disconnect();
				gain.disconnect();
				lease.release();
				onEnded();
			};
			source.onended = end;
			source.start();
			return {
				stop: () => {
					if (phase !== 'playing') return;
					if (ctx.state !== 'running') {
						source.stop();
						end();
						return;
					}
					phase = 'stopping';
					rampGain(0);
					source.stop(ctx.currentTime + GAIN_RAMP_SECONDS);
				},
				setGain: (value) => {
					if (phase !== 'playing') return;
					rampGain(value);
				},
			};
		} catch (error) {
			lease.release();
			throw error;
		}
	}

	private async fetchBuffer(soundId: string): Promise<AudioBuffer | null> {
		const cached = this.bufferCache.get(soundId);
		if (cached) {
			this.bufferCache.delete(soundId);
			this.bufferCache.set(soundId, cached);
			return cached;
		}
		const ctx = this.ensureDecodeContext();
		if (!ctx) return null;
		const url = soundboardSoundUrl(soundId);
		try {
			const response = await fetch(wrapDesktopLocalResourceURL(url), {cache: 'force-cache'});
			if (!response.ok) {
				logger.warn('Soundboard sound fetch failed', {soundId, status: response.status});
				return null;
			}
			const buffer = await ctx.decodeAudioData(await response.arrayBuffer());
			this.bufferCache.set(soundId, buffer);
			while (this.bufferCache.size > BUFFER_CACHE_LIMIT) {
				const firstKey = this.bufferCache.keys().next().value;
				if (!firstKey) break;
				this.bufferCache.delete(firstKey);
			}
			return buffer;
		} catch (error) {
			logger.warn('Soundboard sound decode failed', {soundId, error});
			return null;
		}
	}

	private silenced(effect: SoundboardEffectPlayback): boolean {
		if (isStageChannelId(effect.channelId)) return true;
		if (SoundboardPrefs.isSoundboardMuted(effect.userId)) return true;
		return false;
	}

	private outputBlocked(): boolean {
		return getEffectiveAudioState().effectiveDeaf || StreamerMode.shouldDisableSounds;
	}

	private callEffectAudible(effect: SoundboardEffectPlayback, inChannel: () => boolean): boolean {
		return inChannel() && !this.silenced(effect) && !this.outputBlocked();
	}

	private entranceAudible(effect: SoundboardEffectPlayback, own: boolean, inChannel: () => boolean): boolean {
		return (
			this.callEffectAudible(effect, inChannel) &&
			Sound.getSoundEnabled() &&
			(own || SoundboardPrefs.playOthersEntranceSounds)
		);
	}

	private async play(effect: SoundboardEffectPlayback, audible: (inChannel: () => boolean) => boolean): Promise<void> {
		const buffer = await this.fetchBuffer(effect.soundId);
		if (!buffer || !audible(effect.connectedToChannel)) return;
		const gainOf = () =>
			soundboardSoundGain(
				effect.soundVolume,
				SoundboardPrefs.soundboardVolume,
				VoiceSettings.getOutputVolume(),
				Sound.getMasterVolume(),
			);
		let playback: VoiceOutputPlayback | null = null;
		let effectToken: number | null = null;
		const stopFollowing = safeReaction(
			() => (audible(effect.inChannel) ? gainOf() : null),
			(gainValue) => {
				if (gainValue !== null) {
					playback?.setGain(gainValue);
					return;
				}
				playback?.stop();
				if (effectToken !== null) SoundboardEffects.clear(effect.userId, effectToken);
			},
		);
		if (!this.claimSlot(effect)) {
			stopFollowing();
			return;
		}
		try {
			playback = this.startOnVoiceOutput(buffer, gainOf(), () => {
				stopFollowing();
				this.releaseSlot(effect, playback);
			});
		} catch (error) {
			stopFollowing();
			logger.warn('Failed to play a soundboard sound', {soundId: effect.soundId, error});
			return;
		}
		if (!playback) {
			stopFollowing();
			return;
		}
		this.holdSlot(effect, playback);
		effectToken = SoundboardEffects.show(effect.userId, effect.soundId, effect.emoji, buffer.duration * 1000);
	}

	async playSoundboardEffect(effect: SoundboardEffectPlayback): Promise<void> {
		const audible = (inChannel: () => boolean) => this.callEffectAudible(effect, inChannel);
		if (!audible(effect.connectedToChannel)) return;
		await this.play(effect, audible);
	}

	async playEntranceEffect(params: EntrancePlayback): Promise<void> {
		const {own, ...effect} = params;
		if (isStageChannelId(effect.channelId)) return;
		const sequence = waitForVoiceJoinChimeSequence({userId: effect.userId, channelId: effect.channelId});
		if (sequence === null && own) return;
		const result = sequence ? await sequence : null;
		if (result === 'expired-before-start') return;
		if (!effect.connectedToChannel()) return;
		if (VoiceRegionTeleport.shouldSuppressRejoinSounds()) return;
		if (this.silenced(effect)) return;
		if (!own && !SoundboardPrefs.playOthersEntranceSounds) {
			if (result !== 'started') SoundCommands.playSound(SoundType.UserJoin);
			return;
		}
		const audible = (inChannel: () => boolean) => this.entranceAudible(effect, own, inChannel);
		if (!audible(effect.connectedToChannel)) return;
		await this.play(effect, audible);
	}

	async previewBlob(blob: Blob, soundVolume: number): Promise<void> {
		const ctx = this.ensureDecodeContext();
		if (!ctx) return;
		try {
			const buffer = await ctx.decodeAudioData(await blob.arrayBuffer());
			this.startOnVoiceOutput(
				buffer,
				soundboardSoundGain(
					soundVolume,
					SoundboardPrefs.soundboardVolume,
					VoiceSettings.getOutputVolume(),
					Sound.getMasterVolume(),
				),
			);
		} catch (error) {
			logger.warn('Failed to preview a soundboard upload', {error});
		}
	}

	async previewSound(soundId: string, soundVolume: number): Promise<void> {
		const buffer = await this.fetchBuffer(soundId);
		if (!buffer) return;
		try {
			this.startOnVoiceOutput(
				buffer,
				soundboardSoundGain(
					soundVolume,
					SoundboardPrefs.soundboardVolume,
					VoiceSettings.getOutputVolume(),
					Sound.getMasterVolume(),
				),
			);
		} catch (error) {
			logger.warn('Failed to preview a soundboard sound', {soundId, error});
		}
	}
}

const instance = new SoundboardPlaybackEngine();

export default instance;
