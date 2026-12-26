// SPDX-License-Identifier: AGPL-3.0-or-later

import {getModSoundUrl} from '@app/features/mods/ModSoundRegistry';
import * as CustomSoundDB from '@app/features/notification/utils/CustomSoundDB';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {
	acquireSharedVoiceAudioContext,
	setVoiceAudioContextOutput,
	type VoiceOutputContextLease,
} from '@app/features/voice/engine/VoiceSharedAudioContext';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import cameraOffSound from '@app/media/sounds/camera-off.mp3';
import cameraOnSound from '@app/media/sounds/camera-on.mp3';
import deafSound from '@app/media/sounds/deaf.mp3';
import sameChannelMessageSound from '@app/media/sounds/in-channel-notification.ogg';
import incomingRingSound from '@app/media/sounds/incoming-ring.mp3';
import messageSound from '@app/media/sounds/message.mp3';
import muteSound from '@app/media/sounds/mute.mp3';
import outgoingRingSound from '@app/media/sounds/outgoing-ring.mp3';
import streamSound from '@app/media/sounds/stream-start.mp3';
import streamStopSound from '@app/media/sounds/stream-stop.mp3';
import undeafSound from '@app/media/sounds/undeaf.mp3';
import unmuteSound from '@app/media/sounds/unmute.mp3';
import userJoinSound from '@app/media/sounds/user-join.mp3';
import userLeaveSound from '@app/media/sounds/user-leave.mp3';
import userMoveSound from '@app/media/sounds/user-move.mp3';
import viewerJoinSound from '@app/media/sounds/viewer-join.mp3';
import viewerLeaveSound from '@app/media/sounds/viewer-leave.mp3';
import voiceDisconnectSound from '@app/media/sounds/voice-disconnect.mp3';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';

const logger = new Logger('SoundUtils');
export const BASE_SOUND_VOLUME = 0.4;
const MAX_EFFECTIVE_VOLUME = 0.8;
const MAX_CUSTOM_SOUND_GAIN = 2;
const MASTER_HEADROOM = 0.8;
const MIN_GAIN = 0.0001;
const DEFAULT_FADE_DURATION = 0.08;
const MAX_ACTIVE_ONE_SHOT_SOUNDS = 4;
export const SoundType = {
	Deaf: 'deaf',
	Undeaf: 'undeaf',
	Mute: 'mute',
	Unmute: 'unmute',
	Message: 'message',
	DirectMessage: 'direct-message',
	SameChannelMessage: 'same-channel-message',
	IncomingRing: 'incoming-ring',
	OutgoingRing: 'outgoing-ring',
	UserJoin: 'user-join',
	UserLeave: 'user-leave',
	UserMove: 'user-move',
	ViewerJoin: 'viewer-join',
	ViewerLeave: 'viewer-leave',
	VoiceDisconnect: 'voice-disconnect',
	CameraOn: 'camera-on',
	CameraOff: 'camera-off',
	ScreenShareStart: 'screen-share-start',
	ScreenShareStop: 'screen-share-stop',
	PttActivate: 'ptt-activate',
	PttDeactivate: 'ptt-deactivate',
} as const;

export type SoundType = ValueOf<typeof SoundType>;

const SOUND_FILES: Record<SoundType, string> = {
	[SoundType.Deaf]: deafSound,
	[SoundType.Undeaf]: undeafSound,
	[SoundType.Mute]: muteSound,
	[SoundType.Unmute]: unmuteSound,
	[SoundType.Message]: messageSound,
	[SoundType.DirectMessage]: messageSound,
	[SoundType.SameChannelMessage]: sameChannelMessageSound,
	[SoundType.IncomingRing]: incomingRingSound,
	[SoundType.OutgoingRing]: outgoingRingSound,
	[SoundType.UserJoin]: userJoinSound,
	[SoundType.UserLeave]: userLeaveSound,
	[SoundType.UserMove]: userMoveSound,
	[SoundType.ViewerJoin]: viewerJoinSound,
	[SoundType.ViewerLeave]: viewerLeaveSound,
	[SoundType.VoiceDisconnect]: voiceDisconnectSound,
	[SoundType.CameraOn]: cameraOnSound,
	[SoundType.CameraOff]: cameraOffSound,
	[SoundType.ScreenShareStart]: streamSound,
	[SoundType.ScreenShareStop]: streamStopSound,
	[SoundType.PttActivate]: unmuteSound,
	[SoundType.PttDeactivate]: muteSound,
};
const CALL_RELATED_SOUND_TYPES = new Set<SoundType>([
	SoundType.Deaf,
	SoundType.Undeaf,
	SoundType.Mute,
	SoundType.Unmute,
	SoundType.IncomingRing,
	SoundType.OutgoingRing,
	SoundType.UserJoin,
	SoundType.UserLeave,
	SoundType.UserMove,
	SoundType.ViewerJoin,
	SoundType.ViewerLeave,
	SoundType.VoiceDisconnect,
	SoundType.CameraOn,
	SoundType.CameraOff,
	SoundType.ScreenShareStart,
	SoundType.ScreenShareStop,
	SoundType.PttActivate,
	SoundType.PttDeactivate,
]);
const isCallRelatedSound = (type: SoundType): boolean => CALL_RELATED_SOUND_TYPES.has(type);

interface AudioInstance {
	audio: HTMLAudioElement;
	gainNode: GainNode;
	sourceNode: MediaElementAudioSourceNode;
	output: SoundOutput;
}

interface OneShotAudioInstance {
	audio: HTMLAudioElement;
	gainNode?: GainNode;
	sourceNode?: MediaElementAudioSourceNode;
	cleanup: () => void;
}

interface SoundOutput {
	readonly context: AudioContext;
	release(): void;
}

const activeSounds: Map<SoundType, AudioInstance> = new Map();
const activeOneShotSounds: Set<OneShotAudioInstance> = new Set();
const customSoundCache: Map<SoundType, string> = new Map();

let audioContext: AudioContext | null = null;
let callAudioContext: AudioContext | null = null;
let masterGainNode: GainNode | null = null;
let soundOutputDeviceIdResolver: (() => string | null) | null = null;
let lastAppliedContextSinkId: string | null = null;
let lastSinkContext: AudioContext | null = null;
let rejectedContextSinkId: string | null = null;

type SinkableAudioContext = AudioContext & {
	setSinkId?: (sinkId: string) => Promise<void>;
};

type SinkableAudioElement = HTMLAudioElement & {
	setSinkId?: (sinkId: string) => Promise<void>;
};

export function setSoundOutputDeviceIdResolver(resolver: () => string | null): void {
	soundOutputDeviceIdResolver = resolver;
}

const resolveSoundOutputSinkId = (): string | null => {
	const deviceId = soundOutputDeviceIdResolver?.();
	if (!deviceId) return null;
	if (rejectedContextSinkId && deviceId !== rejectedContextSinkId) {
		rejectedContextSinkId = null;
	}
	if (deviceId === rejectedContextSinkId) return '';
	return deviceId === 'default' ? '' : deviceId;
};

function isOutputDeviceNotFoundError(error: unknown): boolean {
	if (!error || typeof error !== 'object') return false;
	return Reflect.get(error, 'name') === 'NotFoundError';
}

const applySinkToContext = (ctx: AudioContext, sinkId: string): Promise<void> => {
	const sinkableContext = ctx as SinkableAudioContext;
	return typeof sinkableContext.setSinkId === 'function'
		? sinkableContext.setSinkId(sinkId)
		: setVoiceAudioContextOutput(ctx, sinkId);
};

const canApplySinkToContext = (ctx: AudioContext): boolean =>
	typeof (ctx as SinkableAudioContext).setSinkId === 'function' || isFluxerVoiceSwitchOn();

const applyOutputDeviceToSoundContext = (ctx: AudioContext): void => {
	if (lastSinkContext !== ctx) {
		lastSinkContext = ctx;
		lastAppliedContextSinkId = null;
	}
	const sinkId = resolveSoundOutputSinkId();
	if (sinkId === null) return;
	if (sinkId === lastAppliedContextSinkId) return;
	if (sinkId === '' && lastAppliedContextSinkId === null) return;
	if (!canApplySinkToContext(ctx)) return;
	const previousSinkId = lastAppliedContextSinkId;
	lastAppliedContextSinkId = sinkId;
	void applySinkToContext(ctx, sinkId).catch((error) => {
		if (sinkId !== '' && isOutputDeviceNotFoundError(error)) {
			rejectedContextSinkId = sinkId;
			lastAppliedContextSinkId = null;
			logger.debug('Sound output device was not found; falling back to default audio context output', {sinkId, error});
			void applySinkToContext(ctx, '')
				.then(() => {
					lastAppliedContextSinkId = '';
				})
				.catch((fallbackError) => {
					lastAppliedContextSinkId = previousSinkId;
					logger.debug('Failed to fall back to default sound output device for audio context', {
						sinkId,
						error: fallbackError,
					});
				});
			return;
		}
		lastAppliedContextSinkId = previousSinkId;
		logger.debug('Failed to apply sound output device to audio context', {sinkId, error});
	});
};

const applyOutputDeviceToAudioElement = (audio: HTMLAudioElement): void => {
	const sinkId = resolveSoundOutputSinkId();
	if (sinkId === null || sinkId === '') return;
	const sinkableElement = audio as SinkableAudioElement;
	if (typeof sinkableElement.setSinkId !== 'function') return;
	void sinkableElement.setSinkId(sinkId).catch((error) => {
		logger.debug('Failed to apply sound output device to audio element', {sinkId, error});
	});
};

const captureTaps: Set<AudioNode> = new Set();
const clamp = (value: number, min = 0, max = 1): number => Math.min(Math.max(value, min), max);
const disconnectNodes = (...nodes: Array<AudioNode | null | undefined>): void => {
	nodes.forEach((node) => {
		if (!node) return;
		try {
			node.disconnect();
		} catch {}
	});
};
const stopOneShotInstance = (instance: OneShotAudioInstance): void => {
	instance.audio.pause();
	instance.audio.currentTime = 0;
	instance.cleanup();
};
const trimActiveOneShotSounds = (): void => {
	while (activeOneShotSounds.size >= MAX_ACTIVE_ONE_SHOT_SOUNDS) {
		const oldest = activeOneShotSounds.values().next().value;
		if (!oldest) return;
		stopOneShotInstance(oldest);
	}
};
const getAudioContext = (): AudioContext => {
	if (!audioContext) {
		audioContext = new AudioContext();
	}
	return audioContext;
};
const getCallAudioContext = (): AudioContext => {
	if (!callAudioContext) {
		callAudioContext = new AudioContext();
	}
	return callAudioContext;
};
const getMasterGainNode = (): GainNode => {
	const ctx = getAudioContext();
	if (!masterGainNode || masterGainNode.context.state === 'closed') {
		masterGainNode = ctx.createGain();
		masterGainNode.gain.value = MASTER_HEADROOM;
		masterGainNode.connect(ctx.destination);
		for (const node of captureTaps) {
			try {
				masterGainNode.connect(node);
			} catch (error) {
				logger.warn('Failed to reconnect sound capture tap after master gain reset', error);
			}
		}
	}
	return masterGainNode;
};

export function getSoundCaptureAudioContext(): AudioContext {
	return getAudioContext();
}

export function getSoundCaptureMasterGainNode(): GainNode {
	return getMasterGainNode();
}

const soundCaptureActivationListeners: Set<() => void> = new Set();

export function isSoundCaptureActive(): boolean {
	return captureTaps.size > 0;
}

export function onSoundCaptureActivated(listener: () => void): () => void {
	soundCaptureActivationListeners.add(listener);
	return () => {
		soundCaptureActivationListeners.delete(listener);
	};
}

export function addSoundCaptureDestination(node: AudioNode): void {
	if (captureTaps.has(node)) return;
	const master = getMasterGainNode();
	const wasInactive = captureTaps.size === 0;
	captureTaps.add(node);
	if (wasInactive) {
		for (const listener of soundCaptureActivationListeners) {
			try {
				listener();
			} catch (error) {
				logger.warn('Sound capture activation listener failed', error);
			}
		}
	}
	try {
		master.connect(node);
	} catch (error) {
		logger.warn('Failed to attach sound capture destination', error);
	}
}

export function removeSoundCaptureDestination(node: AudioNode): void {
	if (!captureTaps.delete(node)) return;
	if (!masterGainNode) return;
	try {
		masterGainNode.disconnect(node);
	} catch {}
}

const resumeIfSuspended = async (ctx: AudioContext): Promise<AudioContext> => {
	if (ctx.state === 'suspended') {
		try {
			await ctx.resume();
		} catch {}
	}
	return ctx;
};
const UNLEASED_RELEASE = (): void => {};
const acquireCallSoundOutput = async (): Promise<VoiceOutputContextLease> => {
	if (!isFluxerVoiceSwitchOn()) {
		const ctx = await resumeIfSuspended(getCallAudioContext());
		applyOutputDeviceToSoundContext(ctx);
		return {context: ctx, release: UNLEASED_RELEASE};
	}
	const lease = acquireSharedVoiceAudioContext();
	if (!lease) throw new Error('No voice output AudioContext for call sounds');
	try {
		await resumeIfSuspended(lease.context);
		applyOutputDeviceToSoundContext(lease.context);
	} catch (error) {
		lease.release();
		throw error;
	}
	return lease;
};
const acquireSoundOutput = async (type: SoundType): Promise<SoundOutput> => {
	if (isCallRelatedSound(type)) return acquireCallSoundOutput();
	return {context: await resumeIfSuspended(getAudioContext()), release: UNLEASED_RELEASE};
};
const soundOutputNode = (type: SoundType, ctx: AudioContext): AudioNode =>
	isCallRelatedSound(type) ? ctx.destination : getMasterGainNode();
const resolveSoundGain = (type: SoundType, volume: number, isCustom: boolean): number => {
	if (!isCustom) return clamp(volume, 0, MAX_EFFECTIVE_VOLUME);
	const gain = clamp(volume / BASE_SOUND_VOLUME, 0, MAX_CUSTOM_SOUND_GAIN);
	return isCallRelatedSound(type) ? gain : gain / MASTER_HEADROOM;
};

export function acquireOutputAudioContext(): Promise<VoiceOutputContextLease> {
	return acquireCallSoundOutput();
}

export function routeOutputAudioContext(context: AudioContext): void {
	applyOutputDeviceToSoundContext(context);
}

const CALL_SOUND_WARM_HOLD_MS = 10_000;
let warmCallOutput: {lease: VoiceOutputContextLease; timer: ReturnType<typeof setTimeout>} | null = null;

export function warmCallSoundOutput(): void {
	if (typeof AudioContext === 'undefined' || !isFluxerVoiceSwitchOn()) return;
	void acquireCallSoundOutput().then(
		(lease) => {
			const previous = warmCallOutput;
			const timer = setTimeout(() => {
				if (warmCallOutput?.lease !== lease) return;
				warmCallOutput = null;
				lease.release();
			}, CALL_SOUND_WARM_HOLD_MS);
			warmCallOutput = {lease, timer};
			if (previous) {
				clearTimeout(previous.timer);
				previous.lease.release();
			}
		},
		(error: unknown) => {
			logger.debug('Could not resume the call sound output', {error});
		},
	);
}

const prewarmedSoundTypes = new Set<SoundType>();

export function prewarmSounds(types: ReadonlyArray<SoundType>): void {
	if (typeof Audio === 'undefined') return;
	for (const type of types) {
		if (prewarmedSoundTypes.has(type)) continue;
		prewarmedSoundTypes.add(type);
		void getSoundSource(type).then(
			({url}) => {
				const audio = createAudioElement(url);
				audio.load();
			},
			(error: unknown) => {
				prewarmedSoundTypes.delete(type);
				logger.debug('Could not prewarm a sound', {type, error});
			},
		);
	}
}

const fadeIn = (gainNode: GainNode, targetVolume: number, duration = DEFAULT_FADE_DURATION): void => {
	const now = gainNode.context.currentTime;
	gainNode.gain.cancelScheduledValues(now);
	gainNode.gain.setValueAtTime(MIN_GAIN, now);
	gainNode.gain.linearRampToValueAtTime(targetVolume, now + duration);
};
const fadeOut = (gainNode: GainNode, duration = DEFAULT_FADE_DURATION): Promise<void> => {
	return new Promise((resolve) => {
		const now = gainNode.context.currentTime;
		const currentVolume = gainNode.gain.value;
		if (currentVolume <= MIN_GAIN) {
			gainNode.gain.setValueAtTime(MIN_GAIN, now);
			resolve();
			return;
		}
		gainNode.gain.cancelScheduledValues(now);
		gainNode.gain.setValueAtTime(currentVolume, now);
		gainNode.gain.linearRampToValueAtTime(MIN_GAIN, now + duration);
		setTimeout(resolve, duration * 1000);
	});
};
const getSoundSource = async (type: SoundType): Promise<{url: string; isCustom: boolean}> => {
	const cachedUrl = customSoundCache.get(type);
	if (cachedUrl) {
		return {url: cachedUrl, isCustom: true};
	}
	const customSound = await CustomSoundDB.getCustomSound(type);
	if (!customSound) {
		const modUrl = getModSoundUrl(type);
		if (modUrl) return {url: modUrl, isCustom: true};
		return {url: SOUND_FILES[type], isCustom: false};
	}
	const url = URL.createObjectURL(customSound.blob);
	customSoundCache.set(type, url);
	return {url, isCustom: true};
};
const createAudioElement = (src: string): HTMLAudioElement => {
	const audio = new Audio();
	audio.crossOrigin = 'anonymous';
	audio.src = src;
	audio.preload = 'auto';
	return audio;
};
const isAutoplayBlockedError = (error: unknown): boolean => {
	if (!error || typeof error !== 'object') return false;
	const name = (
		error as {
			name?: string;
		}
	).name;
	return name === 'NotAllowedError' || name === 'AbortError';
};
const playOneShotSound = async (
	type: SoundType,
	volume: number,
	onAutoplayBlocked?: () => void,
	signal?: AbortSignal,
): Promise<HTMLAudioElement | null> => {
	if (signal?.aborted) return null;
	const soundSource = await getSoundSource(type);
	if (signal?.aborted) return null;
	const audio = createAudioElement(soundSource.url);
	audio.currentTime = 0;
	audio.loop = false;
	const effectiveVolume = resolveSoundGain(type, volume, soundSource.isCustom);
	let sourceNode: MediaElementAudioSourceNode | undefined;
	let gainNode: GainNode | undefined;
	let output: SoundOutput | null = null;
	const applyElementOutput = (): void => {
		audio.volume = clamp(effectiveVolume);
		if (isCallRelatedSound(type)) {
			applyOutputDeviceToAudioElement(audio);
		}
	};
	try {
		output = await acquireSoundOutput(type);
		const ctx = output.context;
		if (signal?.aborted) {
			output.release();
			return null;
		}
		if (ctx.state !== 'suspended') {
			sourceNode = ctx.createMediaElementSource(audio);
			gainNode = ctx.createGain();
			gainNode.gain.value = effectiveVolume;
			sourceNode.connect(gainNode);
			gainNode.connect(soundOutputNode(type, ctx));
			audio.volume = 1;
		} else {
			output.release();
			output = null;
			applyElementOutput();
		}
	} catch (error) {
		output?.release();
		output = null;
		logger.debug('Falling back to direct element playback for one-shot sound', {type, error});
		applyElementOutput();
	}
	let cleanedUp = false;
	let abortPlayback: (() => void) | null = null;
	const instance: OneShotAudioInstance = {
		audio,
		gainNode,
		sourceNode,
		cleanup: () => {
			if (cleanedUp) return;
			cleanedUp = true;
			activeOneShotSounds.delete(instance);
			audio.removeEventListener('ended', instance.cleanup);
			audio.removeEventListener('error', instance.cleanup);
			if (abortPlayback) signal?.removeEventListener('abort', abortPlayback);
			disconnectNodes(sourceNode, gainNode);
			output?.release();
		},
	};
	abortPlayback = () => {
		audio.pause();
		audio.removeAttribute('src');
		audio.load();
		instance.cleanup();
	};
	audio.addEventListener('ended', instance.cleanup);
	audio.addEventListener('error', instance.cleanup);
	if (signal?.aborted) {
		abortPlayback();
		return null;
	}
	signal?.addEventListener('abort', abortPlayback, {once: true});
	trimActiveOneShotSounds();
	activeOneShotSounds.add(instance);
	try {
		await audio.play();
		if (signal?.aborted) {
			abortPlayback();
			return null;
		}
		return audio;
	} catch (error) {
		instance.cleanup();
		if (signal?.aborted) {
			return null;
		}
		if (isAutoplayBlockedError(error)) {
			logger.debug('Autoplay blocked; dropping sound', {type});
			onAutoplayBlocked?.();
		} else {
			logger.warn(`Failed to play sound ${type}:`, error);
		}
		return null;
	}
};

export async function playSound(
	type: SoundType,
	loop = false,
	volume = BASE_SOUND_VOLUME,
	onAutoplayBlocked?: () => void,
	signal?: AbortSignal,
): Promise<HTMLAudioElement | null> {
	const activeSound = activeSounds.get(type);
	if (loop && activeSound && !activeSound.audio.paused) {
		return null;
	}
	try {
		if (!loop) {
			return await playOneShotSound(type, volume, onAutoplayBlocked, signal);
		}
		return await playLoopedSound(type, volume, onAutoplayBlocked);
	} catch (error) {
		logger.warn(`Failed to initialize or play sound ${type}:`, error);
		return null;
	}
}

async function playLoopedSound(
	type: SoundType,
	volume: number,
	onAutoplayBlocked?: () => void,
): Promise<HTMLAudioElement | null> {
	const output = await acquireSoundOutput(type);
	try {
		const ctx = output.context;
		if (ctx.state === 'suspended') {
			logger.debug('Audio context still suspended; skipping sound', {type});
			onAutoplayBlocked?.();
			output.release();
			return null;
		}
		const soundSource = await getSoundSource(type);
		const audio = createAudioElement(soundSource.url);
		audio.currentTime = 0;
		audio.loop = true;
		const sourceNode = ctx.createMediaElementSource(audio);
		const gainNode = ctx.createGain();
		sourceNode.connect(gainNode);
		gainNode.connect(soundOutputNode(type, ctx));
		fadeIn(gainNode, resolveSoundGain(type, volume, soundSource.isCustom));
		const instance: AudioInstance = {
			audio,
			gainNode,
			sourceNode,
			output,
		};
		const playPromise = audio.play();
		if (playPromise) {
			try {
				await playPromise;
			} catch (error) {
				if (isAutoplayBlockedError(error)) {
					logger.debug('Autoplay blocked; dropping sound', {type});
					onAutoplayBlocked?.();
				} else {
					logger.warn(`Failed to play sound ${type}:`, error);
				}
				disconnectNodes(sourceNode, gainNode);
				output.release();
				return null;
			}
		}
		const replaced = activeSounds.get(type);
		activeSounds.set(type, instance);
		if (replaced) {
			replaced.audio.pause();
			disconnectNodes(replaced.sourceNode, replaced.gainNode);
			replaced.output.release();
		}
		return audio;
	} catch (error) {
		output.release();
		throw error;
	}
}

export function clearCustomSoundCache(type?: SoundType): void {
	if (type) {
		const cachedUrl = customSoundCache.get(type);
		if (cachedUrl) {
			URL.revokeObjectURL(cachedUrl);
			customSoundCache.delete(type);
		}
		return;
	}
	customSoundCache.forEach((url) => {
		URL.revokeObjectURL(url);
	});
	customSoundCache.clear();
}

export async function stopSound(type: SoundType): Promise<void> {
	const activeSound = activeSounds.get(type);
	if (!activeSound) return;
	activeSounds.delete(type);
	const {audio, gainNode, sourceNode, output} = activeSound;
	try {
		await fadeOut(gainNode, 0.08);
	} catch {}
	audio.pause();
	audio.currentTime = 0;
	audio.loop = false;
	disconnectNodes(sourceNode, gainNode);
	output.release();
}

export async function stopAllSounds(): Promise<void> {
	const stopPromises: Array<Promise<void>> = [];
	activeSounds.forEach((_, type) => {
		stopPromises.push(stopSound(type));
	});
	activeOneShotSounds.forEach(({audio, cleanup}) => {
		audio.pause();
		audio.currentTime = 0;
		cleanup();
	});
	activeOneShotSounds.clear();
	await Promise.all(stopPromises);
}
