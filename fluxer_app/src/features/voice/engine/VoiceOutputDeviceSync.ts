// SPDX-License-Identifier: AGPL-3.0-or-later

import {isPendingMigratedDeviceId} from '@app/features/app/domain_migration/DomainMigrationDeviceRemap';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {RemoteAudioTrack, Room} from '@app/features/voice/call/CallModel';
import {
	setFluxerVoiceOutputDevice,
	setFluxerVoiceStreamsOutputDevice,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {reportVoiceOutputSink} from '@app/features/voice/engine/VoiceOutputSinkEvents';
import {
	canRouteVoiceAudioContextOutput,
	setVoiceAudioContextOutput,
} from '@app/features/voice/engine/VoiceSharedAudioContext';
import {
	nativeStreamsOutputDeviceId,
	roomSplitsStreamsOutput,
	streamsOutputDeviceId,
} from '@app/features/voice/engine/VoiceStreamsOutput';
import {VoiceTrackKind} from '@app/features/voice/engine/VoiceTrackSource';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {voiceDeviceManager} from '@app/features/voice/utils/VoiceDeviceManager';

const logger = new Logger('VoiceOutputDeviceSync');

interface SinkableAudioContext extends AudioContext {
	setSinkId?: (
		sinkId:
			| string
			| {
					type: 'none';
			  },
	) => Promise<void>;
}

type SinkableMediaElement = HTMLMediaElement & {
	setSinkId?: (sinkId: string) => Promise<void>;
};

function normalizeSinkIdForBrowserApi(deviceId: string): string {
	return deviceId === 'default' ? '' : deviceId;
}

function isDeviceMissingError(error: unknown): boolean {
	if (!(error instanceof Error)) return false;
	if (error.name === 'NotFoundError') return true;
	return /not\s+found/i.test(error.message);
}

function isSinkableAudioContext(value: unknown): value is SinkableAudioContext {
	if (typeof value !== 'object' || value === null) return false;
	const candidate = value as {setSinkId?: unknown};
	return candidate.setSinkId === undefined || typeof candidate.setSinkId === 'function';
}

function getRoomAudioContext(room: Room): SinkableAudioContext | null {
	const audioContext: unknown = Reflect.get(room, 'audioContext');
	return isSinkableAudioContext(audioContext) ? audioContext : null;
}

function isRoomWebAudioMixEnabled(room: Room): boolean {
	const options: unknown = Reflect.get(room, 'options');
	if (typeof options !== 'object' || options === null) return false;
	return Boolean((options as {webAudioMix?: unknown}).webAudioMix);
}

function supportsMediaElementSetSinkId(): boolean {
	if (typeof HTMLMediaElement === 'undefined') return false;
	return 'setSinkId' in HTMLMediaElement.prototype;
}

function canRoomSwitchAudioOutput(room: Room): boolean {
	if (!isRoomWebAudioMixEnabled(room)) return supportsMediaElementSetSinkId();
	const audioContext = getRoomAudioContext(room);
	if (!audioContext) return true;
	return typeof audioContext.setSinkId === 'function' || canRouteVoiceAudioContextOutput(audioContext);
}

function resolveLiveKitSwitchDeviceId(room: Room, deviceId: string): string {
	if (isRoomWebAudioMixEnabled(room)) return deviceId;
	return normalizeSinkIdForBrowserApi(deviceId);
}

function isSinkableMediaElement(value: unknown): value is SinkableMediaElement {
	if (typeof HTMLMediaElement === 'undefined') return false;
	return value instanceof HTMLMediaElement;
}

function getAttachedElements(track: RemoteAudioTrack | undefined): ReadonlyArray<SinkableMediaElement> {
	if (!track) return [];
	const attachedElements: unknown = Reflect.get(track, 'attachedElements');
	if (!Array.isArray(attachedElements)) return [];
	return attachedElements.filter(isSinkableMediaElement);
}

function resolveOutputSinkDeviceId(savedDeviceId: string, outputDevices: ReadonlyArray<MediaDeviceInfo>): string {
	if (savedDeviceId === 'default' || outputDevices.length === 0) return savedDeviceId;
	if (outputDevices.some((device) => device.deviceId === savedDeviceId)) return savedDeviceId;
	return 'default';
}

async function resolveAvailableOutputDeviceId(deviceId: string): Promise<string> {
	if (deviceId === 'default') {
		return deviceId;
	}
	const state = await voiceDeviceManager.ensureDevices({requestPermissions: false});
	const sinkDeviceId = resolveOutputSinkDeviceId(deviceId, state.outputDevices);
	if (sinkDeviceId !== deviceId && !isPendingMigratedDeviceId(deviceId)) {
		logger.warn('Selected audio output device is unavailable; playing on the default device until it returns', {
			deviceId,
		});
	}
	return sinkDeviceId;
}

interface OutputSinkResult {
	readonly applied: boolean;
	readonly sinkDeviceId: string;
}

async function applyOutputDeviceToWebAudioMixer(room: Room, deviceId: string): Promise<OutputSinkResult> {
	const audioContext = getRoomAudioContext(room);
	if (!audioContext) {
		return {applied: true, sinkDeviceId: deviceId};
	}
	const applySink = (sinkId: string) =>
		audioContext.setSinkId ? audioContext.setSinkId(sinkId) : setVoiceAudioContextOutput(audioContext, sinkId);
	const sinkId = normalizeSinkIdForBrowserApi(deviceId);
	try {
		await applySink(sinkId);
	} catch (error) {
		if (isDeviceMissingError(error)) {
			logger.warn('Web Audio mixer sink no longer available', {deviceId});
			if (deviceId === 'default') return {applied: true, sinkDeviceId: deviceId};
			try {
				await applySink('');
			} catch (fallbackError) {
				logger.warn('Failed to fall back Web Audio mixer sink to default', {deviceId, error: fallbackError});
				return {applied: false, sinkDeviceId: deviceId};
			}
			return {applied: true, sinkDeviceId: 'default'};
		}
		throw error;
	}
	return {applied: true, sinkDeviceId: deviceId};
}

type SinkSetter = (sinkId: string) => Promise<void>;

function collectAttachedSinkSetters(room: Room): Array<SinkSetter> {
	const setters: Array<SinkSetter> = [];
	room.remoteParticipants.forEach((participant) => {
		participant.audioTrackPublications.forEach((publication) => {
			if (publication.kind !== VoiceTrackKind.Audio) return;
			const track = publication.track as RemoteAudioTrack | undefined;
			if (track?.kind === VoiceTrackKind.Audio && typeof track.setSinkId === 'function') {
				setters.push((sinkId) => track.setSinkId(sinkId));
				return;
			}
			for (const element of getAttachedElements(track)) {
				const setSinkId = element.setSinkId;
				if (typeof setSinkId === 'function') {
					setters.push((sinkId) => setSinkId.call(element, sinkId));
				}
			}
		});
	});
	return setters;
}

async function applySinkWithDefaultFallback(setSink: SinkSetter, deviceId: string): Promise<OutputSinkResult> {
	try {
		await setSink(normalizeSinkIdForBrowserApi(deviceId));
		return {applied: true, sinkDeviceId: deviceId};
	} catch (error) {
		if (!isDeviceMissingError(error)) {
			logger.warn('Failed to apply audio output device to attached audio element', {deviceId, error});
			return {applied: false, sinkDeviceId: deviceId};
		}
		logger.warn('Audio element sink no longer available', {deviceId});
		if (deviceId === 'default') return {applied: true, sinkDeviceId: deviceId};
		try {
			await setSink('');
			return {applied: true, sinkDeviceId: 'default'};
		} catch (fallbackError) {
			logger.warn('Failed to fall back audio element sink to default', {deviceId, error: fallbackError});
			return {applied: false, sinkDeviceId: deviceId};
		}
	}
}

async function applyOutputDeviceToAttachedElements(room: Room, deviceId: string): Promise<OutputSinkResult> {
	const results = await Promise.all(
		collectAttachedSinkSetters(room).map((setSink) => applySinkWithDefaultFallback(setSink, deviceId)),
	);
	return {
		applied: results.every((result) => result.applied),
		sinkDeviceId: results.some((result) => result.sinkDeviceId !== deviceId) ? 'default' : deviceId,
	};
}

async function applyOutputDeviceToRoom(room: Room, deviceId: string): Promise<string> {
	const voiceDeviceId = await resolveAvailableOutputDeviceId(deviceId);
	setFluxerVoiceOutputDevice(room, voiceDeviceId);
	if (!roomSplitsStreamsOutput(room)) {
		const sink = await applyOutputSinkToRoom(room, voiceDeviceId);
		reportVoiceOutputSink(sink.sinkDeviceId, !sink.applied);
		return sink.sinkDeviceId;
	}
	const streamsSetting = VoiceSettings.getStreamsOutputDeviceId();
	setFluxerVoiceStreamsOutputDevice(room, nativeStreamsOutputDeviceId(streamsSetting));
	const streamsDeviceId = await resolveAvailableOutputDeviceId(streamsOutputDeviceId(streamsSetting, voiceDeviceId));
	await applyOutputSinkToRoom(room, streamsDeviceId);
	reportVoiceOutputSink(voiceDeviceId, false);
	return voiceDeviceId;
}

async function applyOutputSinkToRoom(room: Room, resolvedDeviceId: string): Promise<OutputSinkResult> {
	if (canRoomSwitchAudioOutput(room)) {
		try {
			if (!isRoomWebAudioMixEnabled(room) || getRoomAudioContext(room)?.setSinkId) {
				await room.switchActiveDevice('audiooutput', resolveLiveKitSwitchDeviceId(room, resolvedDeviceId));
			}
		} catch (error) {
			logger.warn('LiveKit failed to apply audio output device', {deviceId: resolvedDeviceId, error});
		}
	} else {
		logger.warn('Audio output selection is unavailable: this browser cannot move the voice playback sink', {
			deviceId: resolvedDeviceId,
			webAudioMix: isRoomWebAudioMixEnabled(room),
		});
	}
	let applied = true;
	let sinkDeviceId = resolvedDeviceId;
	try {
		const mixer = await applyOutputDeviceToWebAudioMixer(room, resolvedDeviceId);
		applied = mixer.applied;
		if (mixer.sinkDeviceId !== resolvedDeviceId) sinkDeviceId = mixer.sinkDeviceId;
	} catch (error) {
		applied = false;
		logger.warn('Failed to apply audio output device to Web Audio mixer', {deviceId: resolvedDeviceId, error});
	}
	try {
		const elements = await applyOutputDeviceToAttachedElements(room, resolvedDeviceId);
		applied = elements.applied && applied;
		if (elements.sinkDeviceId !== resolvedDeviceId) sinkDeviceId = elements.sinkDeviceId;
	} catch (error) {
		applied = false;
		logger.warn('Failed to apply audio output device to attached audio elements', {deviceId: resolvedDeviceId, error});
	}
	return {applied, sinkDeviceId};
}

function playbackHalted(state: string): boolean {
	return state === 'suspended' || state === 'interrupted';
}

export async function reopenVoiceOutputDevice(room: Room, context: AudioContext | null): Promise<void> {
	const resumed = [context, getRoomAudioContext(room)].filter(
		(candidate): candidate is AudioContext => candidate !== null && playbackHalted(candidate.state),
	);
	for (const candidate of new Set(resumed)) {
		try {
			await candidate.resume();
		} catch (error) {
			logger.warn('Failed to resume the voice playback context', {error});
		}
	}
	const deviceId = VoiceSettings.getOutputDeviceId() || 'default';
	await applyOutputDeviceToRoom(room, deviceId);
}

export function bindOutputDeviceSync(room: Room): () => void {
	let disposed = false;
	let generation = 0;
	let queue: Promise<void> = Promise.resolve();
	let requestedDeviceId = '';
	let requestedStreamsDeviceId = VoiceSettings.getStreamsOutputDeviceId();
	let expectedSinkDeviceId: string | null = null;
	const apply = (deviceId: string) => {
		requestedDeviceId = deviceId;
		requestedStreamsDeviceId = VoiceSettings.getStreamsOutputDeviceId();
		expectedSinkDeviceId = resolveOutputSinkDeviceId(deviceId, voiceDeviceManager.getState().outputDevices);
		const ticket = ++generation;
		queue = queue
			.then(async () => {
				if (disposed || ticket !== generation) return;
				await applyOutputDeviceToRoom(room, deviceId);
			})
			.catch((error) => {
				logger.warn('Audio output sync failed', {deviceId, error});
			});
	};
	const initial = VoiceSettings.getOutputDeviceId();
	if (initial) apply(initial);
	const unsubscribeSettings = VoiceSettings.subscribe(() => {
		const deviceId = VoiceSettings.getOutputDeviceId();
		const streamsChanged = VoiceSettings.getStreamsOutputDeviceId() !== requestedStreamsDeviceId;
		if (!deviceId || (deviceId === requestedDeviceId && !(streamsChanged && roomSplitsStreamsOutput(room)))) return;
		apply(deviceId);
	});
	const unsubscribeDevices = voiceDeviceManager.subscribe((state) => {
		if (!requestedDeviceId || expectedSinkDeviceId === null) return;
		if (resolveOutputSinkDeviceId(requestedDeviceId, state.outputDevices) === expectedSinkDeviceId) return;
		apply(requestedDeviceId);
	});
	return () => {
		disposed = true;
		unsubscribeSettings();
		unsubscribeDevices();
	};
}
