// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import type {RemoteAudioTrack, RemoteParticipant, Room} from '@app/features/voice/call/CallModel';
import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import {
	isFluxerVoiceRoom,
	setFluxerVoiceParticipantPan,
	setFluxerVoiceParticipantVolume,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import {stampVoiceEngineV2UserAudibleSpeech} from '@app/features/voice/engine/VoiceMediaEngineBridge';
import {isScreenShareAudioPublicationLike, VoiceTrackKind} from '@app/features/voice/engine/VoiceTrackSource';
import {
	effectiveRemoteVoicePlaybackBoost,
	getRemoteVoicePlaybackBoost,
} from '@app/features/voice/state/RemoteVoicePlaybackBoost';
import StreamAudioPrefs from '@app/features/voice/state/StreamAudioPrefs';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {
	clampRemoteVoiceVolumePercent,
	clampStoredRemoteVoiceVolumePercent,
	clampVoicePan,
	clampVoiceTrackTotalGain,
	composeVoiceVolumeGain,
	cubicStoredVoiceVolumes,
	recalibrateStoredVoiceVolumes,
} from '@app/features/voice/utils/VoiceVolumeUtils';
import {makeAutoObservable} from 'mobx';

const logger = new Logger('ParticipantVolume');
const isRemoteAudioTrack = (track: unknown): track is RemoteAudioTrack =>
	track != null &&
	typeof track === 'object' &&
	'kind' in track &&
	(track as {kind?: unknown}).kind === VoiceTrackKind.Audio;
const idUser = (identity: string): string | null => {
	const m = identity.match(/^user_(\d+)(?:_(.+))?$/);
	return m ? m[1] : null;
};
const idConnection = (identity: string): string | null => {
	const match = identity.match(/^user_(\d+)_(.+)$/);
	return match ? match[2] : null;
};

interface VoiceConnectionContextAccess {
	guildId?: string | null;
	channelId?: string | null;
	connectionId?: string | null;
}

function getVoiceConnectionContext(): VoiceConnectionContextAccess {
	try {
		const mediaEngine =
			(
				window as typeof window & {
					_mediaEngineFacade?: VoiceConnectionContextAccess;
					_mediaEngine?: VoiceConnectionContextAccess;
				}
			)._mediaEngineFacade ??
			(window as typeof window & {_mediaEngine?: VoiceConnectionContextAccess})._mediaEngine ??
			null;
		return {
			guildId: mediaEngine?.guildId ?? null,
			channelId: mediaEngine?.channelId ?? null,
			connectionId: mediaEngine?.connectionId ?? null,
		};
	} catch (error) {
		logger.error('Failed to read voice connection context from media engine', {error});
		return {guildId: null, channelId: null, connectionId: null};
	}
}

export function isStreamAudioPlaybackEnabled(streamKey: string | null, userId: string | null): boolean {
	if (getEffectiveAudioState().serverDeaf) return false;
	return streamKey ? !StreamAudioPrefs.isMuted(streamKey, userId) : true;
}

class ParticipantVolume {
	volumes: Record<string, number> = {};
	localMutes: Record<string, boolean> = {};
	pans: Record<string, number> = {};
	outputVolumeRecalibratedV1 = false;
	volumeCurveCubicV1 = false;
	connectionVolumesByLocalConnectionId: Record<string, Record<string, number>> = {};
	private listeners = new Set<() => void>();

	constructor() {
		makeAutoObservable<this, 'listeners' | 'notifyListeners'>(
			this,
			{
				listeners: false,
				getVolume: false,
				getPan: false,
				isLocalMuted: false,
				getConnectionVolume: false,
				notifyListeners: false,
			},
			{autoBind: true},
		);
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makePersistent(this, 'ParticipantVolume', [
			'volumes',
			'localMutes',
			'pans',
			'outputVolumeRecalibratedV1',
			'volumeCurveCubicV1',
		]);
		this.applyOutputVolumeRecalibration();
		this.applyVolumeCurveCubic();
	}

	private applyVolumeCurveCubic(): void {
		if (this.volumeCurveCubicV1) {
			return;
		}
		this.volumes = cubicStoredVoiceVolumes(this.volumes);
		this.volumeCurveCubicV1 = true;
		this.notifyListeners();
	}

	private applyOutputVolumeRecalibration(): void {
		if (this.outputVolumeRecalibratedV1) {
			return;
		}
		this.volumes = recalibrateStoredVoiceVolumes(this.volumes);
		this.outputVolumeRecalibratedV1 = true;
		this.notifyListeners();
	}

	setVolume(userId: string, volume: number): void {
		const clamped = clampStoredRemoteVoiceVolumePercent(volume);
		this.volumes = {
			...this.volumes,
			[userId]: clamped,
		};
		this.notifyListeners();
		logger.debug(`Set volume for ${userId}: ${clamped}`);
	}

	setPan(userId: string, pan: number): void {
		const clamped = clampVoicePan(pan);
		const {[userId]: _previous, ...others} = this.pans;
		this.pans = clamped === 0 ? others : {...others, [userId]: clamped};
		this.notifyListeners();
		logger.debug(`Set pan for ${userId}: ${clamped}`);
	}

	setLocalMute(userId: string, muted: boolean): void {
		const {[userId]: previous, ...others} = this.localMutes;
		if (previous === true && !muted) stampVoiceEngineV2UserAudibleSpeech(userId);
		this.localMutes = muted ? {...others, [userId]: true} : others;
		this.notifyListeners();
		logger.debug(`Set local mute for ${userId}: ${muted}`);
	}

	setConnectionVolume(connectionId: string, volume: number): void {
		const localConnectionId = getVoiceConnectionContext().connectionId;
		if (!localConnectionId || !connectionId) {
			return;
		}
		const clamped = clampStoredRemoteVoiceVolumePercent(volume);
		const existingBucket = this.connectionVolumesByLocalConnectionId[localConnectionId] ?? {};
		this.connectionVolumesByLocalConnectionId = {
			...this.connectionVolumesByLocalConnectionId,
			[localConnectionId]: {
				...existingBucket,
				[connectionId]: clamped,
			},
		};
		this.notifyListeners();
		logger.debug(`Set connection volume for ${connectionId} from ${localConnectionId}: ${clamped}`);
	}

	getVolume(userId: string): number {
		return clampStoredRemoteVoiceVolumePercent(this.volumes[userId] ?? 100);
	}

	getPan(userId: string): number {
		return clampVoicePan(this.pans[userId] ?? 0);
	}

	getConnectionVolume(connectionId: string | null): number {
		if (!connectionId) {
			return 100;
		}
		const localConnectionId = getVoiceConnectionContext().connectionId;
		if (!localConnectionId) {
			return 100;
		}
		const bucket = this.connectionVolumesByLocalConnectionId[localConnectionId];
		return clampStoredRemoteVoiceVolumePercent(bucket?.[connectionId] ?? 100);
	}

	isLocalMuted(userId: string): boolean {
		return this.localMutes[userId] ?? false;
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

	applySettingsToRoom(room: Room | null): void {
		if (!room) return;
		room.remoteParticipants.forEach((participant) => {
			this.applySettingsToParticipant(participant, room);
		});
	}

	applySettingsToParticipant(participant: RemoteParticipant, room: Room): void {
		const userId = idUser(participant.identity);
		if (!userId) return;
		const connectionId = idConnection(participant.identity);
		const connectionContext = getVoiceConnectionContext();
		const streamKey = connectionId
			? getStreamKey(connectionContext.guildId, connectionContext.channelId, connectionId)
			: null;
		const fluxerVoice = isFluxerVoiceRoom(room);
		const userVolume = clampRemoteVoiceVolumePercent(this.getVolume(userId), fluxerVoice);
		const connectionVolume = clampRemoteVoiceVolumePercent(this.getConnectionVolume(connectionId), fluxerVoice);
		const outputVolume = VoiceSettings.getOutputVolume();
		const locallyMuted = this.isLocalMuted(userId);
		const {effectiveDeaf} = getEffectiveAudioState();
		const streamAudioPlaybackEnabled = isStreamAudioPlaybackEnabled(streamKey, userId);
		const normalizeIncomingVoices = VoiceSettings.getNormalizeIncomingVoices();
		setFluxerVoiceParticipantPan(room, participant.identity, this.getPan(userId));
		participant.audioTrackPublications.forEach((pub) => {
			const isScreenShareAudio = isScreenShareAudioPublicationLike(pub);
			const streamVolume = clampRemoteVoiceVolumePercent(
				streamKey ? StreamAudioPrefs.getVolume(streamKey, userId) : 100,
				fluxerVoice,
			);
			const baseVolume = isScreenShareAudio
				? composeVoiceVolumeGain(streamVolume, outputVolume)
				: composeVoiceVolumeGain(userVolume, connectionVolume, outputVolume);
			const playbackBoost = effectiveRemoteVoicePlaybackBoost(getRemoteVoicePlaybackBoost(participant.identity), {
				normalizeIncomingVoices,
				screenShareAudio: isScreenShareAudio,
			});
			const nextVolume = clampVoiceTrackTotalGain(baseVolume * playbackBoost);
			const shouldDisable = isScreenShareAudio ? !streamAudioPlaybackEnabled : locallyMuted || effectiveDeaf;
			if (fluxerVoice) {
				setFluxerVoiceParticipantVolume(room, participant.identity, isScreenShareAudio, nextVolume, shouldDisable);
			}
			logger.debug('Applying remote audio publication prefs', {
				participantIdentity: participant.identity,
				source: pub.source,
				trackName: pub.trackName,
				trackSid: pub.trackSid,
				isScreenShareAudio,
				streamKey,
				streamVolume,
				streamAudioPlaybackEnabled,
				userVolume,
				connectionVolume,
				outputVolume,
				playbackBoost,
				nextVolume,
				locallyMuted,
				effectiveDeaf,
				shouldDisable,
			});
			const track = pub.track;
			if (isRemoteAudioTrack(track)) {
				try {
					track.setVolume(nextVolume);
				} catch (error) {
					logger.warn(`Failed to set remote track volume for participant ${userId}`, {
						error,
						trackSid: pub.trackSid,
					});
				}
			}
			try {
				if (pub.isDesired) {
					pub.setEnabled(!shouldDisable);
				}
			} catch (error) {
				logger.warn(`Failed to apply enabled state for participant ${userId}`, {
					error,
					trackSid: pub.trackSid,
				});
			}
			if (isScreenShareAudio && streamKey && StreamAudioPrefs.hasEntry(streamKey)) {
				try {
					StreamAudioPrefs.touchStream(streamKey);
				} catch (error) {
					logger.warn(`Failed to touch stream audio prefs for participant ${userId}`, {error, streamKey});
				}
			}
		});
	}
}

export default new ParticipantVolume();
