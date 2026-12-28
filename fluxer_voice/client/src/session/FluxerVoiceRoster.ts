// SPDX-License-Identifier: AGPL-3.0-or-later

import {AudioSource, type SsrcAssignment, VideoTrack} from '../media/core/ClientCoreBinding';
import {CAMERA_BACKUP_LAYER, isCameraBackupRid} from '../media/ScreenShareCodecNegotiationCore';
import type {ParticipantKey, SSRC} from '../protocol/MediaEngineTypes';
import type {VideoStream} from '../protocol/VoiceProtocol';
import {isSoundshareFlagActive, isSpeakingFlagActive, VoiceVideoSource} from '../protocol/VoiceProtocol';
import type {
	VoiceParticipantSpeakingEvent,
	VoiceParticipantVideoEvent,
} from '../signalling/VoiceGatewaySocketContracts';

export interface FluxerVoiceParticipantVideo {
	readonly source: VoiceVideoSource;
	readonly videoSsrc: SSRC;
	readonly streams: ReadonlyArray<VideoStream>;
}

export interface FluxerVoiceParticipant {
	readonly key: ParticipantKey;
	readonly microphoneSsrc: SSRC;
	readonly video: FluxerVoiceParticipantVideo | null;
	readonly screenAudioSsrc: SSRC;
	readonly screen: FluxerVoiceParticipantVideo | null;
}

interface FluxerVoiceRosterChange {
	readonly participant: FluxerVoiceParticipant;
	readonly joined: boolean;
	readonly microphoneReplaced: boolean;
}

const SSRC_MAX = 0xffffffff;
const EARLY_MICROPHONES_MAX = 64;

export function screenAudioSsrcOf(microphoneSsrc: SSRC): SSRC {
	return microphoneSsrc === SSRC_MAX ? microphoneSsrc - 1 : microphoneSsrc + 1;
}

export function participantKeyId(key: ParticipantKey): string {
	return `${key.userId}:${key.sessionId}`;
}

export function participantSsrcs(participant: FluxerVoiceParticipant): ReadonlyArray<SsrcAssignment> {
	const assignments: Array<SsrcAssignment> = [];
	if (participant.microphoneSsrc !== 0) {
		assignments.push({ssrc: participant.microphoneSsrc, kind: {kind: 'audio', source: AudioSource.MICROPHONE}});
	}
	if (participant.screenAudioSsrc !== 0) {
		assignments.push({ssrc: participant.screenAudioSsrc, kind: {kind: 'audio', source: AudioSource.SCREEN_AUDIO}});
	}
	for (const [video, track] of [
		[participant.video, VideoTrack.CAMERA],
		[participant.screen, VideoTrack.SCREEN],
	] as const) {
		const streams = video?.streams ?? [];
		const backup = track === VideoTrack.CAMERA ? streams.find((stream) => isCameraBackupRid(stream.rid)) : undefined;
		const byQuality = streams.filter((stream) => stream !== backup).sort((left, right) => left.quality - right.quality);
		const layered: Array<readonly [VideoStream, number]> = byQuality.map((stream, layer) => [stream, layer]);
		if (backup != null) {
			layered.push([backup, CAMERA_BACKUP_LAYER]);
		}
		for (const [stream, layer] of layered) {
			assignments.push({ssrc: stream.ssrc, kind: {kind: 'video', track, layer}});
			if (stream.rtxSsrc != null && stream.rtxSsrc !== 0) {
				assignments.push({ssrc: stream.rtxSsrc, kind: {kind: 'rtx', track, layer}});
			}
		}
	}
	return assignments;
}

function participantVideo(event: VoiceParticipantVideoEvent): FluxerVoiceParticipantVideo | null {
	return event.videoSsrc === 0 ? null : {source: event.source, videoSsrc: event.videoSsrc, streams: event.streams};
}

export class FluxerVoiceRoster {
	private readonly participants = new Map<string, FluxerVoiceParticipant>();
	private readonly earlyMicrophones = new Map<string, SSRC>();
	private listedKeys: Set<string> | null = null;

	constructor(private readonly localKey: ParticipantKey) {}

	get all(): ReadonlyArray<FluxerVoiceParticipant> {
		return [...this.participants.values()];
	}

	join(key: ParticipantKey): FluxerVoiceParticipant | null {
		if (this.isLocal(key)) {
			return null;
		}
		const id = participantKeyId(key);
		this.listedKeys?.add(id);
		if (this.participants.has(id)) {
			return null;
		}
		const microphoneSsrc = this.earlyMicrophones.get(id) ?? 0;
		this.earlyMicrophones.delete(id);
		const participant: FluxerVoiceParticipant = {
			key: {userId: key.userId, sessionId: key.sessionId},
			microphoneSsrc,
			video: null,
			screenAudioSsrc: 0,
			screen: null,
		};
		this.participants.set(id, participant);
		return participant;
	}

	beginListing(): void {
		this.listedKeys = new Set();
	}

	abandonListing(): void {
		this.listedKeys = null;
	}

	completeListing(): ReadonlyArray<FluxerVoiceParticipant> {
		const seen = this.listedKeys;
		this.listedKeys = null;
		if (seen == null) {
			return [];
		}
		const gone = [...this.participants.entries()].filter(([id]) => !seen.has(id));
		for (const [id] of gone) {
			this.participants.delete(id);
		}
		return gone.map(([, participant]) => participant);
	}

	find(key: ParticipantKey): FluxerVoiceParticipant | null {
		return this.participants.get(participantKeyId(key)) ?? null;
	}

	leave(key: ParticipantKey): FluxerVoiceParticipant | null {
		const id = participantKeyId(key);
		const participant = this.participants.get(id) ?? null;
		this.participants.delete(id);
		this.earlyMicrophones.delete(id);
		this.listedKeys?.delete(id);
		return participant;
	}

	video(event: VoiceParticipantVideoEvent): FluxerVoiceRosterChange | null {
		const current = this.participants.get(participantKeyId(event));
		const base = current ?? this.join(event);
		if (base == null) {
			return null;
		}
		const participant = this.replace(
			event.source === VoiceVideoSource.SCREEN
				? {...base, screenAudioSsrc: event.audioSsrc, screen: participantVideo(event)}
				: {
						...base,
						microphoneSsrc: event.audioSsrc !== 0 ? event.audioSsrc : base.microphoneSsrc,
						video: participantVideo(event),
					},
		);
		return {
			participant,
			joined: current == null,
			microphoneReplaced: base.microphoneSsrc !== 0 && participant.microphoneSsrc !== base.microphoneSsrc,
		};
	}

	isMicrophoneReport(event: VoiceParticipantSpeakingEvent, silentMicrophoneMoves: boolean): boolean {
		if (isSoundshareFlagActive(event.speaking)) {
			return false;
		}
		const participant = this.participants.get(participantKeyId(event));
		const microphoneSsrc = participant?.microphoneSsrc ?? 0;
		if (microphoneSsrc === 0 || microphoneSsrc === event.ssrc) {
			return true;
		}
		if (event.ssrc === participant?.screenAudioSsrc) {
			return false;
		}
		return (
			isSpeakingFlagActive(event.speaking) ||
			(silentMicrophoneMoves && event.ssrc !== screenAudioSsrcOf(microphoneSsrc))
		);
	}

	speakingSsrc(key: ParticipantKey, ssrc: SSRC): FluxerVoiceParticipant | null {
		const current = this.participants.get(participantKeyId(key));
		if (current == null) {
			this.holdEarlyMicrophone(key, ssrc);
			return null;
		}
		if (ssrc === 0 || current.microphoneSsrc === ssrc) {
			return null;
		}
		return this.replace({...current, microphoneSsrc: ssrc});
	}

	silentSsrc(key: ParticipantKey, ssrc: SSRC): FluxerVoiceParticipant | null {
		const current = this.participants.get(participantKeyId(key));
		if (current == null) {
			const held = this.earlyMicrophones.get(participantKeyId(key));
			if (held == null || ssrc !== screenAudioSsrcOf(held)) {
				this.holdEarlyMicrophone(key, ssrc);
			}
			return null;
		}
		if (ssrc === 0 || current.microphoneSsrc === ssrc || current.screenAudioSsrc === ssrc) {
			return null;
		}
		return this.replace({...current, microphoneSsrc: ssrc});
	}

	clear(): void {
		this.participants.clear();
		this.earlyMicrophones.clear();
		this.listedKeys = null;
	}

	private holdEarlyMicrophone(key: ParticipantKey, ssrc: SSRC): void {
		if (ssrc === 0 || this.isLocal(key)) {
			return;
		}
		const id = participantKeyId(key);
		this.earlyMicrophones.delete(id);
		if (this.earlyMicrophones.size === EARLY_MICROPHONES_MAX) {
			const oldest = this.earlyMicrophones.keys().next().value;
			if (oldest != null) {
				this.earlyMicrophones.delete(oldest);
			}
		}
		this.earlyMicrophones.set(id, ssrc);
	}

	private isLocal(key: ParticipantKey): boolean {
		return key.userId === this.localKey.userId && key.sessionId === this.localKey.sessionId;
	}

	private replace(participant: FluxerVoiceParticipant): FluxerVoiceParticipant {
		this.participants.set(participantKeyId(participant.key), participant);
		return participant;
	}
}
