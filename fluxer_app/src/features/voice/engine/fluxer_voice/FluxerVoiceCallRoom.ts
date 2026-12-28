// SPDX-License-Identifier: AGPL-3.0-or-later

import {CallEventEmitter} from '@app/features/voice/call/CallEventEmitter';
import {
	ConnectionQuality,
	ConnectionState,
	type CreateLocalTracksOptions,
	type DataPublishOptions,
	DisconnectReason,
	type LocalParticipant,
	type LocalTrack,
	type LocalTrackPublication,
	type Participant,
	ParticipantEvent,
	type ParticipantEventCallbacks,
	type ParticipantPermission,
	type RemoteAudioTrack,
	type RemoteParticipant,
	type RemoteTrack,
	type RemoteTrackPublication,
	type RemoteVideoTrack,
	type Room,
	type RoomConnectOptions,
	RoomEvent,
	type RoomEventCallbacks,
	type ScreenShareCaptureOptions,
	Track,
	TrackEvent,
	type TrackEventCallbacks,
	type TrackPublication,
	type TrackPublishOptions,
	type TrackSender,
	type VideoCaptureOptions,
	VideoQuality,
} from '@app/features/voice/call/CallModel';
import {
	createFluxerVoiceLocalTracks,
	createFluxerVoiceScreenTracks,
	FluxerVoiceLocalTrack,
	FluxerVoiceTrackError,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceLocalTracks';
import type {
	FluxerVoiceRoomGrant,
	FluxerVoiceRoomTarget,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
import {mountFluxerVoiceRoom} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
import {getSharedVoiceAudioContext} from '@app/features/voice/engine/VoiceSharedAudioContext';
import type {
	FluxerVoiceMediaRoom,
	FluxerVoiceOutcome,
	FluxerVoiceRoomConnectionQuality,
	FluxerVoiceRoomParticipantInfo,
	FluxerVoiceRoomStreamState,
	FluxerVoiceRoomSubscriber,
	FluxerVoiceRoomTrackInfo,
} from '@fluxer/voice_client/room';

type PublishSource = FluxerVoiceRoomTrackInfo['source'];

const PUBLISH_SOURCES: ReadonlyArray<readonly [Track.Source, PublishSource]> = [
	[Track.Source.Microphone, 'microphone'],
	[Track.Source.Camera, 'camera'],
	[Track.Source.ScreenShare, 'screen'],
	[Track.Source.ScreenShareAudio, 'screenAudio'],
];

const PERMISSION: ParticipantPermission = Object.freeze({canPublish: true, canSubscribe: true, canPublishData: true});
const AUDIO_CONTEXT_RESUME_WAIT_MS = 200;

function publishSourceOf(source: Track.Source): PublishSource {
	const entry = PUBLISH_SOURCES.find(([candidate]) => candidate === source);
	if (entry === undefined) throw new FluxerVoiceTrackError(`Fluxer voice cannot publish a ${source} track`);
	return entry[1];
}

function trackSourceOf(source: PublishSource): Track.Source {
	const entry = PUBLISH_SOURCES.find(([, candidate]) => candidate === source);
	if (entry === undefined) throw new FluxerVoiceTrackError(`Fluxer voice has no ${source} track`);
	return entry[0];
}

function disconnectReason(outcome: FluxerVoiceOutcome | null): DisconnectReason {
	switch (outcome) {
		case null:
			return DisconnectReason.CLIENT_INITIATED;
		case 'mediaUnreachable':
		case 'cspBlocked':
		case 'voiceEngineStopped':
			return DisconnectReason.MEDIA_FAILURE;
		case 'daveControl':
			return DisconnectReason.STATE_MISMATCH;
		case 'removed':
		case 'overLimit':
		case 'streamIngressFull':
		case 'streamQosLimit':
		case 'directUnavailable':
			return DisconnectReason.PARTICIPANT_REMOVED;
		case 'tokenRejected':
		case 'chunkLoadFailed':
		case 'engineUnavailable':
		case 'channelFull':
		case 'directRequired':
			return DisconnectReason.JOIN_FAILURE;
		case 'serverShutdown':
		case 'sessionExpired':
		case 'mediaStalled':
			return DisconnectReason.SERVER_SHUTDOWN;
		case 'transportLost':
			return DisconnectReason.SIGNAL_CLOSE;
	}
}

function attachMediaTrack(track: MediaStreamTrack, element: HTMLMediaElement): void {
	const stream = element.srcObject instanceof MediaStream ? element.srcObject : new MediaStream();
	const existing: Array<MediaStreamTrack> = track.kind === 'audio' ? stream.getAudioTracks() : stream.getVideoTracks();
	if (!existing.includes(track)) {
		for (const other of existing) stream.removeTrack(other);
		stream.addTrack(track);
	}
	element.autoplay = true;
	element.muted = stream.getAudioTracks().length === 0;
	if (element instanceof HTMLVideoElement) element.playsInline = true;
	if (element.srcObject !== stream) element.srcObject = stream;
}

function detachMediaTrack(track: MediaStreamTrack, element: HTMLMediaElement): void {
	if (!(element.srcObject instanceof MediaStream)) return;
	const stream = element.srcObject;
	stream.removeTrack(track);
	element.srcObject = stream.getTracks().length > 0 ? stream : null;
}

class FluxerVoiceRemoteTrack<K extends Track.Kind = Track.Kind>
	extends CallEventEmitter<TrackEventCallbacks>
	implements RemoteTrack
{
	sid?: Track.SID;
	source: Track.Source;
	isMuted: boolean;
	streamState: Track.StreamState = Track.StreamState.Active;
	readonly isLocal = false;
	readonly attachedElements: Array<HTMLMediaElement> = [];
	readonly mediaStream: MediaStream;
	private volume = 1;

	constructor(
		readonly kind: K,
		readonly mediaStreamTrack: MediaStreamTrack,
		sid: Track.SID,
		source: Track.Source,
		muted: boolean,
	) {
		super();
		this.sid = sid;
		this.source = source;
		this.isMuted = muted;
		this.mediaStream = new MediaStream([mediaStreamTrack]);
	}

	get mediaStreamID(): string {
		return this.mediaStream.id;
	}

	setMuted(muted: boolean): void {
		if (this.isMuted === muted) return;
		this.isMuted = muted;
		this.mediaStreamTrack.enabled = !muted;
		this.emit(muted ? TrackEvent.Muted : TrackEvent.Unmuted, this);
	}

	setStreamState(state: Track.StreamState): void {
		this.streamState = state;
	}

	attach(): HTMLMediaElement;
	attach(element: HTMLMediaElement): HTMLMediaElement;
	attach(element?: HTMLMediaElement): HTMLMediaElement {
		const target = element ?? document.createElement(this.kind === Track.Kind.Video ? 'video' : 'audio');
		if (!this.attachedElements.includes(target)) this.attachedElements.push(target);
		attachMediaTrack(this.mediaStreamTrack, target);
		target.play().then(
			() => {
				if (this.kind === Track.Kind.Video) this.emit(TrackEvent.VideoPlaybackStarted);
			},
			() => {},
		);
		this.emit(TrackEvent.ElementAttached, target);
		return target;
	}

	detach(): Array<HTMLMediaElement>;
	detach(element: HTMLMediaElement): HTMLMediaElement;
	detach(element?: HTMLMediaElement): HTMLMediaElement | Array<HTMLMediaElement> {
		if (element !== undefined) {
			detachMediaTrack(this.mediaStreamTrack, element);
			const index = this.attachedElements.indexOf(element);
			if (index >= 0) {
				this.attachedElements.splice(index, 1);
				this.emit(TrackEvent.ElementDetached, element);
			}
			return element;
		}
		const detached = this.attachedElements.splice(0);
		for (const attached of detached) {
			detachMediaTrack(this.mediaStreamTrack, attached);
			this.emit(TrackEvent.ElementDetached, attached);
		}
		return detached;
	}

	stop(): void {
		this.mediaStreamTrack.stop();
	}

	async getRTCStatsReport(): Promise<RTCStatsReport | undefined> {
		return undefined;
	}

	setVolume(volume: number): void {
		this.volume = volume;
	}

	getVolume(): number {
		return this.volume;
	}

	async setSinkId(_deviceId: string): Promise<void> {}
}

function isRemoteAudio(track: FluxerVoiceRemoteTrack | undefined): track is FluxerVoiceRemoteTrack<'audio'> {
	return track?.kind === Track.Kind.Audio;
}

function isRemoteVideo(track: FluxerVoiceRemoteTrack | undefined): track is FluxerVoiceRemoteTrack<'video'> {
	return track?.kind === Track.Kind.Video;
}

function isLocalAudio(track: FluxerVoiceLocalTrack): track is FluxerVoiceLocalTrack<'audio'> {
	return track.kind === Track.Kind.Audio;
}

function isLocalVideo(track: FluxerVoiceLocalTrack): track is FluxerVoiceLocalTrack<'video'> {
	return track.kind === Track.Kind.Video;
}

abstract class FluxerVoicePublication {
	readonly mimeType = undefined;
	readonly simulcasted = false;
	readonly trackName = '';

	constructor(
		readonly kind: Track.Kind,
		readonly trackSid: Track.SID,
		readonly source: Track.Source,
	) {}

	abstract get track(): Track | undefined;

	get isSubscribed(): boolean {
		return this.track !== undefined;
	}

	get dimensions(): Track.Dimensions | undefined {
		return undefined;
	}
}

class FluxerVoiceRemotePublication extends FluxerVoicePublication implements RemoteTrackPublication {
	track: FluxerVoiceRemoteTrack | undefined = undefined;
	isMuted: boolean;
	private subscribed = false;
	private requestedDisabled: boolean | undefined = undefined;
	private requestedMaxQuality: VideoQuality | undefined = undefined;
	private requestedDimensions: Track.Dimensions | undefined = undefined;
	readonly isLocal = false;
	readonly permissionStatus = 'allowed';

	constructor(
		private readonly participant: FluxerVoiceRemoteParticipant,
		info: FluxerVoiceRoomTrackInfo,
	) {
		super(info.kind, info.sid, trackSourceOf(info.source));
		this.isMuted = info.muted;
	}

	get audioTrack(): RemoteAudioTrack | undefined {
		const track = this.track;
		return isRemoteAudio(track) ? track : undefined;
	}

	get videoTrack(): RemoteVideoTrack | undefined {
		const track = this.track;
		return isRemoteVideo(track) ? track : undefined;
	}

	get isDesired(): boolean {
		return this.subscribed;
	}

	override get isSubscribed(): boolean {
		return this.subscribed && this.track !== undefined;
	}

	get isEnabled(): boolean {
		return this.requestedDisabled === undefined ? true : !this.requestedDisabled;
	}

	get subscriptionStatus(): 'desired' | 'subscribed' | 'unsubscribed' {
		if (!this.subscribed) return 'unsubscribed';
		return this.track === undefined ? 'desired' : 'subscribed';
	}

	get videoQuality(): VideoQuality {
		return this.requestedMaxQuality ?? VideoQuality.HIGH;
	}

	setSubscribed(subscribed: boolean): void {
		const previous = this.subscriptionStatus;
		this.subscribed = subscribed;
		this.participant.room.voiceRoom.noteSubscriptionChanged([this.trackSid]);
		this.emitSubscriptionStatus(previous);
	}

	setEnabled(enabled: boolean): void {
		if (!this.subscribed || this.requestedDisabled === !enabled) return;
		this.requestedDisabled = !enabled;
		this.emitSettings();
	}

	setVideoQuality(quality: VideoQuality): void {
		if (!this.subscribed || this.requestedMaxQuality === quality) return;
		this.requestedMaxQuality = quality;
		this.requestedDimensions = undefined;
		this.emitSettings();
	}

	setVideoDimensions(dimensions: Track.Dimensions): void {
		if (!this.subscribed) return;
		if (
			this.requestedDimensions?.width === dimensions.width &&
			this.requestedDimensions?.height === dimensions.height
		) {
			return;
		}
		if (this.track?.kind === Track.Kind.Video) this.requestedDimensions = dimensions;
		this.requestedMaxQuality = undefined;
		this.emitSettings();
	}

	updateInfo(info: FluxerVoiceRoomTrackInfo): void {
		if (this.isMuted === info.muted) return;
		this.isMuted = info.muted;
		if (this.track !== undefined) {
			this.track.setMuted(info.muted);
		}
		this.participant.emitTrackMuted(this, info.muted);
	}

	setTrack(track: FluxerVoiceRemoteTrack | undefined): void {
		const previousStatus = this.subscriptionStatus;
		const previous = this.track;
		if (previous === track) return;
		if (previous !== undefined) {
			previous.detach();
			this.track = undefined;
			this.participant.emit(ParticipantEvent.TrackUnsubscribed, previous, this);
		}
		this.track = track;
		if (track !== undefined) {
			track.sid = this.trackSid;
			this.participant.emit(ParticipantEvent.TrackSubscribed, track, this);
		}
		this.emitSubscriptionStatus(previousStatus);
	}

	private emitSubscriptionStatus(previous: 'desired' | 'subscribed' | 'unsubscribed'): void {
		const current = this.subscriptionStatus;
		if (current !== previous) this.participant.room.emitSubscriptionStatus(this, current, this.participant);
	}

	private emitSettings(): void {
		const video = this.kind === Track.Kind.Video;
		const dimensions = video ? this.requestedDimensions : undefined;
		this.participant.room.voiceRoom.setTrackSettings({
			trackSids: [this.trackSid],
			disabled: !this.isEnabled,
			quality: video && dimensions === undefined ? (this.requestedMaxQuality ?? VideoQuality.HIGH) : 0,
			width: dimensions === undefined ? 0 : Math.ceil(dimensions.width),
			height: dimensions === undefined ? 0 : Math.ceil(dimensions.height),
		});
	}
}

class FluxerVoiceLocalPublication extends FluxerVoicePublication implements LocalTrackPublication {
	readonly isLocal = true;
	readonly isEnabled = true;
	readonly isUpstreamPaused = false;

	constructor(
		readonly track: FluxerVoiceLocalTrack,
		sid: Track.SID,
		readonly options: TrackPublishOptions,
	) {
		super(track.kind, sid, track.source);
	}

	get isMuted(): boolean {
		return this.track.isMuted;
	}

	get audioTrack(): FluxerVoiceLocalTrack<'audio'> | undefined {
		const track = this.track;
		return isLocalAudio(track) ? track : undefined;
	}

	get videoTrack(): FluxerVoiceLocalTrack<'video'> | undefined {
		const track = this.track;
		return isLocalVideo(track) ? track : undefined;
	}

	override get dimensions(): Track.Dimensions | undefined {
		return this.track.dimensions;
	}

	async mute(): Promise<LocalTrack> {
		return this.track.mute();
	}

	async unmute(): Promise<LocalTrack> {
		return this.track.unmute();
	}
}

abstract class FluxerVoiceParticipant<P extends TrackPublication>
	extends CallEventEmitter<ParticipantEventCallbacks>
	implements Participant
{
	sid = '';
	identity = '';
	audioLevel = 0;
	isSpeaking = false;
	lastSpokeAt: Date | undefined = undefined;
	connectionQuality: ConnectionQuality = ConnectionQuality.Unknown;
	readonly name = undefined;
	readonly metadata = undefined;
	readonly attributes: Readonly<Record<string, string>> = Object.freeze({});
	readonly permissions = PERMISSION;
	readonly joinedAt = new Date();
	readonly trackPublications = new Map<string, P>();
	readonly audioTrackPublications = new Map<string, P>();
	readonly videoTrackPublications = new Map<string, P>();
	abstract readonly isLocal: boolean;

	getTrackPublication(source: Track.Source): P | undefined {
		for (const publication of this.trackPublications.values()) {
			if (publication.source === source) return publication;
		}
		return undefined;
	}

	getTrackPublications(): Array<P> {
		return [...this.trackPublications.values()];
	}

	get isCameraEnabled(): boolean {
		const publication = this.getTrackPublication(Track.Source.Camera);
		return publication !== undefined && !publication.isMuted;
	}

	get isMicrophoneEnabled(): boolean {
		const publication = this.getTrackPublication(Track.Source.Microphone);
		return publication !== undefined && !publication.isMuted;
	}

	get isScreenShareEnabled(): boolean {
		const publication = this.getTrackPublication(Track.Source.ScreenShare);
		return publication !== undefined && !publication.isMuted;
	}

	setIsSpeaking(speaking: boolean): void {
		if (speaking === this.isSpeaking) return;
		this.isSpeaking = speaking;
		if (speaking) this.lastSpokeAt = new Date();
		this.emit(ParticipantEvent.IsSpeakingChanged, speaking);
	}

	setConnectionQuality(quality: ConnectionQuality): boolean {
		if (quality === this.connectionQuality) return false;
		this.connectionQuality = quality;
		this.emit(ParticipantEvent.ConnectionQualityChanged, quality);
		return true;
	}

	protected addPublication(publication: P): void {
		this.trackPublications.set(publication.trackSid, publication);
		if (publication.kind === Track.Kind.Audio) this.audioTrackPublications.set(publication.trackSid, publication);
		if (publication.kind === Track.Kind.Video) this.videoTrackPublications.set(publication.trackSid, publication);
	}

	protected removePublication(sid: string): void {
		this.trackPublications.delete(sid);
		this.audioTrackPublications.delete(sid);
		this.videoTrackPublications.delete(sid);
	}
}

class FluxerVoiceRemoteParticipant
	extends FluxerVoiceParticipant<FluxerVoiceRemotePublication>
	implements RemoteParticipant
{
	readonly isLocal = false;
	private version = -1;

	constructor(
		readonly room: FluxerVoiceCallRoom,
		info: FluxerVoiceRoomParticipantInfo,
	) {
		super();
		this.sid = info.sid;
		this.identity = info.identity;
	}

	getTrackPublicationBySid(sid: Track.SID): FluxerVoiceRemotePublication | undefined {
		return this.trackPublications.get(sid);
	}

	updateInfo(info: FluxerVoiceRoomParticipantInfo): void {
		if (this.sid === info.sid && this.version > info.version) return;
		this.version = info.version;
		this.sid = info.sid;
		const valid = new Set<string>();
		const added: Array<FluxerVoiceRemotePublication> = [];
		for (const trackInfo of info.tracks) {
			valid.add(trackInfo.sid);
			const existing = this.trackPublications.get(trackInfo.sid);
			if (existing !== undefined) {
				existing.updateInfo(trackInfo);
				continue;
			}
			const publication = new FluxerVoiceRemotePublication(this, trackInfo);
			this.addPublication(publication);
			added.push(publication);
		}
		for (const sid of [...this.trackPublications.keys()]) {
			if (!valid.has(sid)) this.unpublishTrack(sid, true);
		}
		for (const publication of added) this.emit(ParticipantEvent.TrackPublished, publication);
	}

	unpublishTrack(sid: string, announce: boolean): void {
		const publication = this.trackPublications.get(sid);
		if (publication === undefined) return;
		const track = publication.track;
		if (track !== undefined) {
			track.stop();
			publication.setTrack(undefined);
		}
		this.removePublication(sid);
		if (announce) this.emit(ParticipantEvent.TrackUnpublished, publication);
	}

	addSubscribedMediaTrack(mediaStreamTrack: MediaStreamTrack, sid: string): void {
		const publication = this.trackPublications.get(sid);
		if (publication === undefined || mediaStreamTrack.readyState === 'ended') return;
		const track = new FluxerVoiceRemoteTrack(
			publication.kind,
			mediaStreamTrack,
			sid,
			publication.source,
			publication.isMuted,
		);
		publication.setTrack(track);
	}

	removeSubscribedMediaTrack(mediaStreamTrack: MediaStreamTrack, sid: string): void {
		const publication = this.trackPublications.get(sid);
		const track = publication?.track;
		if (publication === undefined || track === undefined || track.mediaStreamTrack !== mediaStreamTrack) return;
		track.stop();
		publication.setTrack(undefined);
	}

	emitTrackMuted(publication: FluxerVoiceRemotePublication, muted: boolean): void {
		this.emit(muted ? ParticipantEvent.TrackMuted : ParticipantEvent.TrackUnmuted, publication);
	}
}

class FluxerVoiceLocalParticipant
	extends FluxerVoiceParticipant<FluxerVoiceLocalPublication>
	implements LocalParticipant
{
	readonly isLocal = true;
	private readonly pending = new Map<Track.Source, Promise<FluxerVoiceLocalPublication | undefined>>();
	private readonly muteListeners = new Map<FluxerVoiceLocalPublication, () => void>();

	constructor(readonly room: FluxerVoiceCallRoom) {
		super();
	}

	createTracks(options?: CreateLocalTracksOptions): Promise<Array<LocalTrack>> {
		return createFluxerVoiceLocalTracks(options);
	}

	async publishTrack(
		track: LocalTrack | MediaStreamTrack,
		options: TrackPublishOptions = {},
	): Promise<FluxerVoiceLocalPublication> {
		const local = this.ownTrack(track);
		if (options.source !== undefined) local.source = options.source;
		if (local.source === Track.Source.Unknown) {
			local.source = local.kind === Track.Kind.Audio ? Track.Source.Microphone : Track.Source.Camera;
		}
		for (const publication of this.trackPublications.values()) {
			if (publication.track === local) {
				throw new FluxerVoiceTrackError('Fluxer voice track is already published');
			}
		}
		const voiceRoom = this.room.connectedVoiceRoom();
		const source = publishSourceOf(local.source);
		if (local.kind === Track.Kind.Audio) local.setAudioContext(getSharedVoiceAudioContext() ?? undefined);
		if (local.kind === Track.Kind.Video && options.videoCodec !== undefined) local.codec = options.videoCodec;
		const cid = local.mediaStreamTrack.id;
		const sid = voiceRoom.addTrack(source, cid, local.isMuted);
		const sender: TrackSender = voiceRoom.createSender(
			source,
			local.mediaStreamTrack,
			local.kind === Track.Kind.Audio ? 'audio' : 'video',
			() => local.mediaStream.getAudioTracks()[0] ?? null,
			senderEncodings(local, options),
		);
		local.bindSender(sender);
		local.sid = sid;
		const publication = new FluxerVoiceLocalPublication(local, sid, options);
		this.addPublication(publication);
		const onMuteChanged = (): void => {
			this.room.voiceRoom.setTrackMuted(sid, local.isMuted);
			this.emit(local.isMuted ? ParticipantEvent.TrackMuted : ParticipantEvent.TrackUnmuted, publication);
		};
		local.on(TrackEvent.Muted, onMuteChanged);
		local.on(TrackEvent.Unmuted, onMuteChanged);
		this.muteListeners.set(publication, onMuteChanged);
		this.emit(ParticipantEvent.LocalSenderCreated, sender, local);
		this.emit(ParticipantEvent.LocalTrackPublished, publication);
		return publication;
	}

	async unpublishTrack(
		track: LocalTrack | MediaStreamTrack,
		stopOnUnpublish = true,
	): Promise<LocalTrackPublication | undefined> {
		const publication = this.publicationOf(track);
		if (publication === undefined) return undefined;
		this.retire(publication);
		if (stopOnUnpublish) {
			publication.track.detach();
			publication.track.stop();
		}
		this.emit(ParticipantEvent.LocalTrackUnpublished, publication);
		return publication;
	}

	async publishData(_data: Uint8Array, _options?: DataPublishOptions): Promise<void> {}

	setCameraEnabled(
		enabled: boolean,
		options?: VideoCaptureOptions,
		publishOptions?: TrackPublishOptions,
	): Promise<LocalTrackPublication | undefined> {
		return this.setSourceEnabled(Track.Source.Camera, enabled, () =>
			createFluxerVoiceLocalTracks({video: options ?? true}).then((tracks) => this.publishAll(tracks, publishOptions)),
		);
	}

	setScreenShareEnabled(
		enabled: boolean,
		options?: ScreenShareCaptureOptions,
		publishOptions?: TrackPublishOptions,
		audioPublishOptions?: TrackPublishOptions,
	): Promise<LocalTrackPublication | undefined> {
		return this.setSourceEnabled(Track.Source.ScreenShare, enabled, () =>
			createFluxerVoiceScreenTracks({...options}).then((tracks) =>
				this.publishAll(tracks, publishOptions, audioPublishOptions),
			),
		);
	}

	withdraw(sid: string): Promise<LocalTrackPublication | undefined> {
		const publication = this.trackPublications.get(sid);
		return publication === undefined ? Promise.resolve(undefined) : this.unpublishTrack(publication.track);
	}

	releaseAll(stopTracks: boolean): void {
		for (const publication of [...this.trackPublications.values()]) {
			this.retire(publication);
			this.emit(ParticipantEvent.LocalTrackUnpublished, publication);
			if (stopTracks) {
				publication.track.detach();
				publication.track.stop();
			}
		}
		this.pending.clear();
	}

	private retire(publication: FluxerVoiceLocalPublication): void {
		const listener = this.muteListeners.get(publication);
		if (listener !== undefined) {
			publication.track.off(TrackEvent.Muted, listener);
			publication.track.off(TrackEvent.Unmuted, listener);
			this.muteListeners.delete(publication);
		}
		const sender = publication.track.sender;
		if (sender !== undefined) this.room.voiceRoom.removeSender(sender);
		publication.track.bindSender(undefined);
		this.removePublication(publication.trackSid);
	}

	private async setSourceEnabled(
		source: Track.Source,
		enabled: boolean,
		create: () => Promise<FluxerVoiceLocalPublication | undefined>,
	): Promise<LocalTrackPublication | undefined> {
		let publication = this.getTrackPublication(source);
		if (enabled) {
			if (publication !== undefined) {
				await publication.unmute();
				return publication;
			}
			const pending = this.pending.get(source);
			if (pending !== undefined) {
				const pendingPublication = await pending;
				await pendingPublication?.unmute();
				return pendingPublication;
			}
			const created = create();
			this.pending.set(source, created);
			try {
				return await created;
			} finally {
				if (this.pending.get(source) === created) this.pending.delete(source);
			}
		}
		if (publication === undefined) {
			const pending = this.pending.get(source);
			if (pending !== undefined) publication = await pending;
		}
		if (publication === undefined) return undefined;
		if (source !== Track.Source.ScreenShare) {
			await publication.mute();
			return publication;
		}
		const screenAudio = this.getTrackPublication(Track.Source.ScreenShareAudio);
		const [unpublished] = await Promise.all([
			this.unpublishTrack(publication.track),
			screenAudio === undefined ? Promise.resolve(undefined) : this.unpublishTrack(screenAudio.track),
		]);
		return unpublished;
	}

	private async publishAll(
		tracks: Array<FluxerVoiceLocalTrack>,
		publishOptions: TrackPublishOptions | undefined,
		audioPublishOptions?: TrackPublishOptions,
	): Promise<FluxerVoiceLocalPublication | undefined> {
		try {
			const publications = await Promise.all(
				tracks.map((track) =>
					this.publishTrack(
						track,
						audioPublishOptions !== undefined && track.kind === Track.Kind.Audio ? audioPublishOptions : publishOptions,
					),
				),
			);
			return publications[0];
		} catch (error) {
			for (const track of tracks) track.stop();
			throw error;
		}
	}

	private ownTrack(track: LocalTrack | MediaStreamTrack): FluxerVoiceLocalTrack {
		if (track instanceof FluxerVoiceLocalTrack) return track;
		if (track instanceof MediaStreamTrack) {
			const kind = track.kind === 'audio' ? Track.Kind.Audio : Track.Kind.Video;
			return new FluxerVoiceLocalTrack(kind, track, track.getConstraints(), true);
		}
		throw new FluxerVoiceTrackError('Fluxer voice can only publish its own local tracks');
	}

	private publicationOf(track: LocalTrack | MediaStreamTrack): FluxerVoiceLocalPublication | undefined {
		for (const publication of this.trackPublications.values()) {
			if (publication.track === track || publication.track.mediaStreamTrack === track) return publication;
		}
		return undefined;
	}
}

function senderEncodings(track: FluxerVoiceLocalTrack, options: TrackPublishOptions): Array<RTCRtpEncodingParameters> {
	if (track.kind === Track.Kind.Audio) {
		const preset = options.audioPreset;
		return preset === undefined ? [] : [{maxBitrate: preset.maxBitrate, priority: preset.priority}];
	}
	const encoding = track.source === Track.Source.ScreenShare ? options.screenShareEncoding : options.videoEncoding;
	if (encoding === undefined) return [];
	const scalable: RTCRtpEncodingParameters & {scalabilityMode?: string} = {
		maxBitrate: encoding.maxBitrate,
		maxFramerate: encoding.maxFramerate,
		priority: encoding.priority,
	};
	if (options.scalabilityMode !== undefined) scalable.scalabilityMode = options.scalabilityMode;
	return [scalable];
}

interface BufferedEvent {
	readonly emit: () => void;
}

export interface FluxerVoiceCallRoomEvents {
	readonly connected: () => void;
	readonly disconnected: () => void;
}

export class FluxerVoiceCallRoom extends CallEventEmitter<RoomEventCallbacks> implements Room {
	readonly name = '';
	readonly isE2EEEnabled = false;
	readonly localParticipant: FluxerVoiceLocalParticipant;
	readonly remoteParticipants = new Map<string, FluxerVoiceRemoteParticipant>();
	state: ConnectionState = ConnectionState.Disconnected;
	numParticipants = 0;
	activeSpeakers: Array<Participant> = [];
	canPlaybackAudio = true;
	private buffered: Array<BufferedEvent> = [];
	private abort: AbortController | null = null;
	private connectAttempted = false;

	constructor(
		readonly voiceRoom: FluxerVoiceMediaRoom,
		private readonly mountEvents: FluxerVoiceCallRoomEvents,
	) {
		super();
		this.localParticipant = new FluxerVoiceLocalParticipant(this);
		this.localParticipant.on(ParticipantEvent.LocalTrackPublished, (publication) =>
			this.emit(RoomEvent.LocalTrackPublished, publication, this.localParticipant),
		);
		this.localParticipant.on(ParticipantEvent.LocalTrackUnpublished, (publication) =>
			this.emit(RoomEvent.LocalTrackUnpublished, publication, this.localParticipant),
		);
		this.localParticipant.on(ParticipantEvent.TrackMuted, (publication) =>
			this.emit(RoomEvent.TrackMuted, publication, this.localParticipant),
		);
		this.localParticipant.on(ParticipantEvent.TrackUnmuted, (publication) =>
			this.emit(RoomEvent.TrackUnmuted, publication, this.localParticipant),
		);
		this.localParticipant.on(ParticipantEvent.ConnectionQualityChanged, (quality) =>
			this.emit(RoomEvent.ConnectionQualityChanged, quality, this.localParticipant),
		);
		voiceRoom.on('participantsUpdated', (infos) => this.onParticipantsUpdated(infos));
		voiceRoom.on('participantCount', (count) => {
			this.numParticipants = count;
		});
		voiceRoom.on('activeSpeakers', (sids) => this.onActiveSpeakers(sids));
		voiceRoom.on('connectionQuality', (updates) => this.onConnectionQuality(updates));
		voiceRoom.on('streamStates', (states) => this.onStreamStates(states));
		voiceRoom.on('reconnecting', () => this.onReconnecting());
		voiceRoom.on('reconnected', () => this.onReconnected());
		voiceRoom.on('disconnected', (outcome) => this.onDisconnected(outcome));
	}

	connectedVoiceRoom(): FluxerVoiceMediaRoom {
		if (this.voiceRoom.state !== 'joined') {
			throw new FluxerVoiceTrackError(`Fluxer voice cannot publish while ${this.voiceRoom.state}`);
		}
		return this.voiceRoom;
	}

	async connect(_url: string, _token: string, _options?: RoomConnectOptions): Promise<void> {
		if (this.connectAttempted) {
			throw new FluxerVoiceTrackError('A Fluxer voice call room connects once');
		}
		this.connectAttempted = true;
		const abort = new AbortController();
		this.abort = abort;
		this.setState(ConnectionState.Connecting);
		let join: Awaited<ReturnType<FluxerVoiceMediaRoom['connect']>>;
		try {
			join = await this.voiceRoom.connect(abort.signal);
		} catch (error) {
			if (this.abort === abort) this.abort = null;
			const outcome = this.voiceRoom.fluxerVoiceOutcome;
			this.voiceRoom.close();
			this.handleDisconnect(true, outcome === null ? DisconnectReason.JOIN_FAILURE : disconnectReason(outcome));
			throw error;
		}
		if (this.abort !== abort || abort.signal.aborted) {
			this.voiceRoom.close();
			throw new FluxerVoiceTrackError('Fluxer voice connection attempt aborted');
		}
		this.abort = null;
		this.localParticipant.sid = join.local.sid;
		this.localParticipant.identity = join.local.identity;
		this.numParticipants = join.participantCount;
		this.onParticipantsUpdated(join.remotes);
		void this.resumeAudioContext();
		this.setState(ConnectionState.Connected);
		this.voiceRoom.start(this.subscriber());
		this.mountEvents.connected();
		this.emit(RoomEvent.Connected);
	}

	async disconnect(stopTracks = true): Promise<void> {
		if (this.state === ConnectionState.Disconnected && this.abort === null) return;
		const abort = this.abort;
		this.abort = null;
		abort?.abort();
		this.voiceRoom.close();
		this.handleDisconnect(stopTracks, DisconnectReason.CLIENT_INITIATED);
	}

	async startAudio(): Promise<void> {
		await this.resumeAudioContext();
	}

	async setE2EEEnabled(_enabled: boolean): Promise<void> {
		throw new FluxerVoiceTrackError('Fluxer voice protects media with DAVE, not the room E2EE setting');
	}

	async switchActiveDevice(kind: MediaDeviceKind, deviceId: string, exact = true): Promise<boolean> {
		if (kind === 'audiooutput') {
			const context: (AudioContext & {setSinkId?: (sinkId: string) => Promise<void>}) | null =
				getSharedVoiceAudioContext();
			await context?.setSinkId?.(deviceId);
			return true;
		}
		const trackKind = kind === 'audioinput' ? Track.Kind.Audio : Track.Kind.Video;
		const wanted: ConstrainDOMString = exact ? {exact: deviceId} : deviceId;
		let switched = true;
		for (const publication of this.localParticipant.trackPublications.values()) {
			const source = publication.source;
			if (publication.kind !== trackKind) continue;
			if (source !== Track.Source.Microphone && source !== Track.Source.Camera) continue;
			switched = (await publication.track.setDeviceId(wanted)) && switched;
		}
		return switched;
	}

	emitSubscriptionStatus(
		publication: RemoteTrackPublication,
		status: 'desired' | 'subscribed' | 'unsubscribed',
		participant: RemoteParticipant,
	): void {
		this.emitWhenConnected(() => this.emit(RoomEvent.TrackSubscriptionStatusChanged, publication, status, participant));
	}

	private subscriber(): FluxerVoiceRoomSubscriber {
		return {
			hasParticipant: (identity) => this.remoteParticipants.has(identity),
			remoteTrackDesired: (identity, sid) =>
				this.remoteParticipants.get(identity)?.getTrackPublicationBySid(sid)?.isDesired === true,
			remoteTrackAttached: (identity, sid, track) =>
				this.remoteParticipants.get(identity)?.addSubscribedMediaTrack(track, sid),
			remoteTrackDetached: (identity, sid, track) =>
				this.remoteParticipants.get(identity)?.removeSubscribedMediaTrack(track, sid),
			localTrackWithdrawn: async (sid) => {
				await this.localParticipant.withdraw(sid);
			},
		};
	}

	private async resumeAudioContext(): Promise<void> {
		const context = getSharedVoiceAudioContext();
		if (context === null) return;
		if (context.state === 'suspended') {
			await Promise.race([
				context.resume().catch(() => {}),
				new Promise<void>((resolve) => setTimeout(resolve, AUDIO_CONTEXT_RESUME_WAIT_MS)),
			]);
		}
		const running = context.state === 'running';
		if (running !== this.canPlaybackAudio) {
			this.canPlaybackAudio = running;
			this.emit(RoomEvent.AudioPlaybackStatusChanged, running);
		}
	}

	private setState(state: ConnectionState): boolean {
		if (state === this.state) return false;
		this.state = state;
		this.emit(RoomEvent.ConnectionStateChanged, state);
		return true;
	}

	private emitWhenConnected(emit: () => void): void {
		if (this.state === ConnectionState.Reconnecting) {
			this.buffered.push({emit});
			return;
		}
		if (this.state === ConnectionState.Connected) emit();
	}

	private onParticipantsUpdated(infos: ReadonlyArray<FluxerVoiceRoomParticipantInfo>): void {
		for (const info of infos) {
			if (info.identity === this.localParticipant.identity) continue;
			const existing = this.remoteParticipants.get(info.identity);
			if (!info.connected) {
				this.removeParticipant(info.identity, existing);
				continue;
			}
			if (existing !== undefined) {
				existing.updateInfo(info);
				continue;
			}
			this.addParticipant(info);
		}
	}

	private addParticipant(info: FluxerVoiceRoomParticipantInfo): void {
		const participant = new FluxerVoiceRemoteParticipant(this, info);
		this.remoteParticipants.set(info.identity, participant);
		this.emitWhenConnected(() => this.emit(RoomEvent.ParticipantConnected, participant));
		participant
			.on(ParticipantEvent.TrackPublished, (publication) =>
				this.emitWhenConnected(() => this.emit(RoomEvent.TrackPublished, publication, participant)),
			)
			.on(ParticipantEvent.TrackSubscribed, (track, publication) =>
				this.emitWhenConnected(() => this.emit(RoomEvent.TrackSubscribed, track, publication, participant)),
			)
			.on(ParticipantEvent.TrackUnpublished, (publication) =>
				this.emit(RoomEvent.TrackUnpublished, publication, participant),
			)
			.on(ParticipantEvent.TrackUnsubscribed, (track, publication) =>
				this.emit(RoomEvent.TrackUnsubscribed, track, publication, participant),
			)
			.on(ParticipantEvent.TrackMuted, (publication) =>
				this.emitWhenConnected(() => this.emit(RoomEvent.TrackMuted, publication, participant)),
			)
			.on(ParticipantEvent.TrackUnmuted, (publication) =>
				this.emitWhenConnected(() => this.emit(RoomEvent.TrackUnmuted, publication, participant)),
			)
			.on(ParticipantEvent.ConnectionQualityChanged, (quality) =>
				this.emitWhenConnected(() => this.emit(RoomEvent.ConnectionQualityChanged, quality, participant)),
			);
		participant.updateInfo(info);
	}

	private removeParticipant(identity: string, participant: FluxerVoiceRemoteParticipant | undefined): void {
		this.remoteParticipants.delete(identity);
		if (participant === undefined) return;
		for (const sid of [...participant.trackPublications.keys()]) participant.unpublishTrack(sid, true);
		this.emit(RoomEvent.ParticipantDisconnected, participant);
		participant.removeAllListeners();
	}

	private participantBySid(sid: string): FluxerVoiceRemoteParticipant | undefined {
		for (const participant of this.remoteParticipants.values()) {
			if (participant.sid === sid) return participant;
		}
		return undefined;
	}

	private onActiveSpeakers(sids: ReadonlyArray<string>): void {
		const active: Array<Participant> = [];
		const seen = new Set(sids);
		for (const sid of sids) {
			const participant = sid === this.localParticipant.sid ? this.localParticipant : this.participantBySid(sid);
			if (participant === undefined) continue;
			participant.audioLevel = 1;
			participant.setIsSpeaking(true);
			active.push(participant);
		}
		if (!seen.has(this.localParticipant.sid)) {
			this.localParticipant.audioLevel = 0;
			this.localParticipant.setIsSpeaking(false);
		}
		for (const participant of this.remoteParticipants.values()) {
			if (seen.has(participant.sid)) continue;
			participant.audioLevel = 0;
			participant.setIsSpeaking(false);
		}
		this.activeSpeakers = active;
		this.emitWhenConnected(() => this.emit(RoomEvent.ActiveSpeakersChanged, active));
	}

	private onConnectionQuality(updates: ReadonlyArray<FluxerVoiceRoomConnectionQuality>): void {
		for (const update of updates) {
			const participant =
				update.participantSid === this.localParticipant.sid
					? this.localParticipant
					: this.participantBySid(update.participantSid);
			participant?.setConnectionQuality(update.quality);
		}
	}

	private onStreamStates(states: ReadonlyArray<FluxerVoiceRoomStreamState>): void {
		for (const state of states) {
			const participant = this.participantBySid(state.participantSid);
			const publication = participant?.getTrackPublicationBySid(state.trackSid);
			const track = publication?.track;
			if (participant === undefined || publication === undefined || track === undefined) continue;
			const next = state.paused ? Track.StreamState.Paused : Track.StreamState.Active;
			if (next === track.streamState) continue;
			track.setStreamState(next);
			participant.emit(ParticipantEvent.TrackStreamStateChanged, publication, next);
			this.emitWhenConnected(() => this.emit(RoomEvent.TrackStreamStateChanged, publication, next, participant));
		}
	}

	private onReconnecting(): void {
		if (this.setState(ConnectionState.Reconnecting)) this.emit(RoomEvent.Reconnecting);
	}

	private onReconnected(): void {
		if (this.state !== ConnectionState.Reconnecting) return;
		this.setState(ConnectionState.Connected);
		this.emit(RoomEvent.Reconnected);
		const buffered = this.buffered;
		this.buffered = [];
		for (const event of buffered) event.emit();
	}

	private onDisconnected(outcome: FluxerVoiceOutcome | null): void {
		this.handleDisconnect(true, disconnectReason(outcome));
	}

	private handleDisconnect(stopTracks: boolean, reason: DisconnectReason): void {
		this.buffered = [];
		if (this.state === ConnectionState.Disconnected) return;
		try {
			for (const participant of this.remoteParticipants.values()) {
				for (const sid of [...participant.trackPublications.keys()]) participant.unpublishTrack(sid, false);
			}
			this.localParticipant.releaseAll(stopTracks);
			for (const participant of this.remoteParticipants.values()) participant.removeAllListeners();
			this.remoteParticipants.clear();
			this.activeSpeakers = [];
		} finally {
			this.setState(ConnectionState.Disconnected);
			this.emit(RoomEvent.Disconnected, reason);
			this.mountEvents.disconnected();
		}
	}
}

export function createFluxerVoiceCallRoom(
	target: FluxerVoiceRoomTarget,
	grant: FluxerVoiceRoomGrant<Room>,
): Promise<Room> {
	return mountFluxerVoiceRoom<Room>(target, grant, (rooms, events) => new FluxerVoiceCallRoom(rooms.create(), events));
}

export function isFluxerVoiceCallOwner(owner: Room | LocalParticipant | null | undefined): boolean {
	return owner instanceof FluxerVoiceCallRoom || owner instanceof FluxerVoiceLocalParticipant;
}

function voiceRoomOf(room: Room | undefined): FluxerVoiceMediaRoom | null {
	return room instanceof FluxerVoiceCallRoom ? room.voiceRoom : null;
}

export function fluxerVoiceRoomVideoPaused(room: Room | undefined, track: Track | undefined): boolean {
	return (
		voiceRoomOf(room) !== null &&
		track?.streamState === Track.StreamState.Paused &&
		!fluxerVoiceRoomVideoDecodeFailed(room, track)
	);
}

export function fluxerVoiceRoomVideoDecodeFailed(room: Room | undefined, track: Track | undefined): boolean {
	const sid = track?.sid;
	return sid !== undefined && voiceRoomOf(room)?.remoteVideoDecodeFailed(sid) === true;
}

export function fluxerVoiceRoomVideoFrozen(room: Room | undefined, track: Track | undefined): boolean {
	const sid = track?.sid;
	return sid !== undefined && voiceRoomOf(room)?.remoteVideoFrozen(sid) === true;
}

export function watchFluxerVoiceRoomVideoFrozen(
	room: Room | undefined,
	track: Track | undefined,
	listener: () => void,
): () => void {
	const sid = track?.sid;
	const voiceRoom = voiceRoomOf(room);
	if (voiceRoom === null || sid === undefined) {
		return () => {};
	}
	return voiceRoom.onRemoteVideoFrozenChanged((changed) => {
		if (changed === sid) {
			listener();
		}
	});
}
