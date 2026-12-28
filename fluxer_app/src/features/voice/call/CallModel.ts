// SPDX-License-Identifier: AGPL-3.0-or-later

export const Track = Object.freeze({
	Source: Object.freeze({
		Camera: 'camera',
		Microphone: 'microphone',
		ScreenShare: 'screen_share',
		ScreenShareAudio: 'screen_share_audio',
		Unknown: 'unknown',
	} as const),
	Kind: Object.freeze({
		Audio: 'audio',
		Video: 'video',
		Unknown: 'unknown',
	} as const),
	StreamState: Object.freeze({
		Active: 'active',
		Paused: 'paused',
		Unknown: 'unknown',
	} as const),
});

export declare namespace Track {
	type Source = (typeof Track.Source)[keyof typeof Track.Source];
	type Kind = (typeof Track.Kind)[keyof typeof Track.Kind];
	type StreamState = (typeof Track.StreamState)[keyof typeof Track.StreamState];
	type SID = string;
	interface Dimensions {
		width: number;
		height: number;
	}
}

export const ConnectionQuality = Object.freeze({
	Excellent: 'excellent',
	Good: 'good',
	Poor: 'poor',
	Lost: 'lost',
	Unknown: 'unknown',
} as const);

export type ConnectionQuality = (typeof ConnectionQuality)[keyof typeof ConnectionQuality];

export const ConnectionState = Object.freeze({
	Disconnected: 'disconnected',
	Connecting: 'connecting',
	Connected: 'connected',
	Reconnecting: 'reconnecting',
	SignalReconnecting: 'signalReconnecting',
} as const);

export type ConnectionState = (typeof ConnectionState)[keyof typeof ConnectionState];

export const VideoQuality = Object.freeze({
	LOW: 0,
	MEDIUM: 1,
	HIGH: 2,
} as const);

export type VideoQuality = (typeof VideoQuality)[keyof typeof VideoQuality];

export const DisconnectReason = Object.freeze({
	UNKNOWN_REASON: 0,
	CLIENT_INITIATED: 1,
	DUPLICATE_IDENTITY: 2,
	SERVER_SHUTDOWN: 3,
	PARTICIPANT_REMOVED: 4,
	ROOM_DELETED: 5,
	STATE_MISMATCH: 6,
	JOIN_FAILURE: 7,
	MIGRATION: 8,
	SIGNAL_CLOSE: 9,
	ROOM_CLOSED: 10,
	USER_UNAVAILABLE: 11,
	USER_REJECTED: 12,
	SIP_TRUNK_FAILURE: 13,
	CONNECTION_TIMEOUT: 14,
	MEDIA_FAILURE: 15,
} as const);

export type DisconnectReason = (typeof DisconnectReason)[keyof typeof DisconnectReason];

export const RoomEvent = Object.freeze({
	Connected: 'connected',
	Reconnecting: 'reconnecting',
	SignalReconnecting: 'signalReconnecting',
	Reconnected: 'reconnected',
	Disconnected: 'disconnected',
	ConnectionStateChanged: 'connectionStateChanged',
	ParticipantConnected: 'participantConnected',
	ParticipantDisconnected: 'participantDisconnected',
	TrackPublished: 'trackPublished',
	TrackSubscribed: 'trackSubscribed',
	TrackSubscriptionFailed: 'trackSubscriptionFailed',
	TrackUnpublished: 'trackUnpublished',
	TrackUnsubscribed: 'trackUnsubscribed',
	TrackMuted: 'trackMuted',
	TrackUnmuted: 'trackUnmuted',
	LocalTrackPublished: 'localTrackPublished',
	LocalTrackUnpublished: 'localTrackUnpublished',
	ActiveSpeakersChanged: 'activeSpeakersChanged',
	ParticipantMetadataChanged: 'participantMetadataChanged',
	ParticipantNameChanged: 'participantNameChanged',
	ParticipantAttributesChanged: 'participantAttributesChanged',
	DataReceived: 'dataReceived',
	ConnectionQualityChanged: 'connectionQualityChanged',
	TrackStreamStateChanged: 'trackStreamStateChanged',
	TrackSubscriptionStatusChanged: 'trackSubscriptionStatusChanged',
	AudioPlaybackStatusChanged: 'audioPlaybackChanged',
	RoomMetadataChanged: 'roomMetadataChanged',
	ParticipantPermissionsChanged: 'participantPermissionsChanged',
	TrackSubscriptionPermissionChanged: 'trackSubscriptionPermissionChanged',
} as const);

export type RoomEvent = (typeof RoomEvent)[keyof typeof RoomEvent];

export const ParticipantEvent = Object.freeze({
	TrackPublished: 'trackPublished',
	TrackSubscribed: 'trackSubscribed',
	TrackUnpublished: 'trackUnpublished',
	TrackUnsubscribed: 'trackUnsubscribed',
	TrackMuted: 'trackMuted',
	TrackUnmuted: 'trackUnmuted',
	LocalTrackPublished: 'localTrackPublished',
	LocalTrackUnpublished: 'localTrackUnpublished',
	LocalSenderCreated: 'localSenderCreated',
	IsSpeakingChanged: 'isSpeakingChanged',
	ConnectionQualityChanged: 'connectionQualityChanged',
	TrackStreamStateChanged: 'trackStreamStateChanged',
	AudioStreamAcquired: 'audioStreamAcquired',
} as const);

export type ParticipantEvent = (typeof ParticipantEvent)[keyof typeof ParticipantEvent];

export const TrackEvent = Object.freeze({
	Muted: 'muted',
	Unmuted: 'unmuted',
	Restarted: 'restarted',
	Ended: 'ended',
	VideoDimensionsChanged: 'videoDimensionsChanged',
	VideoPlaybackStarted: 'videoPlaybackStarted',
	ElementAttached: 'elementAttached',
	ElementDetached: 'elementDetached',
	TrackProcessorUpdate: 'trackProcessorUpdate',
} as const);

export type TrackEvent = (typeof TrackEvent)[keyof typeof TrackEvent];

export const BackupCodecPolicy = Object.freeze({
	PREFER_REGRESSION: 0,
	SIMULCAST: 1,
	REGRESSION: 2,
} as const);

export type BackupCodecPolicy = (typeof BackupCodecPolicy)[keyof typeof BackupCodecPolicy];

export type VideoCodec = 'vp8' | 'h264' | 'vp9' | 'av1' | 'h265';

export type BackupVideoCodec = 'vp8' | 'h264';

export type ScalabilityMode =
	| 'L1T1'
	| 'L1T2'
	| 'L1T3'
	| 'L2T1'
	| 'L2T1h'
	| 'L2T1_KEY'
	| 'L2T2'
	| 'L2T2h'
	| 'L2T2_KEY'
	| 'L2T3'
	| 'L2T3h'
	| 'L2T3_KEY'
	| 'L3T1'
	| 'L3T1h'
	| 'L3T1_KEY'
	| 'L3T2'
	| 'L3T2h'
	| 'L3T2_KEY'
	| 'L3T3'
	| 'L3T3h'
	| 'L3T3_KEY';

export interface VideoResolution {
	width: number;
	height: number;
	frameRate?: number;
	aspectRatio?: number;
}

export interface VideoEncoding {
	maxBitrate: number;
	maxFramerate?: number;
	priority?: RTCPriorityType;
}

export interface AudioPreset {
	maxBitrate: number;
	priority?: RTCPriorityType;
}

export interface VideoPresetLayer {
	readonly width: number;
	readonly height: number;
	readonly aspectRatio?: number;
	readonly encoding: VideoEncoding;
}

export interface TrackPublishDefaults {
	videoEncoding?: VideoEncoding;
	backupCodec?: true | false | {codec: BackupVideoCodec; encoding?: VideoEncoding};
	backupCodecPolicy?: BackupCodecPolicy;
	screenShareEncoding?: VideoEncoding;
	videoCodec?: VideoCodec;
	audioPreset?: AudioPreset;
	dtx?: boolean;
	red?: boolean;
	forceStereo?: boolean;
	simulcast?: boolean;
	scalabilityMode?: ScalabilityMode;
	degradationPreference?: RTCDegradationPreference;
	videoSimulcastLayers?: Array<VideoPresetLayer>;
	screenShareSimulcastLayers?: Array<VideoPresetLayer>;
	stopMicTrackOnMute?: boolean;
	preConnectBuffer?: boolean;
}

export interface TrackPublishOptions extends TrackPublishDefaults {
	name?: string;
	source?: Track.Source;
	stream?: string;
}

export interface ProcessorOptions<T extends Track.Kind> {
	kind: T;
	track: MediaStreamTrack;
	element?: HTMLMediaElement;
	audioContext?: AudioContext;
	localTrack?: LocalTrack;
}

export interface AudioProcessorOptions extends ProcessorOptions<typeof Track.Kind.Audio> {
	audioContext: AudioContext;
}

export interface VideoProcessorOptions extends ProcessorOptions<typeof Track.Kind.Video> {}

export interface TrackProcessor<T extends Track.Kind, U extends ProcessorOptions<T> = ProcessorOptions<T>> {
	name: string;
	init(opts: U): Promise<void>;
	restart(opts: U): Promise<void>;
	destroy(): Promise<void>;
	processedTrack?: MediaStreamTrack;
	onUnpublish?: () => Promise<void>;
}

export interface AudioCaptureOptions {
	autoGainControl?: ConstrainBoolean;
	channelCount?: ConstrainULong;
	deviceId?: ConstrainDOMString;
	echoCancellation?: ConstrainBoolean;
	latency?: ConstrainDouble;
	noiseSuppression?: ConstrainBoolean;
	voiceIsolation?: ConstrainBoolean;
	restrictOwnAudio?: ConstrainBoolean;
	sampleRate?: ConstrainULong;
	sampleSize?: ConstrainULong;
	processor?: TrackProcessor<typeof Track.Kind.Audio, AudioProcessorOptions>;
}

export interface VideoCaptureOptions {
	deviceId?: ConstrainDOMString;
	frameRate?: ConstrainDouble;
	facingMode?: 'user' | 'environment' | 'left' | 'right';
	resolution?: VideoResolution;
	processor?: TrackProcessor<typeof Track.Kind.Video, VideoProcessorOptions>;
}

export interface CreateLocalTracksOptions {
	audio?: boolean | AudioCaptureOptions;
	video?: boolean | VideoCaptureOptions;
}

export interface ScreenShareCaptureOptions {
	audio?: boolean | AudioCaptureOptions;
	video?: true | {displaySurface?: 'window' | 'browser' | 'monitor'};
	resolution?: VideoResolution;
	controller?: unknown;
	selfBrowserSurface?: 'include' | 'exclude';
	surfaceSwitching?: 'include' | 'exclude';
	systemAudio?: 'include' | 'exclude';
	windowAudio?: 'system' | 'window' | 'exclude';
	monitorTypeSurfaces?: 'include' | 'exclude';
	contentHint?: 'detail' | 'text' | 'motion';
	restrictOwnAudio?: boolean;
	suppressLocalAudioPlayback?: boolean;
	preferCurrentTab?: boolean;
	onDisplayMediaStream?: (stream: MediaStream) => void;
}

export interface TrackSender {
	readonly track: MediaStreamTrack | null;
	readonly transport?: {readonly state: string} | null;
	replaceTrack(track: MediaStreamTrack | null): Promise<void>;
	getParameters(): RTCRtpSendParameters;
	setParameters(parameters: RTCRtpSendParameters): Promise<void>;
	getStats(): Promise<RTCStatsReport>;
}

type Listener = (...args: Array<never>) => void;

export interface CallEmitter<Events extends {[K in keyof Events]: Listener}> {
	on<E extends keyof Events>(event: E, listener: Events[E]): this;
	once<E extends keyof Events>(event: E, listener: Events[E]): this;
	off<E extends keyof Events>(event: E, listener: Events[E]): this;
	removeAllListeners(event?: keyof Events): this;
	listenerCount(event: keyof Events): number;
}

export interface TrackEventCallbacks {
	muted: (track?: unknown) => void;
	unmuted: (track?: unknown) => void;
	restarted: (track?: unknown) => void;
	ended: (track?: unknown) => void;
	videoDimensionsChanged: (dimensions: Track.Dimensions, track?: unknown) => void;
	videoPlaybackStarted: () => void;
	elementAttached: (element: HTMLMediaElement) => void;
	elementDetached: (element: HTMLMediaElement) => void;
	trackProcessorUpdate: (processor?: TrackProcessor<Track.Kind>) => void;
}

export interface Track extends CallEmitter<TrackEventCallbacks> {
	readonly kind: Track.Kind;
	source: Track.Source;
	sid?: Track.SID;
	readonly isMuted: boolean;
	readonly mediaStreamTrack: MediaStreamTrack;
	readonly mediaStream?: MediaStream;
	readonly mediaStreamID: string;
	readonly streamState: Track.StreamState;
	readonly attachedElements: Array<HTMLMediaElement>;
	readonly isLocal: boolean;
	attach(): HTMLMediaElement;
	attach(element: HTMLMediaElement): HTMLMediaElement;
	detach(): Array<HTMLMediaElement>;
	detach(element: HTMLMediaElement): HTMLMediaElement;
	stop(): void;
	getRTCStatsReport(): Promise<RTCStatsReport | undefined>;
}

export interface LocalTrack extends Track {
	readonly sender?: TrackSender;
	codec?: VideoCodec;
	readonly constraints: MediaTrackConstraints;
	readonly isUpstreamPaused: boolean;
	readonly dimensions: Track.Dimensions | undefined;
	mute(): Promise<this>;
	unmute(): Promise<this>;
	replaceTrack(track: MediaStreamTrack, userProvidedTrack?: boolean): Promise<this>;
	restartTrack(constraints?: unknown): Promise<void>;
	setDeviceId(deviceId: ConstrainDOMString): Promise<boolean>;
	setProcessor(processor: TrackProcessor<Track.Kind>, showProcessedStreamLocally?: boolean): Promise<void>;
	getProcessor(): TrackProcessor<Track.Kind> | undefined;
	stopProcessor(keepElement?: boolean): Promise<void>;
	stopProcessorIfCurrent(processor: TrackProcessor<Track.Kind>, keepElement?: boolean): Promise<boolean>;
	runWithTrackChangeLock<T>(operation: () => Promise<T>): Promise<T>;
	stageTrackReplacement(track: MediaStreamTrack): Promise<this>;
	commitStagedTrackReplacement(track: MediaStreamTrack, userProvidedTrack: boolean): Promise<this>;
}

export interface LocalAudioTrack extends LocalTrack {
	readonly kind: typeof Track.Kind.Audio;
	setAudioContext(audioContext: AudioContext | undefined): void;
	restartTrack(options?: AudioCaptureOptions): Promise<void>;
}

export interface LocalVideoTrack extends LocalTrack {
	readonly kind: typeof Track.Kind.Video;
	restartTrack(options?: VideoCaptureOptions): Promise<void>;
	setDegradationPreference(preference: RTCDegradationPreference): Promise<void>;
}

export interface RemoteTrack extends Track {}

export interface RemoteAudioTrack extends RemoteTrack {
	readonly kind: typeof Track.Kind.Audio;
	setVolume(volume: number): void;
	getVolume(): number;
	setSinkId(deviceId: string): Promise<void>;
}

export interface RemoteVideoTrack extends RemoteTrack {
	readonly kind: typeof Track.Kind.Video;
}

export interface TrackPublication {
	readonly kind: Track.Kind;
	readonly trackName: string;
	readonly trackSid: Track.SID;
	readonly track?: Track;
	readonly source: Track.Source;
	readonly mimeType?: string;
	readonly dimensions?: Track.Dimensions;
	readonly simulcasted?: boolean;
	readonly isMuted: boolean;
	readonly isEnabled: boolean;
	readonly isSubscribed: boolean;
	readonly isLocal: boolean;
	readonly audioTrack: LocalAudioTrack | RemoteAudioTrack | undefined;
	readonly videoTrack: LocalVideoTrack | RemoteVideoTrack | undefined;
}

export interface LocalTrackPublication extends TrackPublication {
	readonly track?: LocalTrack;
	readonly options?: TrackPublishOptions;
	readonly isUpstreamPaused: boolean | undefined;
	readonly audioTrack: LocalAudioTrack | undefined;
	readonly videoTrack: LocalVideoTrack | undefined;
	mute(): Promise<LocalTrack | undefined>;
	unmute(): Promise<LocalTrack | undefined>;
}

export interface RemoteTrackPublication extends TrackPublication {
	readonly track?: RemoteTrack;
	readonly isDesired: boolean;
	readonly subscriptionStatus: 'desired' | 'subscribed' | 'unsubscribed';
	readonly permissionStatus: 'allowed' | 'not_allowed';
	readonly videoQuality: VideoQuality | undefined;
	readonly audioTrack: RemoteAudioTrack | undefined;
	readonly videoTrack: RemoteVideoTrack | undefined;
	setSubscribed(subscribed: boolean): void;
	setEnabled(enabled: boolean): void;
	setVideoQuality(quality: VideoQuality): void;
	setVideoDimensions(dimensions: Track.Dimensions): void;
}

export interface ParticipantPermission {
	readonly canPublish: boolean;
	readonly canSubscribe: boolean;
	readonly canPublishData: boolean;
}

export interface ParticipantEventCallbacks {
	trackPublished: (publication: RemoteTrackPublication) => void;
	trackSubscribed: (track: RemoteTrack, publication: RemoteTrackPublication) => void;
	trackUnpublished: (publication: RemoteTrackPublication) => void;
	trackUnsubscribed: (track: RemoteTrack, publication: RemoteTrackPublication) => void;
	trackMuted: (publication: TrackPublication) => void;
	trackUnmuted: (publication: TrackPublication) => void;
	localTrackPublished: (publication: LocalTrackPublication) => void;
	localTrackUnpublished: (publication: LocalTrackPublication) => void;
	localSenderCreated: (sender: TrackSender, track: Track, codec?: VideoCodec, trackId?: string) => void;
	isSpeakingChanged: (speaking: boolean) => void;
	connectionQualityChanged: (connectionQuality: ConnectionQuality) => void;
	trackStreamStateChanged: (publication: RemoteTrackPublication, streamState: Track.StreamState) => void;
	audioStreamAcquired: () => void;
}

export interface Participant extends CallEmitter<ParticipantEventCallbacks> {
	readonly sid: string;
	readonly identity: string;
	readonly name?: string;
	readonly metadata?: string;
	readonly attributes: Readonly<Record<string, string>>;
	readonly audioLevel: number;
	readonly isSpeaking: boolean;
	readonly lastSpokeAt?: Date | undefined;
	readonly joinedAt: Date | undefined;
	readonly permissions?: ParticipantPermission;
	readonly connectionQuality: ConnectionQuality;
	readonly isLocal: boolean;
	readonly isCameraEnabled: boolean;
	readonly isMicrophoneEnabled: boolean;
	readonly isScreenShareEnabled: boolean;
	readonly trackPublications: Map<string, TrackPublication>;
	readonly audioTrackPublications: Map<string, TrackPublication>;
	readonly videoTrackPublications: Map<string, TrackPublication>;
	getTrackPublication(source: Track.Source): TrackPublication | undefined;
	getTrackPublications(): Array<TrackPublication>;
}

export interface DataPublishOptions {
	reliable?: boolean;
	destinationIdentities?: Array<string>;
	topic?: string;
}

export interface LocalParticipant extends Participant {
	readonly isLocal: boolean;
	readonly trackPublications: Map<string, LocalTrackPublication>;
	readonly audioTrackPublications: Map<string, LocalTrackPublication>;
	readonly videoTrackPublications: Map<string, LocalTrackPublication>;
	getTrackPublication(source: Track.Source): LocalTrackPublication | undefined;
	createTracks(options?: CreateLocalTracksOptions): Promise<Array<LocalTrack>>;
	publishTrack(track: LocalTrack | MediaStreamTrack, options?: TrackPublishOptions): Promise<LocalTrackPublication>;
	unpublishTrack(
		track: LocalTrack | MediaStreamTrack,
		stopOnUnpublish?: boolean,
	): Promise<LocalTrackPublication | undefined>;
	publishData(data: Uint8Array, options?: DataPublishOptions): Promise<void>;
	setCameraEnabled(
		enabled: boolean,
		options?: VideoCaptureOptions,
		publishOptions?: TrackPublishOptions,
	): Promise<LocalTrackPublication | undefined>;
	setScreenShareEnabled(
		enabled: boolean,
		options?: ScreenShareCaptureOptions,
		publishOptions?: TrackPublishOptions,
		audioPublishOptions?: TrackPublishOptions,
	): Promise<LocalTrackPublication | undefined>;
}

export interface RemoteParticipant extends Participant {
	readonly trackPublications: Map<string, RemoteTrackPublication>;
	readonly audioTrackPublications: Map<string, RemoteTrackPublication>;
	readonly videoTrackPublications: Map<string, RemoteTrackPublication>;
	getTrackPublication(source: Track.Source): RemoteTrackPublication | undefined;
	getTrackPublicationBySid(sid: Track.SID): RemoteTrackPublication | undefined;
}

export interface RoomEventCallbacks {
	connected: () => void;
	reconnecting: () => void;
	signalReconnecting: () => void;
	reconnected: () => void;
	disconnected: (reason?: DisconnectReason) => void;
	connectionStateChanged: (state: ConnectionState) => void;
	participantConnected: (participant: RemoteParticipant) => void;
	participantDisconnected: (participant: RemoteParticipant, disconnectReason?: DisconnectReason) => void;
	trackPublished: (publication: RemoteTrackPublication, participant: RemoteParticipant) => void;
	trackSubscribed: (track: RemoteTrack, publication: RemoteTrackPublication, participant: RemoteParticipant) => void;
	trackSubscriptionFailed: (trackSid: string, participant: RemoteParticipant) => void;
	trackUnpublished: (publication: RemoteTrackPublication, participant: RemoteParticipant) => void;
	trackUnsubscribed: (track: RemoteTrack, publication: RemoteTrackPublication, participant: RemoteParticipant) => void;
	trackMuted: (publication: TrackPublication, participant: Participant) => void;
	trackUnmuted: (publication: TrackPublication, participant: Participant) => void;
	localTrackPublished: (publication: LocalTrackPublication, participant: LocalParticipant) => void;
	localTrackUnpublished: (publication: LocalTrackPublication, participant: LocalParticipant) => void;
	participantMetadataChanged: (metadata: string | undefined, participant: RemoteParticipant | LocalParticipant) => void;
	participantNameChanged: (name: string, participant: RemoteParticipant | LocalParticipant) => void;
	participantAttributesChanged: (
		changedAttributes: Record<string, string>,
		participant: RemoteParticipant | LocalParticipant,
	) => void;
	activeSpeakersChanged: (speakers: Array<Participant>) => void;
	dataReceived: (payload: Uint8Array, participant?: RemoteParticipant, kind?: number, topic?: string) => void;
	connectionQualityChanged: (quality: ConnectionQuality, participant: Participant) => void;
	trackStreamStateChanged: (
		publication: RemoteTrackPublication,
		streamState: Track.StreamState,
		participant: RemoteParticipant,
	) => void;
	trackSubscriptionStatusChanged: (
		publication: RemoteTrackPublication,
		status: 'desired' | 'subscribed' | 'unsubscribed',
		participant: RemoteParticipant,
	) => void;
	audioPlaybackChanged: (playing: boolean) => void;
	roomMetadataChanged: (metadata: string) => void;
	participantPermissionsChanged: (
		prevPermissions: ParticipantPermission | undefined,
		participant: RemoteParticipant | LocalParticipant,
	) => void;
	trackSubscriptionPermissionChanged: (
		publication: RemoteTrackPublication,
		status: 'allowed' | 'not_allowed',
		participant: RemoteParticipant,
	) => void;
}

export interface RoomConnectOptions {
	autoSubscribe?: boolean;
}

export interface Room extends CallEmitter<RoomEventCallbacks> {
	readonly name: string;
	readonly state: ConnectionState;
	readonly numParticipants: number;
	readonly localParticipant: LocalParticipant;
	readonly remoteParticipants: Map<string, RemoteParticipant>;
	readonly activeSpeakers: Array<Participant>;
	readonly isE2EEEnabled: boolean;
	readonly canPlaybackAudio: boolean;
	startAudio(): Promise<void>;
	connect(url: string, token: string, options?: RoomConnectOptions): Promise<void>;
	disconnect(stopTracks?: boolean): Promise<void>;
	setE2EEEnabled(enabled: boolean): Promise<void>;
	switchActiveDevice(kind: MediaDeviceKind, deviceId: string, exact?: boolean): Promise<boolean>;
}

export function isLocalVideoTrack(track: Track | null | undefined): track is LocalVideoTrack {
	return track?.isLocal === true && track.kind === Track.Kind.Video;
}

export interface LocalTrackFactory {
	owns(track: LocalTrack): boolean;
	createLocalAudioTrack(options?: AudioCaptureOptions): Promise<LocalAudioTrack>;
	createLocalVideoTrack(options?: VideoCaptureOptions): Promise<LocalVideoTrack>;
	localAudioTrack(
		mediaStreamTrack: MediaStreamTrack,
		constraints?: MediaTrackConstraints,
		userProvidedTrack?: boolean,
	): LocalAudioTrack;
	localVideoTrack(
		mediaStreamTrack: MediaStreamTrack,
		constraints?: MediaTrackConstraints,
		userProvidedTrack?: boolean,
	): LocalVideoTrack;
}
