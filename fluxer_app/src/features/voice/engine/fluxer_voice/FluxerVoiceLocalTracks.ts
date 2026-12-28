// SPDX-License-Identifier: AGPL-3.0-or-later

import {CallEventEmitter} from '@app/features/voice/call/CallEventEmitter';
import {
	type AudioCaptureOptions,
	type CreateLocalTracksOptions,
	type LocalAudioTrack,
	type LocalTrack,
	type LocalTrackFactory,
	type LocalVideoTrack,
	type ScreenShareCaptureOptions,
	Track,
	TrackEvent,
	type TrackEventCallbacks,
	type TrackProcessor,
	type TrackSender,
	type VideoCaptureOptions,
	type VideoCodec,
} from '@app/features/voice/call/CallModel';

const AUDIO_CAPTURE_DEFAULTS: AudioCaptureOptions = Object.freeze({
	deviceId: {ideal: 'default'},
	autoGainControl: true,
	echoCancellation: true,
	noiseSuppression: true,
	voiceIsolation: true,
});

const VIDEO_CAPTURE_DEFAULTS: VideoCaptureOptions = Object.freeze({
	deviceId: {ideal: 'default'},
	resolution: {width: 1280, height: 720, frameRate: 30, aspectRatio: 16 / 9},
});

const SCREEN_SHARE_DEFAULT_RESOLUTION = Object.freeze({width: 1920, height: 1080, frameRate: 30});

class TrackChangeLock {
	private tail: Promise<void> = Promise.resolve();

	async run<T>(operation: () => Promise<T>): Promise<T> {
		const previous = this.tail;
		let release = (): void => {};
		this.tail = new Promise<void>((resolve) => {
			release = resolve;
		});
		await previous;
		try {
			return await operation();
		} finally {
			release();
		}
	}
}

export class FluxerVoiceTrackError extends Error {
	override readonly name = 'FluxerVoiceTrackError';
}

function attachToElement(track: MediaStreamTrack, element: HTMLMediaElement): void {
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

function detachFromElement(track: MediaStreamTrack, element: HTMLMediaElement): void {
	if (!(element.srcObject instanceof MediaStream)) return;
	const stream = element.srcObject;
	stream.removeTrack(track);
	element.srcObject = stream.getTracks().length > 0 ? stream : null;
}

function withoutProcessor<T extends {processor?: unknown}>(options: T): Omit<T, 'processor'> {
	const {processor: _processor, ...rest} = options;
	return rest;
}

function fillDefaults<T extends object>(options: T, defaults: T): T {
	const filled: Record<string, unknown> = Object.fromEntries(Object.entries(options));
	for (const [key, value] of Object.entries(defaults)) {
		if (filled[key] === undefined) filled[key] = value;
	}
	return filled as T;
}

function audioConstraints(options: AudioCaptureOptions): MediaTrackConstraints {
	return {deviceId: {ideal: 'default'}, ...withoutProcessor(options)} as MediaTrackConstraints;
}

function videoConstraints(options: VideoCaptureOptions): MediaTrackConstraints {
	const {resolution, ...rest} = withoutProcessor(options);
	const constraints: Record<string, unknown> = {deviceId: {ideal: 'default'}, ...rest};
	if (resolution !== undefined) {
		for (const [key, value] of Object.entries(resolution)) {
			if (constraints[key] === undefined) constraints[key] = value;
		}
	}
	return constraints as MediaTrackConstraints;
}

function requestedDeviceId(deviceId: ConstrainDOMString): string | undefined {
	if (typeof deviceId === 'string') return deviceId;
	if (Array.isArray(deviceId)) return deviceId[0];
	const exact = deviceId.exact ?? deviceId.ideal;
	return Array.isArray(exact) ? exact[0] : exact;
}

function onlyTrack(stream: MediaStream, kind: 'audio' | 'video'): MediaStreamTrack {
	const track = kind === 'audio' ? stream.getAudioTracks()[0] : stream.getVideoTracks()[0];
	if (track === undefined) {
		for (const other of stream.getTracks()) other.stop();
		throw new FluxerVoiceTrackError(`getUserMedia returned no ${kind} track`);
	}
	return track;
}

export class FluxerVoiceLocalTrack<K extends Track.Kind = Track.Kind>
	extends CallEventEmitter<TrackEventCallbacks>
	implements LocalTrack
{
	source: Track.Source = Track.Source.Unknown;
	sid?: Track.SID;
	codec?: VideoCodec;
	isMuted = false;
	readonly isLocal = true;
	readonly attachedElements: Array<HTMLMediaElement> = [];
	readonly streamState = Track.StreamState.Active;
	readonly isUpstreamPaused = false;
	mediaStream: MediaStream;
	private rawTrack: MediaStreamTrack;
	private trackConstraints: MediaTrackConstraints;
	private providedByUser: boolean;
	private senderValue: TrackSender | undefined = undefined;
	private processor: TrackProcessor<Track.Kind> | undefined = undefined;
	private processorElement: HTMLMediaElement | undefined = undefined;
	private stagedReplacement: MediaStreamTrack | undefined = undefined;
	private audioContext: AudioContext | undefined = undefined;
	private stopped = false;
	private readonly lock = new TrackChangeLock();
	private readonly muteLock = new TrackChangeLock();

	constructor(
		readonly kind: K,
		mediaStreamTrack: MediaStreamTrack,
		constraints: MediaTrackConstraints | undefined,
		userProvidedTrack: boolean,
	) {
		super();
		this.rawTrack = mediaStreamTrack;
		this.mediaStream = new MediaStream([mediaStreamTrack]);
		this.trackConstraints = constraints ?? mediaStreamTrack.getConstraints();
		this.providedByUser = userProvidedTrack;
		mediaStreamTrack.addEventListener('ended', this.handleEnded);
	}

	get mediaStreamTrack(): MediaStreamTrack {
		return this.processor?.processedTrack ?? this.rawTrack;
	}

	get mediaStreamID(): string {
		return this.mediaStream.id;
	}

	get constraints(): MediaTrackConstraints {
		return this.trackConstraints;
	}

	get dimensions(): Track.Dimensions | undefined {
		if (this.kind !== Track.Kind.Video) return undefined;
		const {width, height} = this.rawTrack.getSettings();
		return width !== undefined && height !== undefined ? {width, height} : undefined;
	}

	get sender(): TrackSender | undefined {
		return this.senderValue;
	}

	bindSender(sender: TrackSender | undefined): void {
		this.senderValue = sender;
		this.applyMuteState(this.rawTrack, this.processor?.processedTrack);
	}

	setAudioContext(audioContext: AudioContext | undefined): void {
		this.audioContext = audioContext;
	}

	async setDegradationPreference(_preference: RTCDegradationPreference): Promise<void> {}

	attach(): HTMLMediaElement;
	attach(element: HTMLMediaElement): HTMLMediaElement;
	attach(element?: HTMLMediaElement): HTMLMediaElement {
		const target = element ?? document.createElement(this.kind === Track.Kind.Video ? 'video' : 'audio');
		if (!this.attachedElements.includes(target)) this.attachedElements.push(target);
		attachToElement(this.mediaStreamTrack, target);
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
			detachFromElement(this.mediaStreamTrack, element);
			const index = this.attachedElements.indexOf(element);
			if (index >= 0) {
				this.attachedElements.splice(index, 1);
				this.emit(TrackEvent.ElementDetached, element);
			}
			return element;
		}
		const detached = this.attachedElements.splice(0);
		for (const attached of detached) {
			detachFromElement(this.mediaStreamTrack, attached);
			this.emit(TrackEvent.ElementDetached, attached);
		}
		return detached;
	}

	stop(): void {
		this.stopped = true;
		this.rawTrack.removeEventListener('ended', this.handleEnded);
		this.rawTrack.stop();
		const processed = this.processor?.processedTrack;
		if (processed !== undefined && processed !== this.rawTrack) processed.stop();
	}

	async getRTCStatsReport(): Promise<RTCStatsReport | undefined> {
		return undefined;
	}

	async mute(): Promise<this> {
		return this.muteLock.run(async () => {
			if (this.isMuted) return this;
			if (this.stopsCaptureWhileMuted()) this.rawTrack.stop();
			this.setTrackMuted(true);
			return this;
		});
	}

	async unmute(): Promise<this> {
		return this.muteLock.run(async () => {
			if (!this.isMuted) return this;
			if (this.stopsCaptureWhileMuted() || (this.kind === Track.Kind.Audio && this.rawTrack.readyState === 'ended')) {
				if (!this.providedByUser) await this.restart(undefined, true);
			}
			this.setTrackMuted(false);
			return this;
		});
	}

	async replaceTrack(track: MediaStreamTrack, userProvidedTrack?: boolean): Promise<this> {
		await this.lock.run(async () => {
			if (this.stagedReplacement !== undefined) {
				throw new FluxerVoiceTrackError('cannot replace a track while a staged replacement is active');
			}
			if (this.senderValue === undefined) throw new FluxerVoiceTrackError('cannot replace an unpublished track');
			const previousProvidedByUser = this.providedByUser;
			this.providedByUser = userProvidedTrack ?? true;
			try {
				await this.setMediaStreamTrack(track, previousProvidedByUser, false);
			} catch (error) {
				this.providedByUser = previousProvidedByUser;
				throw error;
			}
		});
		return this;
	}

	async restartTrack(options?: AudioCaptureOptions | VideoCaptureOptions): Promise<void> {
		if (options === undefined) {
			await this.restart(undefined, false);
			return;
		}
		const constraints =
			this.kind === Track.Kind.Audio
				? audioConstraints(options as AudioCaptureOptions)
				: videoConstraints(options as VideoCaptureOptions);
		await this.restart(constraints, false);
	}

	async setDeviceId(deviceId: ConstrainDOMString): Promise<boolean> {
		const wanted = requestedDeviceId(deviceId);
		if (this.trackConstraints.deviceId === deviceId && this.rawTrack.getSettings().deviceId === wanted) return true;
		this.trackConstraints = {...this.trackConstraints, deviceId};
		if (this.isMuted) return true;
		await this.restart(this.trackConstraints, false);
		return wanted === undefined || this.rawTrack.getSettings().deviceId === wanted;
	}

	runWithTrackChangeLock<T>(operation: () => Promise<T>): Promise<T> {
		return this.lock.run(operation);
	}

	async stageTrackReplacement(track: MediaStreamTrack): Promise<this> {
		await this.lock.run(async () => {
			if (this.senderValue === undefined) {
				throw new FluxerVoiceTrackError('cannot stage a replacement for an unpublished track');
			}
			if (this.stagedReplacement !== undefined && this.stagedReplacement !== this.rawTrack) {
				throw new FluxerVoiceTrackError('staged replacement does not match the active source track');
			}
			if (track === this.rawTrack) throw new FluxerVoiceTrackError('cannot stage the active track as its replacement');
			if (track.readyState !== 'live') throw new FluxerVoiceTrackError('cannot stage an ended replacement track');
			const previousProvidedByUser = this.providedByUser;
			this.providedByUser = true;
			try {
				await this.setMediaStreamTrack(track, true, false);
				this.stagedReplacement = track;
			} catch (error) {
				this.providedByUser = previousProvidedByUser;
				throw error;
			}
		});
		return this;
	}

	async commitStagedTrackReplacement(track: MediaStreamTrack, userProvidedTrack: boolean): Promise<this> {
		await this.lock.run(async () => {
			if (this.stagedReplacement !== track || this.rawTrack !== track) {
				throw new FluxerVoiceTrackError('cannot commit a replacement that is not the active staged track');
			}
			if (this.senderValue === undefined) {
				throw new FluxerVoiceTrackError('cannot commit a replacement for an unpublished track');
			}
			if (track.readyState !== 'live') throw new FluxerVoiceTrackError('cannot commit an ended staged track');
			this.providedByUser = userProvidedTrack;
			this.stagedReplacement = undefined;
		});
		return this;
	}

	async setProcessor(processor: TrackProcessor<Track.Kind>, showProcessedStreamLocally = true): Promise<void> {
		await this.lock.run(async () => {
			const element = document.createElement(this.kind === Track.Kind.Video ? 'video' : 'audio');
			try {
				await processor.init({
					kind: this.kind,
					track: this.rawTrack,
					element,
					audioContext: this.audioContext,
					localTrack: this,
				});
			} catch (error) {
				await processor.destroy();
				throw error;
			}
			if (this.processor !== undefined) await this.stopCurrentProcessor(false);
			this.processor = processor;
			this.processorElement = element;
			const processed = processor.processedTrack;
			if (processed !== undefined) {
				if (showProcessedStreamLocally) {
					for (const attached of this.attachedElements) {
						detachFromElement(this.rawTrack, attached);
						attachToElement(processed, attached);
					}
				}
				await this.senderValue?.replaceTrack(processed);
			}
			this.applyMuteState(this.rawTrack, processed);
			this.emit(TrackEvent.TrackProcessorUpdate, processor);
		});
	}

	getProcessor(): TrackProcessor<Track.Kind> | undefined {
		return this.processor;
	}

	async stopProcessor(keepElement = true): Promise<void> {
		await this.lock.run(() => this.stopCurrentProcessor(keepElement));
	}

	async stopProcessorIfCurrent(processor: TrackProcessor<Track.Kind>, keepElement = true): Promise<boolean> {
		return this.lock.run(async () => {
			if (this.processor !== processor) return false;
			await this.stopCurrentProcessor(keepElement);
			return true;
		});
	}

	private async stopCurrentProcessor(keepElement: boolean): Promise<void> {
		const processor = this.processor;
		if (processor === undefined) return;
		const processed = processor.processedTrack;
		this.processor = undefined;
		if (!keepElement) {
			this.processorElement?.remove();
			this.processorElement = undefined;
		}
		if (processed !== undefined) {
			for (const attached of this.attachedElements) {
				detachFromElement(processed, attached);
				attachToElement(this.rawTrack, attached);
			}
		}
		const live = this.rawTrack.readyState === 'live';
		try {
			if (this.senderValue !== undefined) await this.senderValue.replaceTrack(live ? this.rawTrack : null);
			this.applyMuteState(this.rawTrack, undefined);
		} finally {
			if (processed !== undefined && processed !== this.rawTrack && processed.readyState !== 'ended') {
				processed.enabled = false;
				processed.stop();
			}
			await processor.destroy();
			this.emit(TrackEvent.TrackProcessorUpdate);
		}
	}

	private async restart(constraints: MediaTrackConstraints | undefined, unmuting: boolean): Promise<void> {
		await this.lock.run(async () => {
			if (this.stagedReplacement !== undefined) {
				throw new FluxerVoiceTrackError('cannot restart a track while a staged replacement is active');
			}
			this.stopped = false;
			const next = constraints ?? this.trackConstraints;
			const {deviceId, facingMode, ...rest} = next;
			const streamConstraints: MediaStreamConstraints =
				this.kind === Track.Kind.Video
					? {audio: false, video: deviceId !== undefined || facingMode !== undefined ? {deviceId, facingMode} : true}
					: {audio: deviceId !== undefined ? {deviceId, ...rest} : true, video: false};
			const previousProvidedByUser = this.providedByUser;
			this.rawTrack.removeEventListener('ended', this.handleEnded);
			this.rawTrack.stop();
			const kind = this.kind === Track.Kind.Video ? 'video' : 'audio';
			const track = onlyTrack(await navigator.mediaDevices.getUserMedia(streamConstraints), kind);
			try {
				if (this.kind === Track.Kind.Video) await track.applyConstraints(rest);
				this.providedByUser = false;
				await this.setMediaStreamTrack(track, previousProvidedByUser, unmuting);
			} catch (error) {
				this.providedByUser = previousProvidedByUser;
				track.stop();
				throw error;
			}
			this.trackConstraints = next;
			this.emit(TrackEvent.Restarted, this);
			if (this.stopped) this.stop();
		});
	}

	private async setMediaStreamTrack(
		next: MediaStreamTrack,
		preservePrevious: boolean,
		unmuting: boolean,
	): Promise<void> {
		if (next === this.rawTrack) return;
		const previous = this.rawTrack;
		for (const attached of this.attachedElements) detachFromElement(previous, attached);
		previous.removeEventListener('ended', this.handleEnded);
		let processed: MediaStreamTrack | undefined;
		try {
			if (this.processor !== undefined) {
				if (this.processorElement !== undefined) {
					attachToElement(next, this.processorElement);
					this.processorElement.muted = true;
				}
				await this.processor.restart({
					kind: this.kind,
					track: next,
					element: this.processorElement,
					audioContext: this.audioContext,
					localTrack: this,
				});
				processed = this.processor.processedTrack;
			}
			if (this.senderValue !== undefined && this.senderValue.transport?.state !== 'closed') {
				await this.senderValue.replaceTrack(processed ?? next);
			}
		} catch (error) {
			previous.addEventListener('ended', this.handleEnded);
			for (const attached of this.attachedElements) attachToElement(this.mediaStreamTrack, attached);
			throw error;
		}
		this.rawTrack = next;
		this.mediaStream = new MediaStream([next]);
		this.trackConstraints = next.getConstraints();
		next.addEventListener('ended', this.handleEnded);
		this.applyMuteState(next, processed, unmuting);
		for (const attached of this.attachedElements) attachToElement(processed ?? next, attached);
		if (!preservePrevious && previous !== next) previous.stop();
	}

	private stopsCaptureWhileMuted(): boolean {
		return this.kind === Track.Kind.Video && this.source === Track.Source.Camera && !this.providedByUser;
	}

	private keepsCaptureWhileMuted(): boolean {
		return this.kind === Track.Kind.Audio && this.source === Track.Source.Microphone && this.senderValue !== undefined;
	}

	private applyMuteState(raw: MediaStreamTrack, processed: MediaStreamTrack | undefined, unmuting = false): void {
		const target = this.kind === Track.Kind.Audio ? (processed ?? raw) : raw;
		target.enabled = unmuting || !this.isMuted || this.keepsCaptureWhileMuted();
		if (target !== raw) raw.enabled = true;
	}

	private setTrackMuted(muted: boolean): void {
		this.isMuted = muted;
		this.applyMuteState(this.rawTrack, this.processor?.processedTrack);
		this.emit(muted ? TrackEvent.Muted : TrackEvent.Unmuted, this);
	}

	private readonly handleEnded = (): void => {
		this.emit(TrackEvent.Ended, this);
	};
}

function localAudioTrack(
	mediaStreamTrack: MediaStreamTrack,
	constraints?: MediaTrackConstraints,
	userProvidedTrack = true,
): FluxerVoiceLocalTrack<typeof Track.Kind.Audio> {
	return new FluxerVoiceLocalTrack(Track.Kind.Audio, mediaStreamTrack, constraints, userProvidedTrack);
}

function localVideoTrack(
	mediaStreamTrack: MediaStreamTrack,
	constraints?: MediaTrackConstraints,
	userProvidedTrack = true,
): FluxerVoiceLocalTrack<typeof Track.Kind.Video> {
	return new FluxerVoiceLocalTrack(Track.Kind.Video, mediaStreamTrack, constraints, userProvidedTrack);
}

async function getUserMediaTrack(
	kind: 'audio' | 'video',
	constraints: MediaTrackConstraints,
): Promise<MediaStreamTrack> {
	const stream = await navigator.mediaDevices.getUserMedia(
		kind === 'audio' ? {audio: constraints, video: false} : {audio: false, video: constraints},
	);
	return onlyTrack(stream, kind);
}

async function captureUserMedia(
	kind: 'audio' | 'video',
	constraints: MediaTrackConstraints,
): Promise<{track: MediaStreamTrack; constraints: MediaTrackConstraints}> {
	const deviceId = constraints.deviceId;
	if (typeof deviceId !== 'string') return {track: await getUserMediaTrack(kind, constraints), constraints};
	const exact: MediaTrackConstraints = {...constraints, deviceId: {exact: deviceId}};
	try {
		return {track: await getUserMediaTrack(kind, exact), constraints: exact};
	} catch {
		const ideal: MediaTrackConstraints = {...constraints, deviceId: {ideal: deviceId}};
		return {track: await getUserMediaTrack(kind, ideal), constraints: ideal};
	}
}

async function createOwnAudioTrack(
	options: AudioCaptureOptions,
): Promise<FluxerVoiceLocalTrack<typeof Track.Kind.Audio>> {
	const {track: captured, constraints} = await captureUserMedia(
		'audio',
		audioConstraints(fillDefaults(options, AUDIO_CAPTURE_DEFAULTS)),
	);
	const track = localAudioTrack(captured, constraints, false);
	track.source = Track.Source.Microphone;
	if (options.processor !== undefined) {
		try {
			await track.setProcessor(options.processor);
		} catch (error) {
			track.stop();
			throw error;
		}
	}
	return track;
}

async function createOwnVideoTrack(
	options: VideoCaptureOptions,
): Promise<FluxerVoiceLocalTrack<typeof Track.Kind.Video>> {
	const {track: captured, constraints} = await captureUserMedia(
		'video',
		videoConstraints(fillDefaults(options, VIDEO_CAPTURE_DEFAULTS)),
	);
	const track = localVideoTrack(captured, constraints, false);
	track.source = Track.Source.Camera;
	if (options.processor !== undefined) {
		try {
			await track.setProcessor(options.processor);
		} catch (error) {
			track.stop();
			throw error;
		}
	}
	return track;
}

export async function createFluxerVoiceLocalTracks(
	options: CreateLocalTracksOptions = {},
): Promise<Array<FluxerVoiceLocalTrack>> {
	const tracks: Array<FluxerVoiceLocalTrack> = [];
	try {
		if (options.audio) tracks.push(await createOwnAudioTrack(options.audio === true ? {} : options.audio));
		if (options.video) tracks.push(await createOwnVideoTrack(options.video === true ? {} : options.video));
	} catch (error) {
		for (const track of tracks) track.stop();
		throw error;
	}
	return tracks;
}

function displayMediaOptions(options: ScreenShareCaptureOptions): DisplayMediaStreamOptions {
	const resolution = options.resolution ?? SCREEN_SHARE_DEFAULT_RESOLUTION;
	let video: MediaTrackConstraints | boolean = options.video ?? true;
	if (resolution.width > 0 && resolution.height > 0) {
		video = {
			...(typeof video === 'boolean' ? {} : video),
			width: {ideal: resolution.width},
			height: {ideal: resolution.height},
			frameRate: resolution.frameRate,
		};
	}
	let audio: DisplayMediaStreamOptions['audio'] = options.audio ?? false;
	if (audio && (options.restrictOwnAudio === true || options.suppressLocalAudioPlayback === true)) {
		audio = {
			...(typeof audio === 'object' ? audio : {}),
			...(options.restrictOwnAudio === true ? {restrictOwnAudio: true} : {}),
			...(options.suppressLocalAudioPlayback === true ? {suppressLocalAudioPlayback: true} : {}),
		} as MediaTrackConstraints;
	}
	return {
		audio,
		video,
		controller: options.controller,
		selfBrowserSurface: options.selfBrowserSurface,
		surfaceSwitching: options.surfaceSwitching,
		systemAudio: options.systemAudio,
		windowAudio: options.windowAudio,
		monitorTypeSurfaces: options.monitorTypeSurfaces,
		preferCurrentTab: options.preferCurrentTab,
	} as DisplayMediaStreamOptions;
}

export async function createFluxerVoiceScreenTracks(
	options: ScreenShareCaptureOptions = {},
): Promise<Array<FluxerVoiceLocalTrack>> {
	if (navigator.mediaDevices.getDisplayMedia === undefined) {
		throw new FluxerVoiceTrackError('getDisplayMedia is not supported');
	}
	const stream = await navigator.mediaDevices.getDisplayMedia(displayMediaOptions(options));
	options.onDisplayMediaStream?.(stream);
	const video = stream.getVideoTracks()[0];
	if (video === undefined) {
		for (const track of stream.getTracks()) track.stop();
		throw new FluxerVoiceTrackError('no video track found');
	}
	const screen = localVideoTrack(video, undefined, false);
	screen.source = Track.Source.ScreenShare;
	if (options.contentHint !== undefined) video.contentHint = options.contentHint;
	const tracks: Array<FluxerVoiceLocalTrack> = [screen];
	const audio = stream.getAudioTracks()[0];
	if (audio !== undefined) {
		const screenAudio = localAudioTrack(audio, undefined, false);
		screenAudio.source = Track.Source.ScreenShareAudio;
		tracks.push(screenAudio);
	}
	return tracks;
}

export const fluxerVoiceLocalTracks = Object.freeze<LocalTrackFactory>({
	owns: (track: LocalTrack) => track instanceof FluxerVoiceLocalTrack,
	createLocalAudioTrack: (options?: AudioCaptureOptions): Promise<LocalAudioTrack> =>
		createOwnAudioTrack(options ?? {}),
	createLocalVideoTrack: (options?: VideoCaptureOptions): Promise<LocalVideoTrack> =>
		createOwnVideoTrack(options ?? {}),
	localAudioTrack,
	localVideoTrack,
});
