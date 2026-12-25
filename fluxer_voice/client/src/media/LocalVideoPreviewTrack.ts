// SPDX-License-Identifier: AGPL-3.0-or-later

interface MediaStreamVideoTrackGenerator extends MediaStreamTrack {
	readonly writable: WritableStream<VideoFrame>;
}

type MediaStreamVideoTrackGeneratorConstructor = new (init: {readonly kind: 'video'}) => MediaStreamVideoTrackGenerator;

export interface WorkerVideoTrackGenerator {
	readonly writable: WritableStream<VideoFrame>;
	readonly track: MediaStreamTrack;
}

type WorkerVideoTrackGeneratorConstructor = new () => WorkerVideoTrackGenerator;

export interface LocalVideoPreviewTrack {
	readonly capture: MediaStreamTrack;
	track: MediaStreamTrack | null;
	readonly writable: WritableStream<VideoFrame> | null;
	ready: boolean;
}

export function createLocalVideoPreviewTrack(capture: MediaStreamTrack): LocalVideoPreviewTrack {
	const Generator = (globalThis as {MediaStreamTrackGenerator?: MediaStreamVideoTrackGeneratorConstructor})
		.MediaStreamTrackGenerator;
	if (Generator == null) {
		return {capture, track: null, writable: null, ready: false};
	}
	const track = new Generator({kind: 'video'});
	return {capture, track, writable: track.writable, ready: false};
}

export function createWorkerVideoTrackGenerator(): WorkerVideoTrackGenerator | null {
	const Generator = (globalThis as {VideoTrackGenerator?: WorkerVideoTrackGeneratorConstructor}).VideoTrackGenerator;
	if (Generator == null) {
		return null;
	}
	try {
		return new Generator();
	} catch {
		return null;
	}
}
