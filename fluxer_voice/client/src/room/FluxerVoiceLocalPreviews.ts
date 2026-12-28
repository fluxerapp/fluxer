// SPDX-License-Identifier: AGPL-3.0-or-later

type FluxerVoiceLocalPreviewListener = (capture: MediaStreamTrack, preview: MediaStreamTrack | null) => void;

export class FluxerVoiceLocalPreviews {
	private readonly previews = new Map<MediaStreamTrack, MediaStreamTrack>();
	private readonly listeners = new Set<FluxerVoiceLocalPreviewListener>();

	set(capture: MediaStreamTrack, preview: MediaStreamTrack | null): void {
		if ((this.previews.get(capture) ?? null) === preview) {
			return;
		}
		if (preview === null) {
			this.previews.delete(capture);
		} else {
			this.previews.set(capture, preview);
		}
		for (const listener of [...this.listeners]) {
			listener(capture, preview);
		}
	}

	clear(): void {
		for (const capture of [...this.previews.keys()]) {
			this.set(capture, null);
		}
	}

	watch(listener: FluxerVoiceLocalPreviewListener): () => void {
		this.listeners.add(listener);
		for (const [capture, preview] of this.previews) {
			listener(capture, preview);
		}
		return () => {
			this.listeners.delete(listener);
		};
	}
}

function replaceVideoTrack(stream: MediaStream, shown: MediaStreamTrack, next: MediaStreamTrack): boolean {
	if (!stream.getVideoTracks().some((track) => track === shown)) {
		return false;
	}
	stream.removeTrack(shown);
	stream.addTrack(next);
	return true;
}

export function showLocalPreviews(previews: FluxerVoiceLocalPreviews, video: HTMLMediaElement): () => void {
	const shown = new Map<MediaStreamTrack, MediaStreamTrack>();
	const show = (capture: MediaStreamTrack, preview: MediaStreamTrack | null): void => {
		const stream = video.srcObject;
		const current = shown.get(capture);
		if (current !== undefined && current !== preview) {
			shown.delete(capture);
			if (stream instanceof MediaStream) {
				replaceVideoTrack(stream, current, capture);
			}
		}
		if (preview !== null && stream instanceof MediaStream && replaceVideoTrack(stream, capture, preview)) {
			shown.set(capture, preview);
		}
	};
	const unwatch = previews.watch(show);
	return () => {
		unwatch();
		for (const capture of [...shown.keys()]) {
			show(capture, null);
		}
	};
}
