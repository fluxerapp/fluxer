// SPDX-License-Identifier: AGPL-3.0-or-later

export class LocalVideoPreview {
	private writer: WritableStreamDefaultWriter<VideoFrame> | null;
	private inFlight: VideoFrame | null = null;
	private ready = false;

	constructor(
		writable: WritableStream<VideoFrame>,
		private readonly onReady: () => void,
		private readonly onUnready: () => void = () => {},
	) {
		this.writer = writable.getWriter();
	}

	offer(frame: VideoFrame): void {
		const writer = this.writer;
		if (writer == null || this.inFlight != null) {
			return;
		}
		const preview = frame.clone();
		this.inFlight = preview;
		writer.write(preview).then(
			() => this.written(writer, preview),
			() => this.failed(writer, preview),
		);
	}

	close(): void {
		const writer = this.writer;
		this.writer = null;
		if (writer != null) {
			writer.abort().catch(() => {});
		}
		this.release();
		if (!this.ready) {
			this.onUnready();
		}
	}

	private written(writer: WritableStreamDefaultWriter<VideoFrame>, preview: VideoFrame): void {
		this.settle(preview);
		if (this.writer === writer && !this.ready) {
			this.ready = true;
			this.onReady();
		}
	}

	private failed(writer: WritableStreamDefaultWriter<VideoFrame>, preview: VideoFrame): void {
		this.settle(preview);
		if (this.writer === writer) {
			this.writer = null;
			writer.abort().catch(() => {});
		}
	}

	private settle(preview: VideoFrame): void {
		preview.close();
		if (this.inFlight === preview) {
			this.inFlight = null;
		}
	}

	private release(): void {
		const preview = this.inFlight;
		this.inFlight = null;
		preview?.close();
	}
}
