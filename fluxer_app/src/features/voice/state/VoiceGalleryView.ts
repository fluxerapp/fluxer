// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

interface VoiceGalleryViewSnapshot {
	readonly onScreenVideo: ReadonlySet<string>;
	readonly focusedVideo: ReadonlySet<string>;
	readonly pageSize: number | null;
}

const EMPTY: ReadonlySet<string> = new Set();

function sameSet(left: ReadonlySet<string>, right: ReadonlySet<string>): boolean {
	if (left.size !== right.size) return false;
	for (const value of left) {
		if (!right.has(value)) return false;
	}
	return true;
}

class VoiceGalleryView {
	onScreenVideo: ReadonlySet<string> = EMPTY;
	focusedVideo: ReadonlySet<string> = EMPTY;
	pageSize: number | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	update(next: VoiceGalleryViewSnapshot): void {
		if (!sameSet(this.onScreenVideo, next.onScreenVideo)) this.onScreenVideo = new Set(next.onScreenVideo);
		if (!sameSet(this.focusedVideo, next.focusedVideo)) this.focusedVideo = new Set(next.focusedVideo);
		if (this.pageSize !== next.pageSize) this.pageSize = next.pageSize;
	}

	reset(): void {
		this.update({onScreenVideo: EMPTY, focusedVideo: EMPTY, pageSize: null});
	}
}

export default new VoiceGalleryView();
