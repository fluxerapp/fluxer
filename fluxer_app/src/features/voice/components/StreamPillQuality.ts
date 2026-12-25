// SPDX-License-Identifier: AGPL-3.0-or-later

import type {StreamInfoPillQuality} from '@app/features/voice/components/StreamInfoPill';
import type {StreamTrackInfo} from '@app/features/voice/components/useStreamTrackInfo';
import type {ScreenShareTarget} from '@app/features/voice/utils/ScreenShareOptions';

interface OwnScreenShareSendTarget {
	readonly encoding: boolean;
	readonly target: ScreenShareTarget | null;
}

export function selectStreamPillQuality(
	isOwnScreenShare: boolean,
	own: OwnScreenShareSendTarget,
	captured: StreamTrackInfo | null,
): StreamInfoPillQuality | null {
	if (!isOwnScreenShare) return captured;
	return own.encoding && own.target !== null ? {target: own.target} : null;
}
