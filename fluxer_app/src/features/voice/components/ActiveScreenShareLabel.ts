// SPDX-License-Identifier: AGPL-3.0-or-later

import StreamerMode from '@app/features/streamer_mode/state/StreamerMode';
import ActiveScreenShareSource from '@app/features/voice/state/ActiveScreenShareSource';
import {
	type ScreenShareSourceLabel,
	selectScreenShareSourceLabel,
} from '@app/features/voice/utils/ScreenShareSourceLabel';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const STREAMING_SOURCE_NAME_DESCRIPTOR = msg({
	message: 'Streaming {sourceName}',
	comment:
		'Shown in the voice panel and the screen share tooltip while you share. {sourceName} is the shared window title or display name.',
});
const STREAMING_YOUR_SCREEN_DESCRIPTOR = msg({
	message: 'Streaming your screen',
	comment:
		'Shown in the voice panel and the screen share tooltip while you share a whole screen and its name is hidden.',
});
const STREAMING_A_WINDOW_DESCRIPTOR = msg({
	message: 'Streaming a window',
	comment: 'Shown in the voice panel and the screen share tooltip while you share one window and its title is hidden.',
});

export function readActiveScreenShareLabel(): ScreenShareSourceLabel | null {
	return selectScreenShareSourceLabel(
		{
			publishedSource: ActiveScreenShareSource.getPublishedSource(),
			sourceId: ActiveScreenShareSource.getSourceId(),
			portalSurface: ActiveScreenShareSource.getPortalSurface(),
			sourceName: ActiveScreenShareSource.getSourceName(),
		},
		StreamerMode.shouldHidePersonalInformation,
	);
}

export function formatActiveScreenShareLabel(i18n: I18n, label: ScreenShareSourceLabel | null): string | null {
	if (label === null) return null;
	switch (label.kind) {
		case 'name':
			return i18n._(STREAMING_SOURCE_NAME_DESCRIPTOR, {sourceName: `\u2068${label.name}\u2069`});
		case 'screen':
			return i18n._(STREAMING_YOUR_SCREEN_DESCRIPTOR);
		case 'window':
			return i18n._(STREAMING_A_WINDOW_DESCRIPTOR);
	}
}
