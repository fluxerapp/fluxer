// SPDX-License-Identifier: AGPL-3.0-or-later

import {LIVE_VIDEOS_CHOICES, type LiveVideosChoice} from '@app/features/voice/state/VoiceSettings';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const LIVE_VIDEOS_DESCRIPTOR = msg({
	message: 'Live videos',
	comment:
		'Setting label in voice and video settings. Chooses how many videos from other people play at the same time in a call. The rest show their profile picture until they speak or are scrolled into view.',
});
export const LIVE_VIDEOS_DESCRIPTION_DESCRIPTOR = msg({
	message:
		'Auto plays as many videos as your device and connection handle well. Pick a lower number to save data and battery.',
	comment:
		'Help text under the Live videos setting in voice and video settings. Auto is the default choice of that setting.',
});
const LIVE_VIDEOS_AUTO_DESCRIPTOR = msg({
	message: 'Auto',
	comment:
		'Default choice of the Live videos setting: the app plays as many videos at once as the device and connection handle.',
});
const LIVE_VIDEOS_UP_TO_DESCRIPTOR = msg({
	message: '{count, plural, one {Up to # video} other {Up to # videos}}',
	comment:
		'Choice of the Live videos setting: at most this many videos from other people play at the same time in a call.',
});

interface LiveVideosOption {
	readonly value: LiveVideosChoice | null;
	readonly label: string;
}

export function liveVideosLabel(i18n: I18n, value: LiveVideosChoice | null): string {
	return value === null ? i18n._(LIVE_VIDEOS_AUTO_DESCRIPTOR) : i18n._(LIVE_VIDEOS_UP_TO_DESCRIPTOR, {count: value});
}

export function liveVideosOptions(i18n: I18n): ReadonlyArray<LiveVideosOption> {
	return [null, ...LIVE_VIDEOS_CHOICES].map((value) => ({value, label: liveVideosLabel(i18n, value)}));
}
