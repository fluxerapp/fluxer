// SPDX-License-Identifier: AGPL-3.0-or-later

import Keybind from '@app/features/input/state/InputKeybind';
import {isPushToTalkKeyMissing} from '@app/features/input/utils/PushToTalkHint';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {compareStructural} from 'mobx';

export function reactToPushToTalkModeChanges(onChange: () => void): () => void {
	return safeReaction(
		() => ({
			pushToTalk: Keybind.isPushToTalkEffective(),
			pushToMute: Keybind.isPushToMuteEffective(),
		}),
		() => onChange(),
		{equals: compareStructural},
	);
}

export function reactToMissingPushToTalkKey(onMissing: () => void): () => void {
	return safeReaction(
		() => isPushToTalkKeyMissing(),
		(missing) => {
			if (missing) onMissing();
		},
	);
}
