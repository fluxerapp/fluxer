// SPDX-License-Identifier: AGPL-3.0-or-later

import {MessageTypes} from '@fluxer/constants/src/ChannelConstants';

const STAGE_SYSTEM_MESSAGE_TYPES = new Set<number>([
	MessageTypes.STAGE_START,
	MessageTypes.STAGE_END,
	MessageTypes.STAGE_SPEAKER,
	MessageTypes.STAGE_RAISE_HAND,
	MessageTypes.STAGE_TOPIC,
]);

export function isQuietStageMessage(type: number, mentionEveryone: boolean | null | undefined): boolean {
	return STAGE_SYSTEM_MESSAGE_TYPES.has(type) && !mentionEveryone;
}
