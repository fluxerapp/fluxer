// SPDX-License-Identifier: AGPL-3.0-or-later

import {isSoundboardEnabled} from '@app/features/voice/state/SoundboardSwitch';

const SOUNDBOARD_PERK_IDS: ReadonlySet<string> = new Set(['global_sounds']);

export function soundboardPerkListed(id: string): boolean {
	return !SOUNDBOARD_PERK_IDS.has(id) || isSoundboardEnabled();
}
