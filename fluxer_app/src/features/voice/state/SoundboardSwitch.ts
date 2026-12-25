// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';

export function isSoundboardEnabled(): boolean {
	return RuntimeConfig.getSnapshotOrNull()?.features.soundboard === true;
}
