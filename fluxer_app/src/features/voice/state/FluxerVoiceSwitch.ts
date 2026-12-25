// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';

export function isFluxerVoiceSwitchOn(): boolean {
	return RuntimeConfig.getSnapshotOrNull()?.features.fluxer_voice === true;
}
