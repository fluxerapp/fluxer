// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/voice/components/VoiceParticipantTile.module.css';
import {HourglassSimpleIcon} from '@phosphor-icons/react';

interface TileMediaIndicatorProps {
	label: string;
	'data-flx'?: string;
}

export function TileMediaIndicator({label, 'data-flx': dataFlx}: TileMediaIndicatorProps) {
	return (
		<div className={styles.mediaIndicator} role="status" data-flx={dataFlx}>
			<span className={styles.mediaIndicatorLabel} data-flx={`${dataFlx}.label`}>
				{label}
			</span>
			<HourglassSimpleIcon
				className={styles.mediaIndicatorGlyph}
				weight="bold"
				aria-hidden="true"
				data-flx="voice.voice-participant-tile.tile-media-indicator.media-indicator-glyph"
			/>
		</div>
	);
}
