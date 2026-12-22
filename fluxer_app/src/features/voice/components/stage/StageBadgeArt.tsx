// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/voice/components/stage/StageBadgeArt.module.css';
import {ArrowUpIcon, type Icon} from '@phosphor-icons/react';

export function StageBadgeArt({icon: BadgeIcon, arrowUp = false}: {icon: Icon; arrowUp?: boolean}) {
	return (
		<div className={styles.art} aria-hidden={true} data-flx="voice.stage.stage-badge-art.art">
			<span className={styles.badge} data-flx="voice.stage.stage-badge-art.badge">
				<span className={styles.glyph} data-flx="voice.stage.stage-badge-art.glyph">
					<BadgeIcon weight="fill" className={styles.badgeIcon} data-flx="voice.stage.stage-badge-art.icon" />
					{arrowUp && (
						<ArrowUpIcon weight="bold" className={styles.arrowIcon} data-flx="voice.stage.stage-badge-art.arrow-icon" />
					)}
				</span>
			</span>
		</div>
	);
}
