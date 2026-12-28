// SPDX-License-Identifier: AGPL-3.0-or-later

import {isMaster} from '@app/features/mods/quest/PrestigeRules';
import styles from '@app/features/mods/quest/Quest.module.css';
import {clsx} from 'clsx';

const TIER_COLORS = [
	'',
	'#b87f4f',
	'#b87f4f',
	'#a9b6c4',
	'#a9b6c4',
	'#e0b13c',
	'#e0b13c',
	'#4fc3b5',
	'#4fc3b5',
	'#b07cf0',
	'#b07cf0',
];

/** Your level, in a ring that shows how often you started over. */
export function PrestigeBadge({level, prestige, isBig = false}: {level: number; prestige: number; isBig?: boolean}) {
	return (
		<span
			className={clsx(styles.levelBadge, isBig && styles.bigBadge, isMaster(prestige) && styles.master)}
			style={prestige > 0 && !isMaster(prestige) ? {boxShadow: `0 0 0 0.1875rem ${TIER_COLORS[prestige]}`} : undefined}
			data-flx="mods.quest.prestige-badge.badge"
		>
			{level}
		</span>
	);
}
