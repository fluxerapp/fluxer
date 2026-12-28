// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/mods/quest/Quest.module.css';
import {clsx} from 'clsx';

export function Bar({label, value, max, className}: {label: string; value: number; max: number; className?: string}) {
	return (
		<div
			className={clsx(styles.bar, className)}
			role="progressbar"
			aria-label={label}
			aria-valuemin={0}
			aria-valuemax={max}
			aria-valuenow={value}
			data-flx="mods.quest.bar.bar"
		>
			<div
				className={styles.barFill}
				style={{inlineSize: `${max > 0 ? Math.min(100, (value / max) * 100) : 0}%`}}
				data-flx="mods.quest.bar.fill"
			/>
		</div>
	);
}
