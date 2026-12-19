// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/dialogs/shared/SettingNote.module.css';
import {LockSimpleIcon, WarningIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';

interface SettingNoteProps extends Omit<React.HTMLAttributes<HTMLDivElement>, 'children'> {
	readonly tone: 'reason' | 'warning' | 'error' | 'plain';
	readonly children: React.ReactNode;
	readonly action?: React.ReactNode;
}

export function SettingNote({tone, children, action, className, ...rest}: SettingNoteProps) {
	return (
		<div
			className={clsx(styles.note, tone === 'error' && styles.error, className)}
			data-flx="app.setting-note.note"
			{...rest}
		>
			{tone === 'reason' && (
				<LockSimpleIcon weight="fill" className={styles.icon} aria-hidden={true} data-flx="app.setting-note.icon" />
			)}
			{tone === 'warning' && (
				<WarningIcon
					weight="fill"
					className={clsx(styles.icon, styles.warningIcon)}
					aria-hidden={true}
					data-flx="app.setting-note.icon--2"
				/>
			)}
			<span className={styles.text} data-flx="app.setting-note.text">
				{children}
			</span>
			{action != null && (
				<span className={styles.action} data-flx="app.setting-note.action">
					{action}
				</span>
			)}
		</div>
	);
}
