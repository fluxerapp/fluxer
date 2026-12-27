// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthStep.module.css';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import clsx from 'clsx';
import type {ReactNode} from 'react';

export function QuietButton({
	children,
	disabled,
	inline = false,
	tone,
	onClick,
	'aria-expanded': ariaExpanded,
	'aria-controls': ariaControls,
	'aria-describedby': describedBy,
	'data-flx': dataFlx,
}: {
	children: ReactNode;
	disabled?: boolean;
	inline?: boolean;
	tone?: 'danger';
	onClick: () => void;
	'aria-expanded'?: boolean;
	'aria-controls'?: string;
	'aria-describedby'?: string;
	'data-flx': string;
}) {
	return (
		<FocusRing offset={-2} data-flx={`${dataFlx}.focus-ring`}>
			<button
				type="button"
				className={clsx(
					styles.textButton,
					inline && styles.textButtonInline,
					tone === 'danger' && styles.textButtonDanger,
				)}
				disabled={disabled}
				onClick={onClick}
				aria-expanded={ariaExpanded}
				aria-controls={ariaControls}
				aria-describedby={describedBy}
				data-flx={dataFlx}
			>
				{children}
			</button>
		</FocusRing>
	);
}
