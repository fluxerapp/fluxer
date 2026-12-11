// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/favorites/components/FavoritesToast.module.css';

export const ToastWithAction = ({
	label,
	action,
	spokenLabel,
}: {
	label: string;
	action: string;
	spokenLabel?: string;
}) => (
	<span className={styles.body} data-flx="favorites.favorites-toast.toast-with-action.body">
		<span aria-hidden={spokenLabel !== undefined} data-flx="favorites.favorites-toast.toast-with-action.span">
			{label}
		</span>
		{spokenLabel !== undefined && (
			<span className={styles.srOnly} data-flx="favorites.favorites-toast.toast-with-action.spoken-label">
				{spokenLabel}
			</span>
		)}
		<span className={styles.action} data-flx="favorites.favorites-toast.toast-with-action.action">
			{action}
		</span>
	</span>
);
