// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthPageStyles.module.css';

export function ReadbackAddress({email, 'data-flx': dataFlx}: {readonly email: string; readonly 'data-flx': string}) {
	return (
		<bdi className={styles.emailReadbackAddress} data-flx={dataFlx}>
			{email}
		</bdi>
	);
}
