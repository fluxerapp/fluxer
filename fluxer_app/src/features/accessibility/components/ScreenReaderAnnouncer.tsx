// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/accessibility/components/ScreenReaderAnnouncer.module.css';
import ScreenReaderAnnouncements from '@app/features/accessibility/state/ScreenReaderAnnouncements';
import {observer} from 'mobx-react-lite';

export const ScreenReaderAnnouncer = observer(() => (
	<span
		className={styles.srOnly}
		aria-live="polite"
		aria-atomic={true}
		data-flx="accessibility.screen-reader-announcer"
	>
		{ScreenReaderAnnouncements.message}
	</span>
));
