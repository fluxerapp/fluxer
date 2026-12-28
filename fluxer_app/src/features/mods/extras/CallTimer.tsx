// SPDX-License-Identifier: AGPL-3.0-or-later

import CallClock from '@app/features/mods/extras/CallClock';
import {formatElapsed} from '@app/features/mods/extras/ExtraRules';
import Extras from '@app/features/mods/extras/Extras';
import styles from '@app/features/mods/extras/Extras.module.css';
import {observer} from 'mobx-react-lite';
import {useEffect, useState} from 'react';

export const CallTimer = observer(function CallTimer() {
	const {joinedAt} = CallClock;
	const isShown = Extras.isOn('callTimer') && joinedAt !== null;
	const [now, setNow] = useState(Date.now);
	useEffect(() => {
		if (!isShown) return;
		setNow(Date.now());
		const timer = setInterval(() => setNow(Date.now()), 1000);
		return () => clearInterval(timer);
	}, [isShown]);
	if (!isShown) return null;
	return (
		<span className={styles.callTimer} data-flx="mods.extras.call-timer.time">
			{` ${formatElapsed(now - joinedAt)}`}
		</span>
	);
});
