// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/StageSidebarSummary.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import StageChannels from '@app/features/voice/state/StageChannels';
import {STAGE_LISTENING_COUNT_DESCRIPTOR} from '@app/features/voice/utils/StageMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {HeadphonesIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

export const StageSidebarSummary = observer(function StageSidebarSummary({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const instance = StageChannels.getInstance(channel.id);
	const counts = StageChannels.getCounts(channel.id);
	if (!instance && counts.listenerCount === 0) return null;
	return (
		<div className={styles.container} data-flx="app.stage-sidebar-summary.container">
			{instance && (
				<span className={styles.topic} title={instance.topic} data-flx="app.stage-sidebar-summary.topic">
					{instance.topic}
				</span>
			)}
			{counts.listenerCount > 0 && (
				<span className={styles.listening} data-flx="app.stage-sidebar-summary.listening">
					<HeadphonesIcon
						className={styles.listeningIcon}
						weight="bold"
						aria-hidden={true}
						data-flx="app.stage-sidebar-summary.listening-icon"
					/>
					{i18n._(STAGE_LISTENING_COUNT_DESCRIPTOR, {count: counts.listenerCount})}
				</span>
			)}
		</div>
	);
});
