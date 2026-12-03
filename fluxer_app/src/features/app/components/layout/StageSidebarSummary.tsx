// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/StageSidebarSummary.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import StageChannels, {useStageCounts} from '@app/features/voice/state/StageChannels';
import {STAGE_AUDIENCE_COUNT_DESCRIPTOR} from '@app/features/voice/utils/StageMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {HeadphonesIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

export const StageSidebarListening = observer(function StageSidebarListening({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const instance = StageChannels.getInstance(channel.id);
	const listening = useStageCounts(channel.guildId, channel.id).listeners;
	if (!instance && listening === 0) return null;
	return (
		<div className={styles.listening} data-flx="app.stage-sidebar-summary.listening">
			<HeadphonesIcon
				className={styles.listeningIcon}
				weight="fill"
				aria-hidden={true}
				data-flx="app.stage-sidebar-summary.listening-icon"
			/>
			<span className={styles.listeningText} data-flx="app.stage-sidebar-summary.listening-text">
				{i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: listening})}
			</span>
		</div>
	);
});
