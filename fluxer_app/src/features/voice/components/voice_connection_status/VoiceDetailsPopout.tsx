// SPDX-License-Identifier: AGPL-3.0-or-later

import {CLOSE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import {Scroller} from '@app/features/ui/components/Scroller';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tabs, tabElementId, tabPanelElementId} from '@app/features/ui/tabs/Tabs';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {writeVoiceDiagnosticsToClipboard} from '@app/features/voice/commands/VoiceDiagnosticsCommands';
import {withVoiceRoomScope} from '@app/features/voice/components/VoiceRoomScope';
import {VoiceConnectionTab} from '@app/features/voice/components/voice_connection_status/VoiceConnectionTab';
import styles from '@app/features/voice/components/voice_connection_status/VoiceDetailsPopout.module.css';
import {VoiceDirectControls} from '@app/features/voice/components/voice_connection_status/VoiceDirectControls';
import {VoicePrivacySection} from '@app/features/voice/components/voice_connection_status/VoicePrivacySection';
import {
	QUALITY_TAB_DESCRIPTOR,
	VoiceQualityTab,
} from '@app/features/voice/components/voice_connection_status/VoiceQualityTab';
import {PRIVACY_DESCRIPTOR} from '@app/features/voice/e2ee/DAVEVerificationMessages';
import {
	activeFluxerVoiceQualityLimits,
	fluxerVoicePrivacy,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import VoiceCallRegions from '@app/features/voice/state/VoiceCallRegions';
import {collectVoiceCallDiagnostics} from '@app/features/voice/utils/VoiceCallDiagnostics';
import type {ParticipantKey} from '@fluxer/voice_client';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useEffect, useId, useState} from 'react';

const logger = new Logger('VoiceDetailsPopout');

const VOICE_CONNECTION_DESCRIPTOR = msg({
	message: 'Voice connection',
	comment: 'Title of the voice connection details popout in calls that have no privacy tab.',
});
const CONNECTION_TAB_DESCRIPTOR = msg({
	message: 'Connection',
	comment: 'Tab in the voice connection details popout. Shows ping, packet loss and region for the current call.',
});
const VOICE_DETAILS_TABS_DESCRIPTOR = msg({
	message: 'Voice connection details',
	comment: 'Accessible name of the tab list at the top of the voice connection details popout.',
});

type VoiceDetailsTab = 'connection' | 'privacy' | 'quality';

async function copyDiagnostics(): Promise<void> {
	try {
		await writeVoiceDiagnosticsToClipboard();
	} catch (error) {
		logger.warn('Failed to copy voice diagnostics', error);
		throw error;
	}
}

interface VoiceDetailsPopoutProps {
	onClose?: () => void;
	hideHeader?: boolean;
	openOnPrivacy?: boolean;
	focusStream?: ParticipantKey | null;
}

const VoiceDetailsPopoutUnscoped = observer((props: VoiceDetailsPopoutProps) => {
	const {onClose, hideHeader = false, openOnPrivacy = false, focusStream = null} = props;
	const {i18n} = useLingui();
	const idPrefix = useId();
	useMediaEngineVersion();
	const privacy = fluxerVoicePrivacy(VoiceRuntime.room);
	const [selectedTab, setSelectedTab] = useState<VoiceDetailsTab>(openOnPrivacy ? 'privacy' : 'connection');
	const quality = activeFluxerVoiceQualityLimits();
	const call = collectVoiceCallDiagnostics();
	const tab: VoiceDetailsTab =
		(selectedTab === 'privacy' && privacy === null) || (selectedTab === 'quality' && quality === null)
			? 'connection'
			: selectedTab;
	const tabbed = privacy !== null || quality !== null;
	const channelId = call.channelId;
	useEffect(() => {
		if (channelId !== null) {
			VoiceCallRegions.prefetch(channelId);
		}
	}, [channelId]);
	const handleClose = () => {
		if (onClose) {
			onClose();
			return;
		}
		PopoutCommands.close();
	};
	const showHeader = tabbed || !hideHeader;
	return (
		<div
			className={clsx(styles.popout, hideHeader && styles.sheet)}
			data-tab={tab}
			data-flx="voice.voice-details-popout.popout"
		>
			{showHeader && (
				<div className={styles.header} data-flx="voice.voice-details-popout.header">
					{tabbed ? (
						<div className={styles.tabs} data-flx="voice.voice-details-popout.tabs">
							<Tabs<VoiceDetailsTab>
								tabs={[
									{key: 'connection', label: i18n._(CONNECTION_TAB_DESCRIPTOR)},
									...(privacy === null ? [] : [{key: 'privacy' as const, label: i18n._(PRIVACY_DESCRIPTOR)}]),
									...(quality === null ? [] : [{key: 'quality' as const, label: i18n._(QUALITY_TAB_DESCRIPTOR)}]),
								]}
								activeTab={tab}
								onTabChange={setSelectedTab}
								idPrefix={idPrefix}
								ariaLabel={i18n._(VOICE_DETAILS_TABS_DESCRIPTOR)}
								className={styles.tabList}
								data-flx="voice.voice-details-popout.tab-list"
							/>
						</div>
					) : (
						<span className={styles.title} data-flx="voice.voice-details-popout.title">
							{i18n._(VOICE_CONNECTION_DESCRIPTOR)}
						</span>
					)}
					{!hideHeader && (
						<Tooltip text={i18n._(CLOSE_DESCRIPTOR)} data-flx="voice.voice-details-popout.close-tooltip">
							<FocusRing offset={-2} data-flx="voice.voice-details-popout.focus-ring">
								<button
									type="button"
									className={styles.closeButton}
									onClick={handleClose}
									aria-label={i18n._(CLOSE_DESCRIPTOR)}
									data-flx="voice.voice-details-popout.close-button"
								>
									<XIcon weight="bold" className={styles.closeIcon} data-flx="voice.voice-details-popout.close-icon" />
								</button>
							</FocusRing>
						</Tooltip>
					)}
				</div>
			)}
			<Scroller
				key={tab}
				className={styles.panel}
				contentClassName={styles.panelContent}
				overflow="auto"
				{...(tabbed
					? {
							role: 'tabpanel',
							id: tabPanelElementId(idPrefix, tab),
							'aria-labelledby': tabElementId(idPrefix, tab),
						}
					: {})}
				data-flx={`voice.voice-details-popout.panel.${tab}`}
			>
				{tab === 'connection' && (
					<VoiceConnectionTab
						call={call}
						i18n={i18n}
						onCopyDiagnostics={copyDiagnostics}
						data-flx="voice.voice-details-popout.connection-tab"
					/>
				)}
				{tab === 'quality' && quality !== null && (
					<VoiceQualityTab limits={quality} i18n={i18n} data-flx="voice.voice-details-popout.quality-tab" />
				)}
				{tab === 'privacy' && privacy !== null && (
					<VoicePrivacySection
						privacy={privacy}
						focusStream={focusStream}
						data-flx="voice.voice-details-popout.voice-privacy-section"
					/>
				)}
				{tab === 'privacy' && <VoiceDirectControls data-flx="voice.voice-details-popout.voice-direct-controls" />}
			</Scroller>
		</div>
	);
});

export const VoiceDetailsPopout = withVoiceRoomScope(VoiceDetailsPopoutUnscoped);
