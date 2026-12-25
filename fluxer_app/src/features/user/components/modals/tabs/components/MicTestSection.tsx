// SPDX-License-Identifier: AGPL-3.0-or-later

import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {AudioLevelMeter} from '@app/features/user/components/modals/tabs/components/AudioLevelMeter';
import styles from '@app/features/user/components/modals/tabs/components/MicTestSection.module.css';
import {useLiveKitMicTest} from '@app/features/user/components/modals/tabs/hooks/useLiveKitMicTest';
import type {MicTestSettings} from '@app/features/user/components/modals/tabs/hooks/useMicTest';
import {useMicTest} from '@app/features/user/components/modals/tabs/hooks/useMicTest';
import {showsFluxerVoiceSettings} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PlayIcon, StopIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const START_MIC_TEST_DESCRIPTOR = msg({message: 'Start mic test'});
const STOP_MIC_TEST_DESCRIPTOR = msg({message: 'Stop mic test'});
const PLAY_BACK_MY_VOICE_DESCRIPTOR = msg({
	message: 'Play back my voice',
	comment: 'Switch label under the mic test. When off, the test only shows the level meter.',
});
const CALL_MIC_PAUSED_DESCRIPTOR = msg({
	message: 'Your call microphone is paused while the mic test runs.',
	comment: 'Status line under the mic test while the user is in a voice call. Others in the call cannot hear the test.',
});

interface MicTestSectionProps {
	settings: MicTestSettings;
}

interface MicTestBarProps {
	isTesting: boolean;
	isStarting: boolean;
	level: number;
	start: () => void;
	stop: () => void;
}

const MicTestBar = ({isTesting, isStarting, level, start, stop}: MicTestBarProps) => {
	const {i18n} = useLingui();
	return (
		<div className={styles.bar} data-active={isTesting ? 'true' : 'false'} data-flx="user.mic-test-section.bar">
			<div className={styles.meter} data-flx="user.mic-test-section.meter">
				<AudioLevelMeter level={isTesting ? level : 0} data-flx="user.mic-test-section.audio-level-meter" />
			</div>

			<Button
				variant={isTesting ? 'secondary' : 'primary'}
				className={styles.actionButton}
				onClick={isTesting ? stop : start}
				submitting={isStarting}
				square={true}
				icon={
					isTesting ? (
						<StopIcon size={remFromPx(16)} weight="fill" data-flx="user.mic-test-section.stop-icon" />
					) : (
						<PlayIcon size={remFromPx(16)} weight="fill" data-flx="user.mic-test-section.start-icon" />
					)
				}
				aria-label={i18n._(isTesting ? STOP_MIC_TEST_DESCRIPTOR : START_MIC_TEST_DESCRIPTOR)}
				data-flx="user.mic-test-section.action-button"
			/>
		</div>
	);
};

const LiveKitMicTestSection = observer(({settings}: MicTestSectionProps) => {
	const {isTesting, isStarting, level, start, stop} = useLiveKitMicTest(settings);
	return (
		<MicTestBar
			isTesting={isTesting}
			isStarting={isStarting}
			level={level}
			start={start}
			stop={stop}
			data-flx="user.mic-test-section.live-kit-mic-test-section.mic-test-bar"
		/>
	);
});

const FluxerVoiceMicTestSection = observer(({settings}: MicTestSectionProps) => {
	const {i18n} = useLingui();
	const {isTesting, isStarting, level, playback, setPlayback, callPaused, start, stop} = useMicTest(settings);
	return (
		<div className={styles.stack} data-flx="user.mic-test-section.stack">
			<MicTestBar
				isTesting={isTesting}
				isStarting={isStarting}
				level={level}
				start={start}
				stop={stop}
				data-flx="user.mic-test-section.fluxer-voice-mic-test-section.mic-test-bar"
			/>
			<Switch
				label={i18n._(PLAY_BACK_MY_VOICE_DESCRIPTOR)}
				value={playback}
				onChange={setPlayback}
				ariaLabel={i18n._(PLAY_BACK_MY_VOICE_DESCRIPTOR)}
				compact={true}
				data-flx="user.mic-test-section.playback-switch"
			/>
			{isTesting && callPaused && (
				<p className={styles.status} role="status" data-flx="user.mic-test-section.call-paused">
					{i18n._(CALL_MIC_PAUSED_DESCRIPTOR)}
				</p>
			)}
		</div>
	);
});

export const MicTestSection: React.FC<MicTestSectionProps> = observer(({settings}) => {
	if (!showsFluxerVoiceSettings()) {
		return <LiveKitMicTestSection settings={settings} data-flx="user.mic-test-section.live-kit-mic-test-section" />;
	}
	return (
		<FluxerVoiceMicTestSection settings={settings} data-flx="user.mic-test-section.fluxer-voice-mic-test-section" />
	);
});
