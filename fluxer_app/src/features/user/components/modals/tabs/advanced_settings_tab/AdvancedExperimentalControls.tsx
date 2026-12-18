// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {
	desktopTabsSetting,
	didDesktopTabsFailToStart,
	getDesktopTabsBridge,
	getDesktopTabsMode,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {modal, push as pushModal} from '@app/features/ui/commands/ModalCommands';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import AdvancedSettings from '@app/features/user/state/AdvancedSettings';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

const ENABLE_UNREAD_BADGE_CUSTOMIZATION_DESCRIPTOR = msg({
	message: 'Enable unread badge customization',
	comment: 'Short label for the experimental advanced setting.',
});

export const UnreadBadgeCustomizationControl = observer(() => {
	const {i18n} = useLingui();
	return (
		<Switch
			ariaLabel={i18n._(ENABLE_UNREAD_BADGE_CUSTOMIZATION_DESCRIPTOR)}
			value={AdvancedSettings.unreadBadgeCustomizationEnabled}
			onChange={AdvancedSettings.setUnreadBadgeCustomizationEnabled}
			compact
			data-flx="user.advanced-settings-tab.switch.unread-badge-customization"
		/>
	);
});

const ENABLE_EXPRESSION_CLONE_SHORTCUTS_DESCRIPTOR = msg({
	message: 'Enable emoji and sticker cloning shortcuts',
	comment: 'Short label for the experimental advanced setting.',
});

export const ExpressionCloneShortcutsControl = observer(() => {
	const {i18n} = useLingui();
	return (
		<Switch
			ariaLabel={i18n._(ENABLE_EXPRESSION_CLONE_SHORTCUTS_DESCRIPTOR)}
			value={AdvancedSettings.expressionCloneShortcutsEnabled}
			onChange={AdvancedSettings.setExpressionCloneShortcutsEnabled}
			compact
			data-flx="user.advanced-settings-tab.switch.expression-clone-shortcuts"
		/>
	);
});

const HIDE_BLOCKED_MESSAGES_DESCRIPTOR = msg({
	message: 'Hide messages from blocked users',
	comment: 'Short label for the experimental advanced setting.',
});

export const HideBlockedMessagesControl = observer(() => {
	const {i18n} = useLingui();
	return (
		<Switch
			ariaLabel={i18n._(HIDE_BLOCKED_MESSAGES_DESCRIPTOR)}
			value={AdvancedSettings.hideBlockedMessages}
			onChange={AdvancedSettings.setHideBlockedMessages}
			compact
			data-flx="user.advanced-settings-tab.switch.hide-blocked-messages"
		/>
	);
});

const logger = new Logger('AdvancedExperimentalControls');

const DESKTOP_TABS_LABEL_DESCRIPTOR = msg({
	message: 'Tabs',
	comment: 'Short label for the experimental desktop tabs setting.',
});
const RESTART_FLUXER_TITLE_DESCRIPTOR = msg({
	message: 'Restart Fluxer?',
	comment: 'Title of the dialog shown before turning desktop tabs on or off.',
});
const RESTART_TO_TURN_TABS_ON_DESCRIPTOR = msg({
	message: 'Fluxer needs to restart to turn tabs on.',
	comment: 'Body of the restart dialog when turning desktop tabs on.',
});
const RESTART_TO_TURN_TABS_OFF_DESCRIPTOR = msg({
	message: 'Fluxer needs to restart to turn tabs off.',
	comment: 'Body of the restart dialog when turning desktop tabs off.',
});
const RESTART_TO_TURN_TABS_ON_WITH_CALL_DESCRIPTOR = msg({
	message: 'Fluxer needs to restart to turn tabs on. Your call will end.',
	comment: 'Body of the restart dialog when turning desktop tabs on while a call is active.',
});
const RESTART_TO_TURN_TABS_OFF_WITH_CALL_DESCRIPTOR = msg({
	message: 'Fluxer needs to restart to turn tabs off. Your call will end.',
	comment: 'Body of the restart dialog when turning desktop tabs off while a call is active.',
});
const RESTART_DESCRIPTOR = msg({
	message: 'Restart',
	comment: 'Button that restarts the desktop app to apply the tabs setting.',
});
const NOT_NOW_DESCRIPTOR = msg({
	message: 'Not now',
	comment: 'Button that closes the restart dialog without changing the tabs setting.',
});

const TABS_DID_NOT_START_DESCRIPTOR = msg({
	message: 'Tabs could not start this time. Fluxer will try again the next time it opens.',
	comment: 'Note under the desktop tabs setting when the setting is on but the app started as a single window.',
});

export const DesktopTabsStartNote = observer(({className}: {className: string}) => {
	const {i18n} = useLingui();
	if (!didDesktopTabsFailToStart() || !desktopTabsSetting.enabled) return null;
	return (
		<p className={className} data-flx="user.advanced-settings-tab.desktop-tabs.start-note">
			{i18n._(TABS_DID_NOT_START_DESCRIPTOR)}
		</p>
	);
});

async function storeDesktopTabs(enabled: boolean): Promise<boolean> {
	const bridge = getDesktopTabsBridge();
	if (bridge === null) return false;
	try {
		return await bridge.setEnabled(enabled);
	} finally {
		desktopTabsSetting.refresh();
	}
}

async function applyDesktopTabs(enabled: boolean): Promise<void> {
	if (!(await storeDesktopTabs(enabled))) return;
	await getElectronAPI()?.desktopAppRelaunch?.();
}

function restartBodyFor(next: boolean): MessageDescriptor {
	const inCall = VoiceRuntime.connected || VoiceRuntime.connecting || VoiceRuntime.channelId !== null;
	if (next) return inCall ? RESTART_TO_TURN_TABS_ON_WITH_CALL_DESCRIPTOR : RESTART_TO_TURN_TABS_ON_DESCRIPTOR;
	return inCall ? RESTART_TO_TURN_TABS_OFF_WITH_CALL_DESCRIPTOR : RESTART_TO_TURN_TABS_OFF_DESCRIPTOR;
}

function logTabsSettingFailure(error: unknown): void {
	logger.error('Failed to change the tabs setting', error);
}

export const DesktopTabsControl = observer(() => {
	const {i18n} = useLingui();
	const enabled = desktopTabsSetting.enabled;
	const handleChange = (next: boolean) => {
		if (next === enabled) return;
		if (getDesktopTabsMode().enabled) {
			void applyDesktopTabs(next).catch(logTabsSettingFailure);
			return;
		}
		if (!next && didDesktopTabsFailToStart()) {
			void storeDesktopTabs(false).catch(logTabsSettingFailure);
			return;
		}
		pushModal(
			modal(() => (
				<ConfirmModal
					title={i18n._(RESTART_FLUXER_TITLE_DESCRIPTOR)}
					description={i18n._(restartBodyFor(next))}
					primaryText={i18n._(RESTART_DESCRIPTOR)}
					secondaryText={i18n._(NOT_NOW_DESCRIPTOR)}
					onPrimary={() => applyDesktopTabs(next).catch(logTabsSettingFailure)}
					data-flx="user.advanced-settings-tab.desktop-tabs.restart-modal"
				/>
			)),
		);
	};
	return (
		<Switch
			ariaLabel={i18n._(DESKTOP_TABS_LABEL_DESCRIPTOR)}
			value={enabled}
			onChange={handleChange}
			compact
			data-flx="user.advanced-settings-tab.switch.desktop-tabs"
		/>
	);
});
