// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import type {NewTabTarget} from '@app/features/desktop_tabs/model/TabStripModel';
import {
	desktopTabsFeatures,
	desktopTabsSetting,
	didDesktopTabsFailToStart,
	getDesktopTabsBridge,
	getDesktopTabsMode,
	getDesktopTabsRefusal,
	isGlobalStripActive,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {globalTabList, sendGlobalTabCommand} from '@app/features/desktop_tabs/state/GlobalTabsClient';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {modal, push as pushModal} from '@app/features/ui/commands/ModalCommands';
import {Combobox, type ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import AdvancedSettings from '@app/features/user/state/AdvancedSettings';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {type DesktopTabsFeature, DesktopTabsRefusal} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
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

const MULTIPLE_ACCOUNTS_LABEL_DESCRIPTOR = msg({
	message: 'Multiple accounts',
	comment: 'Short label for the experimental desktop setting that keeps several accounts signed in at once.',
});
const RESTART_FLUXER_TITLE_DESCRIPTOR = msg({
	message: 'Restart Fluxer?',
	comment: 'Title of the dialog shown before turning desktop tabs on or off.',
});
const RESTART_TO_APPLY_DESCRIPTOR = msg({
	message: 'Fluxer needs to restart to apply this change.',
	comment: 'Body of the restart dialog shown before turning multiple accounts on or off on desktop.',
});
const RESTART_TO_APPLY_WITH_CALL_DESCRIPTOR = msg({
	message: 'Fluxer needs to restart to apply this change. Your call will end.',
	comment:
		'Body of the restart dialog shown before turning multiple accounts on or off on desktop while a call is active.',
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
	message: 'Multiple accounts could not start this time. Fluxer will try again the next time it opens.',
	comment: 'Note under the multiple accounts setting when the setting is on but the app started with a single account.',
});
const TABS_STORE_UNAVAILABLE_DESCRIPTOR = msg({
	message: 'Multiple accounts could not start because Fluxer could not open its storage on this device.',
	comment:
		'Note under the multiple accounts setting when it did not start because the local app storage could not be opened.',
});
const TABS_IMPORT_PENDING_DESCRIPTOR = msg({
	message:
		"Multiple accounts could not start because your accounts have not finished moving into Fluxer's storage on this device.",
	comment:
		'Note under the multiple accounts setting when it did not start because the accounts are not yet in the local app storage.',
});
const TABS_HARVEST_PENDING_DESCRIPTOR = msg({
	message:
		'Multiple accounts could not start because settings from an older version of Fluxer are still waiting to be restored.',
	comment:
		'Note under the multiple accounts setting when it did not start because data from an older app version is still being restored.',
});
const TABS_RENDERER_UNSUPPORTED_DESCRIPTOR = msg({
	message:
		'Multiple accounts could not start because this version of Fluxer does not support them yet. Update Fluxer and try again.',
	comment:
		'Note under the multiple accounts setting when it did not start because the installed app version does not support it.',
});

function tabsStartNoteFor(refusal: DesktopTabsRefusal | null): MessageDescriptor {
	switch (refusal) {
		case DesktopTabsRefusal.STORE_UNAVAILABLE:
			return TABS_STORE_UNAVAILABLE_DESCRIPTOR;
		case DesktopTabsRefusal.IMPORT_PENDING:
			return TABS_IMPORT_PENDING_DESCRIPTOR;
		case DesktopTabsRefusal.HARVEST_PENDING:
			return TABS_HARVEST_PENDING_DESCRIPTOR;
		case DesktopTabsRefusal.RENDERER_UNSUPPORTED:
			return TABS_RENDERER_UNSUPPORTED_DESCRIPTOR;
		default:
			return TABS_DID_NOT_START_DESCRIPTOR;
	}
}

export const DesktopTabsStartNote = observer(({className}: {className: string}) => {
	const {i18n} = useLingui();
	if (!didDesktopTabsFailToStart() || !desktopTabsSetting.enabled) return null;
	return (
		<p className={className} data-flx="user.advanced-settings-tab.desktop-tabs.start-note">
			{i18n._(tabsStartNoteFor(getDesktopTabsRefusal()))}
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

function restartBody(): MessageDescriptor {
	const inCall = VoiceRuntime.connected || VoiceRuntime.connecting || VoiceRuntime.channelId !== null;
	return inCall ? RESTART_TO_APPLY_WITH_CALL_DESCRIPTOR : RESTART_TO_APPLY_DESCRIPTOR;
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
					description={i18n._(restartBody())}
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
			ariaLabel={i18n._(MULTIPLE_ACCOUNTS_LABEL_DESCRIPTOR)}
			value={enabled}
			onChange={handleChange}
			compact
			data-flx="user.advanced-settings-tab.switch.desktop-tabs"
		/>
	);
});

function logTabsFeatureFailure(error: unknown): void {
	logger.error('Failed to change a tabs feature setting', error);
}

export const DesktopTabsFeatureControl = observer(({feature, label}: {feature: DesktopTabsFeature; label: string}) => (
	<Switch
		ariaLabel={label}
		value={desktopTabsFeatures[feature] === true}
		onChange={(next) => void desktopTabsFeatures.set(feature, next).catch(logTabsFeatureFailure)}
		compact
		data-flx="user.advanced-settings-tab.switch.desktop-tabs-feature"
	/>
));

const NEW_TABS_OPEN_DESCRIPTOR = msg({
	message: 'New tabs open',
	comment: 'Accessible name of the menu that chooses what a new desktop tab shows when it opens.',
});
const QUICK_SWITCHER_DESCRIPTOR = msg({
	message: 'Quick switcher',
	comment: 'Option for what a new desktop tab opens: the quick switcher to search for a place.',
});
const FRIENDS_DESCRIPTOR = msg({
	message: 'Friends',
	comment: 'Option for what a new desktop tab opens: the friends list.',
});
const COPY_OF_CURRENT_TAB_DESCRIPTOR = msg({
	message: 'Copy of the current tab',
	comment: 'Option for what a new desktop tab opens: the same place as the current tab, with its history.',
});

export const NewTabTargetControl = observer(() => {
	const {i18n} = useLingui();
	const options: ReadonlyArray<ComboboxOption<NewTabTarget>> = [
		{value: 'quick_switcher', label: i18n._(QUICK_SWITCHER_DESCRIPTOR)},
		{value: 'home', label: i18n._(FRIENDS_DESCRIPTOR)},
		{value: 'duplicate', label: i18n._(COPY_OF_CURRENT_TAB_DESCRIPTOR)},
	];
	const global = isGlobalStripActive();
	return (
		<Combobox<NewTabTarget>
			value={global ? globalTabList.newTabTarget : LocationTabs.newTabTarget}
			options={options}
			onChange={(target) => {
				if (global) sendGlobalTabCommand({name: 'tabs_new_tab_target', target});
				else LocationTabs.setNewTabTarget(target);
			}}
			density="compact"
			isSearchable={false}
			aria-label={i18n._(NEW_TABS_OPEN_DESCRIPTOR)}
			data-flx="user.advanced-settings-tab.select.new-tab-target"
		/>
	);
});

type AccountBarIcons = 'avatars' | 'instances';

const ACCOUNT_BAR_SHOWS_DESCRIPTOR = msg({
	message: 'Account bar shows',
	comment:
		'Accessible name of the menu that chooses whether the desktop account bar shows profile pictures or instance icons.',
});
const PROFILE_PICTURES_DESCRIPTOR = msg({
	message: 'Profile pictures',
	comment: 'Option for what the desktop account bar shows for each account: the profile picture of the account.',
});
const INSTANCE_ICONS_DESCRIPTOR = msg({
	message: 'Instance icons',
	comment:
		'Option for what the desktop account bar shows for each account: the icon of the instance the account is on. "Instance" means a Fluxer server, such as fluxer.app or a self-hosted one.',
});

export const AccountBarIconsControl = observer(() => {
	const {i18n} = useLingui();
	const options: ReadonlyArray<ComboboxOption<AccountBarIcons>> = [
		{value: 'avatars', label: i18n._(PROFILE_PICTURES_DESCRIPTOR)},
		{value: 'instances', label: i18n._(INSTANCE_ICONS_DESCRIPTOR)},
	];
	return (
		<Combobox<AccountBarIcons>
			value={desktopTabsFeatures.railInstanceIcons === true ? 'instances' : 'avatars'}
			options={options}
			onChange={(next) =>
				void desktopTabsFeatures.set('railInstanceIcons', next === 'instances').catch(logTabsFeatureFailure)
			}
			density="compact"
			isSearchable={false}
			aria-label={i18n._(ACCOUNT_BAR_SHOWS_DESCRIPTOR)}
			data-flx="user.advanced-settings-tab.select.account-bar-icons"
		/>
	);
});
