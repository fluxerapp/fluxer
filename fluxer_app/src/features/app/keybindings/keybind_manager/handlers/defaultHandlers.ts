// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import Accessibility from '@app/features/accessibility/state/Accessibility';
import {isAtJumpSectionEdge, moveToAdjacentJumpSection} from '@app/features/accessibility/utils/JumpSections';
import {openContextMenuForFocusedElement} from '@app/features/accessibility/utils/KeyboardContextMenu';
import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {registerAccountKeybindHandlers} from '@app/features/app/keybindings/keybind_manager/handlers/accountHandlers';
import {registerDesktopTabsKeybindHandlers} from '@app/features/app/keybindings/keybind_manager/handlers/desktopTabsHandlers';
import type {HandlerHost} from '@app/features/app/keybindings/keybind_manager/handlers/types';
import {
	createOncePerCallNotice,
	createVoiceHoldPress,
	type VoiceHoldDeafenedBy,
} from '@app/features/app/keybindings/keybind_manager/handlers/VoiceHoldPress';
import {
	PUSH_TO_TALK_WHILE_DEAFENED_DESCRIPTION_DESCRIPTOR,
	PUSH_TO_TALK_WHILE_DEAFENED_TITLE_DESCRIPTOR,
	YOU_CAN_T_UNDEAFEN_YOURSELF_BECAUSE_A_MODERATOR_DEAFENED_DESCRIPTOR,
	YOU_CAN_T_UNMUTE_YOURSELF_BECAUSE_A_MODERATOR_DESCRIPTOR,
} from '@app/features/app/keybindings/keybind_manager/shared';
import type {HoldAction} from '@app/features/app/keybindings/utils/RuntimeKeybinds';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {requestChannelComposerAffordanceDismissal} from '@app/features/channel/components/ChannelComposerDismissal';
import {
	CallButtonBlocks,
	resolveCallButtonBlock,
} from '@app/features/channel/components/channel_header_components/CallButtonBlock';
import {CreateDMModal} from '@app/features/channel/components/modals/CreateDMModal';
import Channels from '@app/features/channel/state/Channels';
import {isGlobalStripActive, isLocationTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {sendGlobalTabCommand} from '@app/features/desktop_tabs/state/GlobalTabsClient';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import * as VoiceStateCommands from '@app/features/devtools/commands/VoiceStateCommands';
import Bookmarks from '@app/features/favorites/state/Bookmarks';
import {AddGuildModal} from '@app/features/guild/components/modals/AddGuildModal';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as InboxCommands from '@app/features/inbox/commands/InboxCommands';
import Inbox from '@app/features/inbox/state/Inbox';
import {KeyboardShortcutsCheatsheetModal} from '@app/features/input/components/modals/KeyboardShortcutsCheatsheetModal';
import Keybind, {type KeybindCommand} from '@app/features/input/state/InputKeybind';
import MessageEdit from '@app/features/messaging/state/MessageEdit';
import {focusChannelTextareaFromKeybind} from '@app/features/messaging/utils/ChannelTextareaFocusUtils';
import {openExternalUrlWithWarning} from '@app/features/messaging/utils/ExternalLinkUtils';
import {buildChannelLink} from '@app/features/messaging/utils/MessageLinkUtils';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import {focusEnclosingMessage} from '@app/features/messaging/utils/MessageNodeSelectors';
import LocationSplit from '@app/features/navigation/state/LocationSplit';
import Navigation from '@app/features/navigation/state/Navigation';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import MentionFeed from '@app/features/notification/state/MentionFeed';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import Permission from '@app/features/permissions/state/Permission';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import * as ReadStateCommands from '@app/features/read_state/commands/ReadStateCommands';
import ReadStates from '@app/features/read_state/state/ReadStates';
import QuickSwitcher from '@app/features/search/state/QuickSwitcher';
import * as ThemeSettingsCommands from '@app/features/theme_settings/commands/ThemeSettingsCommands';
import ActiveComposer from '@app/features/threads/state/ActiveComposer';
import {getUnreadThreadIds} from '@app/features/threads/utils/ThreadViewUtils';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {openUserSettingsModal} from '@app/features/user/commands/UserSettingsModalCommands';
import Users from '@app/features/user/state/Users';
import {openAccountGateFlow} from '@app/features/user/utils/AccountGatePresentation';
import {leaveVoiceChannelAsUser} from '@app/features/voice/commands/VoiceLeaveCommands';
import {openScreenSharePickerModal} from '@app/features/voice/components/modals/ScreenSharePickerModal';
import {openVoiceMessageComposerModal} from '@app/features/voice/components/VoiceMessageComposerModal';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {isEditableFocused} from '@app/features/voice/presentation/EditableFocus';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import * as CallUtils from '@app/features/voice/utils/CallUtils';
import {createPushToTalkCues} from '@app/features/voice/utils/PushToTalkCues';
import {resolveScreenShareKeybindStep} from '@app/features/voice/utils/ScreenShareKeybind';
import {
	VOICE_DEAFENED_BY_MODERATORS_DESCRIPTOR,
	VOICE_MUTED_BY_MODERATORS_DESCRIPTOR,
	VOICE_UNDEAFEN_SELF_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {canStreamInVoiceChannel} from '@app/features/voice/utils/VoicePermissionUtils';
import {isGuildVoiceLikeChannelType, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {JumpTypes} from '@fluxer/constants/src/JumpConstants';
import type {I18n, MessageDescriptor} from '@lingui/core';
import React from 'react';

function canOpenVoiceMessageComposerForChannel(channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	if (!channel) return false;
	if (channel.isPrivate()) return true;
	return Permission.can(Permissions.SEND_MESSAGES, channel) && Permission.can(Permissions.ATTACH_FILES, channel);
}

const KEYBOARD_SHORTCUTS_CHEATSHEET_MODAL_KEY = 'keyboard-shortcuts-cheatsheet';
const PUSH_TO_TALK_DEAFENED_MODAL_KEY = 'push-to-talk-deafened';

function showPushToTalkDeafenedModalIfNeeded(host: HandlerHost, i18n: I18n): void {
	const voiceState = VoiceRuntime.getVoiceState(VoiceRuntime.guildId);
	const isGuildDeafened = voiceState?.deaf ?? false;
	if (!isGuildDeafened && !LocalVoiceState.getSelfDeaf()) return;
	if (isGuildDeafened) {
		ModalCommands.pushWithKey(
			modal(() =>
				React.createElement(ConfirmModal, {
					title: i18n._(VOICE_DEAFENED_BY_MODERATORS_DESCRIPTOR),
					description: i18n._(YOU_CAN_T_UNDEAFEN_YOURSELF_BECAUSE_A_MODERATOR_DEAFENED_DESCRIPTOR),
				}),
			),
			PUSH_TO_TALK_DEAFENED_MODAL_KEY,
		);
		return;
	}
	ModalCommands.pushWithKey(
		modal(() =>
			React.createElement(ConfirmModal, {
				title: i18n._(PUSH_TO_TALK_WHILE_DEAFENED_TITLE_DESCRIPTOR),
				description: i18n._(PUSH_TO_TALK_WHILE_DEAFENED_DESCRIPTION_DESCRIPTOR),
				primaryText: i18n._(VOICE_UNDEAFEN_SELF_DESCRIPTOR),
				primaryVariant: 'primary',
				secondaryText: i18n._(CANCEL_DESCRIPTOR),
				onPrimary: () => {
					VoiceStateCommands.toggleSelfDeaf(null).catch((error) =>
						host.logger.error('push-to-talk undeafen failed', error),
					);
				},
				onSecondary: () => {},
			}),
		),
		PUSH_TO_TALK_DEAFENED_MODAL_KEY,
	);
}

function pressLiveKitVoiceHold(host: HandlerHost, i18n: I18n, action: HoldAction, sourceId: string): void {
	switch (action) {
		case 'voice_push_to_talk':
		case 'voice_push_to_talk_priority':
			if (!Keybind.isPushToTalkEffective()) return;
			showPushToTalkDeafenedModalIfNeeded(host, i18n);
			if (Keybind.pressHoldSource(action, sourceId)) {
				VoiceRuntime.engine?.applyPushToTalkHold(true);
			}
			return;
		case 'voice_push_to_mute':
			if (Keybind.isPushToTalkEffective()) return;
			if (Keybind.pressHoldSource(action, sourceId)) {
				VoiceRuntime.engine?.applyPushToMuteHold(true);
			}
			return;
		case 'voice_priority_vad':
			if (Keybind.isPushToTalkEffective()) return;
			Keybind.pressHoldSource(action, sourceId);
			return;
	}
}

function showModeratorVoiceModal(i18n: I18n, title: MessageDescriptor, description: MessageDescriptor): void {
	ModalCommands.push(
		modal(() =>
			React.createElement(ConfirmModal, {
				title: i18n._(title),
				description: i18n._(description),
			}),
		),
	);
}
function showPushToTalkDeafenedToast(i18n: I18n, by: VoiceHoldDeafenedBy): void {
	ToastCommands.createToast({
		type: 'info',
		children: i18n._(
			by === 'moderator'
				? YOU_CAN_T_UNDEAFEN_YOURSELF_BECAUSE_A_MODERATOR_DEAFENED_DESCRIPTOR
				: PUSH_TO_TALK_WHILE_DEAFENED_DESCRIPTION_DESCRIPTOR,
		),
	});
}

function voiceHoldDeafenedBy(): VoiceHoldDeafenedBy | null {
	if (VoiceRuntime.getVoiceState(VoiceRuntime.guildId)?.deaf === true) return 'moderator';
	if (LocalVoiceState.getSelfDeaf()) return 'self';
	return null;
}

export function registerDefaultKeybindHandlers(host: HandlerHost, i18n: I18n): void {
	host.register('nav_quick_switcher', ({type}) => {
		if (type !== 'press') return;
		if (QuickSwitcher.getIsOpen()) QuickSwitcher.hide();
		else QuickSwitcher.show();
	});
	host.register('system_toggle_shortcuts_overlay', ({type}) => {
		if (type !== 'press') return;
		if (ModalCommands.getTopModalKey() === KEYBOARD_SHORTCUTS_CHEATSHEET_MODAL_KEY) {
			ModalCommands.popWithKey(KEYBOARD_SHORTCUTS_CHEATSHEET_MODAL_KEY);
			return;
		}
		ModalCommands.pushWithKey(
			modal(() => React.createElement(KeyboardShortcutsCheatsheetModal)),
			KEYBOARD_SHORTCUTS_CHEATSHEET_MODAL_KEY,
		);
	});
	registerAccountKeybindHandlers(host, i18n);
	registerDesktopTabsKeybindHandlers(host);
	host.register('misc_help', ({type}) => {
		if (type !== 'press') return;
		const helpUrl = Routes.help();
		if (!helpUrl) return;
		openExternalUrlWithWarning(helpUrl);
	});
	host.register('misc_search', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('MESSAGE_SEARCH_OPEN');
	});
	host.register('system_toggle_downloads', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('DOWNLOADS_POPOUT_OPEN');
	});
	const noticeGuildMutedOncePerCall = createOncePerCallNotice(() => VoiceRuntime.connectionId);
	const noticeGuildDeafenedOncePerCall = createOncePerCallNotice(() => VoiceRuntime.connectionId);
	host.register('voice_toggle_mute', ({type}) => {
		if (type !== 'press') return;
		const connectedGuildId = VoiceRuntime.guildId;
		const voiceState = VoiceRuntime.getVoiceState(connectedGuildId);
		const isGuildMuted = voiceState?.mute ?? false;
		if (isGuildMuted) {
			if (!isFluxerVoiceSwitchOn()) {
				showModeratorVoiceModal(
					i18n,
					VOICE_MUTED_BY_MODERATORS_DESCRIPTOR,
					YOU_CAN_T_UNMUTE_YOURSELF_BECAUSE_A_MODERATOR_DESCRIPTOR,
				);
				return;
			}
			noticeGuildMutedOncePerCall(() =>
				ToastCommands.createToast({
					type: 'info',
					children: i18n._(YOU_CAN_T_UNMUTE_YOURSELF_BECAUSE_A_MODERATOR_DESCRIPTOR),
				}),
			);
			return;
		}
		VoiceStateCommands.toggleSelfMute(null, 'keybind').catch((error) =>
			host.logger.error('voice_toggle_mute keybind failed', error),
		);
	});
	host.register('voice_toggle_deafen', ({type}) => {
		if (type !== 'press') return;
		const connectedGuildId = VoiceRuntime.guildId;
		const voiceState = VoiceRuntime.getVoiceState(connectedGuildId);
		const isGuildDeafened = voiceState?.deaf ?? false;
		if (isGuildDeafened) {
			if (!isFluxerVoiceSwitchOn()) {
				showModeratorVoiceModal(
					i18n,
					VOICE_DEAFENED_BY_MODERATORS_DESCRIPTOR,
					YOU_CAN_T_UNDEAFEN_YOURSELF_BECAUSE_A_MODERATOR_DEAFENED_DESCRIPTOR,
				);
				return;
			}
			noticeGuildDeafenedOncePerCall(() =>
				ToastCommands.createToast({
					type: 'info',
					children: i18n._(YOU_CAN_T_UNDEAFEN_YOURSELF_BECAUSE_A_MODERATOR_DEAFENED_DESCRIPTOR),
				}),
			);
			return;
		}
		VoiceStateCommands.toggleSelfDeaf(null, 'keybind').catch((error) =>
			host.logger.error('voice_toggle_deafen keybind failed', error),
		);
	});
	host.register('voice_answer_call', ({type}) => {
		if (type !== 'press') return;
		const channelId = host.getIncomingCallChannelId();
		if (!channelId) return;
		host.acceptIncomingCall(channelId);
	});
	host.register('voice_decline_call', ({type}) => {
		if (type !== 'press') return;
		const channelId = host.getIncomingCallChannelId();
		if (!channelId) return;
		host.declineIncomingCall(channelId);
	});
	host.register('system_toggle_settings', ({type}) => {
		if (type !== 'press') return;
		openUserSettingsModal();
	});
	host.register('system_open_theme_studio_popout', ({type}) => {
		if (type !== 'press') return;
		ThemeSettingsCommands.toggleQuickCssEditorFocus();
	});
	host.register('system_toggle_custom_css', ({type}) => {
		if (type !== 'press') return;
		ThemeSettingsCommands.toggleCustomCss();
	});
	const pushToTalkCues = createPushToTalkCues({
		connectedConnectionId: () =>
			VoiceRuntime.connected && isFluxerVoiceCaptureActive() ? VoiceRuntime.connectionId : null,
		play: (cue) => SoundCommands.playSound(cue === 'activate' ? SoundType.PttActivate : SoundType.PttDeactivate),
	});
	Keybind.setPushToTalkResetListener(() => pushToTalkCues.reset());
	const applyPushToTalkHold = (held: boolean): Promise<void> | undefined => {
		const applied = VoiceRuntime.engine?.applyPushToTalkHold(held);
		if (held) pushToTalkCues.activated();
		else pushToTalkCues.released();
		return applied;
	};
	const pressVoiceHold = createVoiceHoldPress({
		inCall: () => VoiceRuntime.inCall,
		callConnectionId: () => VoiceRuntime.connectionId,
		isPushToTalkEffective: () => Keybind.isPushToTalkEffective(),
		deafenedBy: voiceHoldDeafenedBy,
		showDeafenedNotice: (by) => showPushToTalkDeafenedToast(i18n, by),
		pressHoldSource: (action, sourceId) => Keybind.pressHoldSource(action, sourceId),
		applyPushToTalkHold,
		applyPushToMuteHold: (held) => VoiceRuntime.engine?.applyPushToMuteHold(held),
	});
	const pressHold = (action: HoldAction, sourceId: string): void => {
		if (isFluxerVoiceSwitchOn()) pressVoiceHold(action, sourceId);
		else pressLiveKitVoiceHold(host, i18n, action, sourceId);
	};
	host.register('voice_push_to_talk', ({type, sourceId}) => {
		if (type === 'release') {
			Keybind.releaseHoldSource('voice_push_to_talk', sourceId, () => applyPushToTalkHold(false));
			return;
		}
		pressHold('voice_push_to_talk', sourceId);
	});
	host.register('voice_push_to_mute', ({type, sourceId}) => {
		if (type === 'release') {
			Keybind.releaseHoldSource('voice_push_to_mute', sourceId, () => VoiceRuntime.engine?.applyPushToMuteHold(false));
			return;
		}
		pressHold('voice_push_to_mute', sourceId);
	});
	host.register('voice_push_to_talk_priority', ({type, sourceId}) => {
		if (type === 'release') {
			Keybind.releaseHoldSource('voice_push_to_talk_priority', sourceId, () => applyPushToTalkHold(false));
			return;
		}
		pressHold('voice_push_to_talk_priority', sourceId);
	});
	host.register('voice_priority_vad', ({type, sourceId}) => {
		if (type === 'release') {
			Keybind.releaseHoldSource('voice_priority_vad', sourceId);
			return;
		}
		pressHold('voice_priority_vad', sourceId);
	});
	host.register('voice_toggle_vad', ({type}) => {
		if (type !== 'press') return;
		Keybind.toggleTransmitMode();
	});
	host.register('voice_toggle_camera', ({type}) => {
		if (type !== 'press') return;
		void VoiceRuntime.engine
			?.toggleCameraFromKeybind()
			.catch((error) => host.logger.error('voice_toggle_camera keybind failed', error));
	});
	host.register('voice_toggle_screen_share', ({type}) => {
		if (type !== 'press' || !isFluxerVoiceSwitchOn()) return;
		const step = resolveScreenShareKeybindStep({
			connected: VoiceRuntime.connected,
			sharing: LocalVoiceState.getSelfStream(),
			canStream: canStreamInVoiceChannel(
				VoiceRuntime.guildId,
				VoiceRuntime.channelId,
				VoiceRuntime.getCurrentUserVoiceState(),
			),
		});
		if (step === 'stop') {
			void VoiceRuntime.engine
				?.setScreenShareEnabled(false)
				.catch((error) => host.logger.error('voice_toggle_screen_share keybind failed', error));
			return;
		}
		if (step !== 'open-picker') return;
		if (isFluxerVoiceCaptureActive()) getElectronAPI()?.windowShow?.();
		void openScreenSharePickerModal().catch((error) =>
			host.logger.error('voice_toggle_screen_share keybind failed', error),
		);
	});
	host.register('voice_switch_channel', ({type}) => {
		if (type !== 'press') return;
		const channelId = host.currentChannelId;
		if (!channelId) return;
		const channel = Channels.getChannel(channelId);
		if (!channel) return;
		if (!isGuildVoiceLikeChannelType(channel.type)) {
			return;
		}
		void VoiceRuntime.joinVoiceChannel(channel.guildId ?? null, channel.id, {
			navigate: !isEditableFocused(),
		}).catch((error) => host.logger.error('voice_switch_channel keybind failed', error));
	});
	host.register('voice_disconnect', ({type}) => {
		if (type !== 'press') return;
		leaveVoiceChannelAsUser({revealWindow: true});
	});
	host.register('voice_toggle_soundboard', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('SOUNDBOARD_TOGGLE');
	});
	host.register('voice_toggle_compact_call_view', ({type}) => {
		if (type !== 'press') return;
		const channelId = host.currentChannelId;
		if (!channelId) return;
		ComponentBus.dispatch('COMPACT_VOICE_CALL_EXPANSION_TOGGLE', {channelId});
	});
	host.register('chat_copy_channel_link', ({type}) => {
		if (type !== 'press') return;
		const channelId = host.currentChannelId;
		if (!channelId) return;
		const channel = Channels.getChannel(channelId);
		if (!channel) return;
		const link = buildChannelLink({guildId: channel.guildId, channelId: channel.id});
		TextCopyCommands.copy(i18n, link);
	});
	host.register('message_focus_textarea', ({type}) => {
		if (type !== 'press') return;
		if (focusEnclosingMessage()) return;
		const channelId = host.currentChannelId;
		if (!channelId) return;
		ComponentBus.dispatch('FOCUS_TEXTAREA', {channelId});
	});
	host.register('chat_scroll_up', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('SCROLL_PAGE_UP');
	});
	host.register('chat_scroll_down', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('SCROLL_PAGE_DOWN');
	});
	host.register('chat_jump_oldest_unread', ({type}) => {
		if (type !== 'press') return;
		const channelId = LocationSplit.focusedChannelId;
		if (!channelId) return;
		const targetId = ReadStates.getOldestUnreadJumpTargetId(channelId);
		if (!targetId) return;
		goToMessage(channelId, targetId, {jumpType: JumpTypes.ANIMATED});
	});
	host.register('chat_mark_channel_read', ({type}) => {
		if (type !== 'press') return;
		const channelId = LocationSplit.focusedChannelId;
		if (!channelId) return;
		if (requestChannelComposerAffordanceDismissal(channelId)) return;
		if (ReadStates.hasUnread(channelId)) {
			ComponentBus.dispatch('ESCAPE_PRESSED', {channelId});
		}
	});
	host.register('chat_mark_guild_read', ({type}) => {
		if (type !== 'press') return;
		const guildId = host.currentGuildId;
		if (!guildId) return;
		const channels = Channels.getGuildChannels(guildId);
		const channelIds = channels.filter((channel) => ReadStates.hasUnread(channel.id)).map((channel) => channel.id);
		channelIds.push(...getUnreadThreadIds(guildId));
		if (channelIds.length > 0) {
			void ReadStateCommands.bulkAckChannels(channelIds);
		}
	});
	host.register('chat_mark_all_inbox_read', ({type}) => {
		if (type !== 'press') return;
		InboxCommands.markAllInboxChannelsAsRead(i18n);
	});
	host.register('chat_mark_inbox_read', ({type}) => {
		if (type !== 'press') return;
		const inboxTab = Inbox.selectedTab;
		if (inboxTab === 'unreadChannels') {
			const unreadChannelId = ReadStates.getChannelIds().find((channelId) => ReadStates.isUnreadOrMentioned(channelId));
			if (unreadChannelId) {
				ReadStateCommands.ack(unreadChannelId, true, true);
			}
		} else if (inboxTab === 'bookmarks') {
			const unreadBookmark = Bookmarks.visible.find((item) => ReadStates.hasUnread(item.source.channel_id));
			if (unreadBookmark) {
				ReadStateCommands.ack(unreadBookmark.source.channel_id, true, true);
			}
		} else {
			const mentions = MentionFeed.recentMentions;
			const unreadMention = mentions.find((message) => {
				return ReadStates.hasUnread(message.channelId);
			});
			if (unreadMention) {
				ReadStateCommands.ack(unreadMention.channelId, true, true);
			}
		}
	});
	host.register('nav_history_back', ({type}) => {
		if (type !== 'press') return;
		if (isGlobalStripActive()) {
			sendGlobalTabCommand({name: 'tabs_back'});
			return;
		}
		if (isLocationTabsActive()) {
			LocationTabs.goBack();
			return;
		}
		if (SelectedChannel.navigateViewedChannelHistory(-1)) return;
		const history = RouterUtils.getHistory();
		if (history?.canGo(-1)) history.go(-1);
	});
	host.register('nav_history_forward', ({type}) => {
		if (type !== 'press') return;
		if (isGlobalStripActive()) {
			sendGlobalTabCommand({name: 'tabs_forward'});
			return;
		}
		if (isLocationTabsActive()) {
			LocationTabs.goForward();
			return;
		}
		if (SelectedChannel.navigateViewedChannelHistory(1)) return;
		const history = RouterUtils.getHistory();
		if (history?.canGo(1)) history.go(1);
	});
	host.register('nav_current_call', ({type}) => {
		if (type !== 'press') return;
		const channelId = VoiceRuntime.channelId;
		const guildId = VoiceRuntime.guildId;
		if (!channelId) return;
		host.navigateToChannel(guildId, channelId);
	});
	host.register('nav_toggle_last_guild_dms', ({type}) => {
		if (type !== 'press') return;
		if (host.currentGuildId) {
			host.navigateToDirectMessages();
			return;
		}
		host.navigateToLastCommunityChannel();
	});
	host.register('nav_guild_tab_next', ({type}) => {
		if (type !== 'press') return;
		host.cycleGuildLikeSlot(1);
	});
	host.register('nav_guild_tab_prev', ({type}) => {
		if (type !== 'press') return;
		host.cycleGuildLikeSlot(-1);
	});
	const guildSlotActions: Array<[KeybindCommand, number]> = [
		['nav_guild_slot_1', 0],
		['nav_guild_slot_2', 1],
		['nav_guild_slot_3', 2],
		['nav_guild_slot_4', 3],
		['nav_guild_slot_5', 4],
		['nav_guild_slot_6', 5],
		['nav_guild_slot_7', 6],
		['nav_guild_slot_8', 7],
		['nav_guild_slot_9', 8],
	];
	for (const [action, slotIndex] of guildSlotActions) {
		host.register(action, ({type}) => {
			if (type !== 'press') return;
			host.navigateToGuildLikeSlot(slotIndex);
		});
	}
	host.register('nav_channel_next', ({type}) => {
		if (type !== 'press') return;
		host.cycleChannelInCurrentContext(1);
	});
	host.register('nav_channel_prev', ({type}) => {
		if (type !== 'press') return;
		host.cycleChannelInCurrentContext(-1);
	});
	const moveSection = (direction: 1 | -1) => {
		if (isGlobalStripActive() && isAtJumpSectionEdge(direction)) sendGlobalTabCommand({name: 'tabs_focus_strip'});
		else moveToAdjacentJumpSection(direction);
	};
	host.register('nav_section_next', ({type}) => {
		if (type === 'press') moveSection(1);
	});
	host.register('nav_section_prev', ({type}) => {
		if (type === 'press') moveSection(-1);
	});
	host.register('misc_open_context_menu', ({type}) => {
		if (type !== 'press') return;
		openContextMenuForFocusedElement();
	});
	host.register('nav_guild_next', ({type}) => {
		if (type !== 'press') return;
		host.cycleGuildLikeSlot(1);
	});
	host.register('nav_guild_prev', ({type}) => {
		if (type !== 'press') return;
		host.cycleGuildLikeSlot(-1);
	});
	host.register('nav_unread_next', ({type}) => {
		if (type !== 'press') return;
		host.cycleFilteredChannelInCurrentContext((c) => ReadStates.hasUnread(c.id), 1);
	});
	host.register('nav_unread_prev', ({type}) => {
		if (type !== 'press') return;
		host.cycleFilteredChannelInCurrentContext((c) => ReadStates.hasUnread(c.id), -1);
	});
	host.register('nav_mention_next', ({type}) => {
		if (type !== 'press') return;
		host.cycleFilteredChannelInCurrentContext((c) => ReadStates.getMentionCount(c.id) > 0, 1);
	});
	host.register('nav_mention_prev', ({type}) => {
		if (type !== 'press') return;
		host.cycleFilteredChannelInCurrentContext((c) => ReadStates.getMentionCount(c.id) > 0, -1);
	});
	host.register('voice_start_dm_call', ({type, shiftKey}) => {
		if (type !== 'press') return;
		const channelId = host.currentChannelId;
		if (!channelId) return;
		const channel = Channels.getChannel(channelId);
		if (!channel || channel.guildId) return;
		const callBlock = resolveCallButtonBlock(channel, Users.getCurrentUser());
		if (callBlock.block === CallButtonBlocks.SYSTEM_DM) return;
		if (callBlock.block === CallButtonBlocks.ACCOUNT) {
			openAccountGateFlow(i18n, callBlock.gate);
			return;
		}
		const silent = Boolean(shiftKey) && !Keybind.getByAction('voice_start_dm_call').combo.shift;
		void CallUtils.requestStartCall(
			i18n,
			channelId,
			CallUtils.getCallStartRequestOptions({shiftKey: silent, timeStamp: performance.now()}, {kind: 'voice'}),
		);
	});
	host.register('chat_toggle_pins', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('CHANNEL_PINS_OPEN', {channelId: host.currentChannelId});
	});
	host.register('chat_toggle_inbox', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('INBOX_OPEN');
	});
	host.register('chat_toggle_member_list', ({type}) => {
		if (type !== 'press') return;
		ComponentBus.dispatch('CHANNEL_MEMBER_LIST_TOGGLE');
	});
	host.register('chat_toggle_emoji', ({type}) => {
		if (type !== 'press' || !host.currentChannelId) return;
		const channelId = ActiveComposer.resolve(host.currentChannelId);
		const editingMessageId = MessageEdit.getEditingMessageId(channelId);
		if (editingMessageId) {
			ComponentBus.dispatch('EDITING_EXPRESSION_PICKER_TAB_TOGGLE', {
				channelId,
				messageId: editingMessageId,
				tab: 'emojis',
			});
			return;
		}
		ComponentBus.dispatch('EXPRESSION_PICKER_TAB_TOGGLE', {channelId, tab: 'emojis'});
	});
	host.register('chat_toggle_gif', ({type}) => {
		if (type !== 'press' || !host.currentChannelId) return;
		const channelId = ActiveComposer.resolve(host.currentChannelId);
		ComponentBus.dispatch('EXPRESSION_PICKER_TAB_TOGGLE', {channelId, tab: 'gifs'});
	});
	host.register('chat_toggle_sticker', ({type}) => {
		if (type !== 'press' || !host.currentChannelId) return;
		const channelId = ActiveComposer.resolve(host.currentChannelId);
		ComponentBus.dispatch('EXPRESSION_PICKER_TAB_TOGGLE', {channelId, tab: 'stickers'});
	});
	host.register('chat_toggle_saved_media', ({type}) => {
		if (type !== 'press' || !host.currentChannelId) return;
		const channelId = ActiveComposer.resolve(host.currentChannelId);
		ComponentBus.dispatch('EXPRESSION_PICKER_TAB_TOGGLE', {channelId, tab: 'memes'});
	});
	host.register('chat_send_voice_message', ({type}) => {
		if (type !== 'press') return;
		const channelId = LocationSplit.focusedChannelId ?? Navigation.channelId;
		if (!channelId) return;
		const textareaResult = ComponentBus.dispatchToFirstResult(
			'TEXTAREA_SEND_VOICE_MESSAGE',
			{channelId},
			(result) => result === true || result === false,
		);
		if (textareaResult !== undefined) {
			return;
		}
		if (!canOpenVoiceMessageComposerForChannel(channelId)) return;
		openVoiceMessageComposerModal(channelId);
	});
	host.register('nav_add_guild', ({type}) => {
		if (type !== 'press') return;
		if (RuntimeConfig.singleCommunityEnabled) return;
		ModalCommands.push(modal(() => React.createElement(AddGuildModal)));
	});
	host.register('chat_new_dm', ({type}) => {
		if (type !== 'press') return;
		if (!RuntimeConfig.dmPickerAvailable) return;
		ModalCommands.push(modal(() => React.createElement(CreateDMModal)));
	});
	host.register('chat_focus_textarea', ({type}) => {
		if (type !== 'press') return;
		const channelId = host.currentChannelId;
		if (!channelId) return;
		focusChannelTextareaFromKeybind(channelId);
	});
	host.register('chat_upload', ({type}) => {
		if (type !== 'press') return;
		const channelId = LocationSplit.focusedChannelId;
		if (!channelId) return;
		ComponentBus.dispatch('TEXTAREA_UPLOAD_FILE', {channelId});
	});
	host.register('system_zoom_in', ({type}) => {
		if (type !== 'press') return;
		void Accessibility.adjustZoom(1);
	});
	host.register('system_zoom_out', ({type}) => {
		if (type !== 'press') return;
		void Accessibility.adjustZoom(-1);
	});
	host.register('system_zoom_reset', ({type}) => {
		if (type !== 'press') return;
		Accessibility.updateSettings({zoomLevel: 1.0});
	});
}
