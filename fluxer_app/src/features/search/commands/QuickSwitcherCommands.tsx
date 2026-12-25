// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import Accessibility from '@app/features/accessibility/state/Accessibility';
import {UserSettingsModal} from '@app/features/app/components/dialogs/LoadableSettingsModals';
import {switchToSavedAccount} from '@app/features/auth/utils/AccountSwitcherModalUtils';
import * as PrivateChannelCommands from '@app/features/channel/commands/PrivateChannelCommands';
import Channels from '@app/features/channel/state/Channels';
import {
	openAccountRouteInNewTab,
	openRouteInLocationTab,
	takeNewLocationTabIntent,
} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {
	isDesktopTabsActive,
	isGlobalStripActive,
	isLocationTabsActive,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import TabsOtherAccounts from '@app/features/desktop_tabs/state/TabsOtherAccounts';
import {focusChannelTextareaAfterNavigation} from '@app/features/messaging/utils/ChannelTextareaFocusUtils';
import {goToMessage, parseMessagePath} from '@app/features/messaging/utils/MessageNavigator';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import {handleDeepLinkUrl, isAppDeepLink} from '@app/features/navigation/utils/DeepLinkUtils';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import Permission from '@app/features/permissions/state/Permission';
import QuickSwitcher from '@app/features/search/state/QuickSwitcher';
import type {QuickSwitcherExecutableResult} from '@app/features/search/state/QuickSwitcherTypes';
import {QUICK_SWITCHER_OVERLAY_ID} from '@app/features/search/state/QuickSwitcherTypes';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {FAVORITES_GUILD_ID, ME} from '@fluxer/constants/src/AppConstants';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {QuickSwitcherResultTypes} from '@fluxer/constants/src/QuickSwitcherConstants';

export function hide(): void {
	QuickSwitcher.hide();
}

export function search(query: string): void {
	QuickSwitcher.search(query);
}

export function select(selectedIndex: number): void {
	QuickSwitcher.select(selectedIndex);
}

export function moveSelection(direction: 'up' | 'down'): void {
	const nextIndex = QuickSwitcher.findNextSelectableIndex(direction);
	select(nextIndex);
}

export async function confirmSelection(inputTimeStamp?: number): Promise<void> {
	const result = QuickSwitcher.getSelectedResult();
	if (!result) return;
	await switchTo(result, inputTimeStamp);
}

export async function confirmSelectionInNewTab(inputTimeStamp?: number): Promise<void> {
	const result = QuickSwitcher.getSelectedResult();
	if (!result) return;
	await switchToInNewTab(result, inputTimeStamp);
}

export async function switchToInNewTab(result: QuickSwitcherExecutableResult, inputTimeStamp?: number): Promise<void> {
	if (isLocationTabsActive() && (await openInNewTab(result))) {
		hide();
		return;
	}
	await switchTo(result, inputTimeStamp);
}

export async function switchToOtherAccount(accountKey: string, redirectAfterSwitch?: string): Promise<void> {
	if (isDesktopTabsActive()) {
		TabsOtherAccounts.open(accountKey, redirectAfterSwitch ?? null);
		return;
	}
	await switchToSavedAccount({
		accountKey,
		redirectAfterSwitch,
		onSelectCurrent: redirectAfterSwitch === undefined ? null : () => RouterUtils.transitionTo(redirectAfterSwitch),
	});
}

interface NewTabTarget {
	readonly route: string;
	readonly channelId: string | null;
}

function channelTarget(route: string, channelId: string): NewTabTarget {
	return {route, channelId};
}

async function newTabTarget(result: QuickSwitcherExecutableResult): Promise<NewTabTarget | null> {
	switch (result.type) {
		case QuickSwitcherResultTypes.USER: {
			const channelId = result.dmChannelId ?? (await PrivateChannelCommands.ensureDMChannel(result.user.id));
			return channelTarget(Routes.dmChannel(channelId), channelId);
		}
		case QuickSwitcherResultTypes.GROUP_DM:
			return channelTarget(Routes.dmChannel(result.channel.id), result.channel.id);
		case QuickSwitcherResultTypes.TEXT_CHANNEL:
			if (result.channel.type === ChannelTypes.GUILD_LINK) return null;
			if (result.guild === null) return channelTarget(Routes.dmChannel(result.channel.id), result.channel.id);
			return channelTarget(Routes.guildChannel(result.guild.id, result.channel.id), result.channel.id);
		case QuickSwitcherResultTypes.VOICE_CHANNEL:
			if (result.guild === null) return null;
			return {route: Routes.guildChannel(result.guild.id, result.channel.id), channelId: null};
		case QuickSwitcherResultTypes.GUILD:
			return {
				route: Routes.guildChannel(result.guild.id, SelectedChannel.selectedChannelIds.get(result.guild.id)),
				channelId: null,
			};
		case QuickSwitcherResultTypes.VIRTUAL_GUILD: {
			if (result.virtualGuildType === 'favorites') {
				const channelId = SelectedChannel.getValidatedFavoritesChannel();
				return {route: channelId == null ? Routes.FAVORITES : Routes.favoritesChannel(channelId), channelId: null};
			}
			const channelId = SelectedChannel.selectedChannelIds.get(ME);
			return {route: channelId === undefined ? Routes.ME : Routes.dmChannel(channelId), channelId: null};
		}
		case QuickSwitcherResultTypes.LINK:
			return isAppDeepLink(result.path) ? null : {route: result.path, channelId: null};
		default:
			return null;
	}
}

async function openInNewTab(result: QuickSwitcherExecutableResult): Promise<boolean> {
	if (result.type === QuickSwitcherResultTypes.ACCOUNT_CHANNEL) {
		if (!isGlobalStripActive()) return false;
		openAccountRouteInNewTab(
			result.accountKey,
			Routes.guildChannel(result.guildId ?? ME, result.channelId ?? undefined),
		);
		return true;
	}
	const target = await newTabTarget(result);
	if (target === null) return false;
	openRouteInLocationTab(target.route, {background: false});
	if (target.channelId !== null) focusChannelTextareaAfterNavigation(target.channelId);
	return true;
}

function joinVoiceChannelFromQuickSwitcher(guildId: string, channelId: string, inputTimeStamp?: number): void {
	if (!isFluxerVoiceSwitchOn() || Accessibility.voiceChannelJoinRequiresDoubleClick) return;
	const channel = Channels.getChannel(channelId);
	if (!channel || !Permission.can(Permissions.CONNECT, channel)) return;
	void VoiceRuntime.joinVoiceChannel(guildId, channelId, {navigate: false, inputTimeStamp});
}

export async function switchTo(result: QuickSwitcherExecutableResult, inputTimeStamp?: number): Promise<void> {
	try {
		if (takeNewLocationTabIntent() && (await openInNewTab(result))) return;
		switch (result.type) {
			case QuickSwitcherResultTypes.ACCOUNT: {
				void switchToOtherAccount(result.accountKey);
				break;
			}
			case QuickSwitcherResultTypes.ACCOUNT_CHANNEL: {
				void switchToOtherAccount(
					result.accountKey,
					Routes.guildChannel(result.guildId ?? ME, result.channelId ?? undefined),
				);
				break;
			}
			case QuickSwitcherResultTypes.USER: {
				const channelId = result.dmChannelId ?? (await PrivateChannelCommands.ensureDMChannel(result.user.id));
				NavigationCommands.selectChannel(ME, channelId);
				focusChannelTextareaAfterNavigation(channelId);
				break;
			}
			case QuickSwitcherResultTypes.GROUP_DM: {
				NavigationCommands.selectChannel(ME, result.channel.id);
				focusChannelTextareaAfterNavigation(result.channel.id);
				break;
			}
			case QuickSwitcherResultTypes.TEXT_CHANNEL: {
				if (result.guild) {
					NavigationCommands.selectChannel(result.guild.id, result.channel.id);
				} else {
					NavigationCommands.selectChannel(ME, result.channel.id);
				}
				focusChannelTextareaAfterNavigation(result.channel.id);
				break;
			}
			case QuickSwitcherResultTypes.VOICE_CHANNEL: {
				if (result.guild) {
					NavigationCommands.selectChannel(result.guild.id, result.channel.id);
					joinVoiceChannelFromQuickSwitcher(result.guild.id, result.channel.id, inputTimeStamp);
				}
				break;
			}
			case QuickSwitcherResultTypes.GUILD: {
				const channelId = SelectedChannel.selectedChannelIds.get(result.guild.id);
				NavigationCommands.selectGuild(result.guild.id, channelId);
				break;
			}
			case QuickSwitcherResultTypes.VIRTUAL_GUILD: {
				if (result.virtualGuildType === 'favorites') {
					const validChannelId = SelectedChannel.getValidatedFavoritesChannel();
					NavigationCommands.selectGuild(FAVORITES_GUILD_ID, validChannelId ?? undefined);
				} else if (result.virtualGuildType === 'home') {
					const dmChannelId = SelectedChannel.selectedChannelIds.get(ME);
					NavigationCommands.selectGuild(ME, dmChannelId);
				}
				break;
			}
			case QuickSwitcherResultTypes.SETTINGS: {
				const initialTab = result.settingsTab.type;
				const initialSubtab = result.settingsSubtab?.type;
				ModalCommands.push(
					modal(
						() => (
							<UserSettingsModal
								initialTab={initialTab}
								initialSubtab={initialSubtab}
								data-flx="search.quick-switcher-commands.switch-to.user-settings-modal"
							/>
						),
						'user-settings',
					),
				);
				break;
			}
			case QuickSwitcherResultTypes.LINK: {
				if (isAppDeepLink(result.path)) {
					handleDeepLinkUrl(result.path);
					break;
				}
				const parsed = parseMessagePath(result.path);
				if (parsed) {
					const viewContext = result.path.startsWith(Routes.favoritesChannel(parsed.channelId))
						? 'favorites'
						: undefined;
					goToMessage(parsed.channelId, parsed.messageId, {viewContext});
					focusChannelTextareaAfterNavigation(parsed.channelId);
				} else {
					RouterUtils.transitionTo(result.path);
				}
				break;
			}
			default:
				break;
		}
	} finally {
		hide();
	}
}

export function getModalKey(): string {
	return QUICK_SWITCHER_OVERLAY_ID;
}
