// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {resolveChannelIcon} from '@app/features/channel/components/ChannelIcon';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import {getDMDisplayName} from '@app/features/channel/utils/ChannelUtils';
import {type TabIconKind, tabGlyphKindOf} from '@app/features/desktop_tabs/components/TabIcons';
import {
	type FixedRouteLabels,
	fixedNamedRoute,
	fixedRouteLabels,
	routePath,
} from '@app/features/desktop_tabs/model/NamedTabRoutes';
import {locationTabChannelId} from '@app/features/desktop_tabs/model/TabStripModel';
import {desktopTabsFeatures} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {splitConversationChannel} from '@app/features/desktop_tabs/state/LocationTabs';
import {desktopVoiceCallSince} from '@app/features/desktop_tabs/state/VoiceLeaseClient';
import type {Guild} from '@app/features/guild/models/Guild';
import Guilds from '@app/features/guild/state/Guilds';
import SessionManager from '@app/features/platform/state/AuthSession';
import {getPremiumProductName, shouldShowFluxerPremiumIcon} from '@app/features/premium/utils/PremiumUtils';
import ReadStates from '@app/features/read_state/state/ReadStates';
import Users from '@app/features/user/state/Users';
import * as AvatarUtils from '@app/features/user/utils/AvatarUtils';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import type {
	DesktopTabDescriptor,
	DesktopTabDescriptorBatch,
	DesktopTabsTabListEntry,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import type {I18n} from '@lingui/core';
import {observable, runInAction} from 'mobx';

const CHANNEL_ROUTE_PREFIX = '/channels/';
const USER_PROFILE_PREFIX = '/users/';
const ME_SEGMENT = '@me';
const ICON_EDGE_PX = 48;
const ICON_IMAGE_SIZE = 64;

export type NamedRouteLabels = FixedRouteLabels & Readonly<Record<'plutonium' | 'product', string>>;

const PLUTONIUM_PATHS: ReadonlyArray<string> = [Routes.PLUTONIUM, Routes.LEGACY_PLUTONIUM];

export function namedRouteLabels(i18n: I18n): NamedRouteLabels {
	return {...fixedRouteLabels(i18n), plutonium: getPremiumProductName(), product: RuntimeConfig.productName};
}

export function namedTabRoute(
	route: string,
	labels: NamedRouteLabels,
): {readonly label: string; readonly kind: TabIconKind} | null {
	if (!PLUTONIUM_PATHS.includes(routePath(route))) return fixedNamedRoute(route, labels);
	return {label: labels.plutonium, kind: shouldShowFluxerPremiumIcon() ? 'premium_atom' : 'premium_crown'};
}

export function profileUserId(route: string): string | null {
	const path = routePath(route);
	return path.startsWith(USER_PROFILE_PREFIX) ? (path.slice(USER_PROFILE_PREFIX.length).split('/')[0] ?? null) : null;
}

const iconImages = observable.map<string, string | null>({}, {deep: false});
const requestedIconImages = new Set<string>();

function rasterize(bitmap: ImageBitmap): string | null {
	const canvas = document.createElement('canvas');
	canvas.width = ICON_EDGE_PX;
	canvas.height = ICON_EDGE_PX;
	try {
		const context = canvas.getContext('2d');
		if (context === null) return null;
		const scale = Math.max(ICON_EDGE_PX / bitmap.width, ICON_EDGE_PX / bitmap.height);
		const width = bitmap.width * scale;
		const height = bitmap.height * scale;
		context.drawImage(bitmap, (ICON_EDGE_PX - width) / 2, (ICON_EDGE_PX - height) / 2, width, height);
		const webp = canvas.toDataURL('image/webp', 0.9);
		return webp.startsWith('data:image/webp;') ? webp : canvas.toDataURL('image/png');
	} finally {
		canvas.width = 0;
		canvas.height = 0;
	}
}

async function loadIconImage(url: string): Promise<string | null> {
	try {
		const response = await fetch(url, {mode: 'cors', cache: 'force-cache'});
		if (!response.ok) return null;
		const bitmap = await createImageBitmap(await response.blob());
		try {
			return rasterize(bitmap);
		} finally {
			bitmap.close();
		}
	} catch {
		return null;
	}
}

function iconImage(url: string): string | null {
	if (url === '') return null;
	if (!requestedIconImages.has(url)) {
		requestedIconImages.add(url);
		void loadIconImage(url).then((data) => runInAction(() => iconImages.set(url, data)));
	}
	return iconImages.get(url) ?? null;
}

interface TabLook {
	readonly label: string;
	readonly iconKind: TabIconKind;
	readonly iconUrl: string | null;
	readonly iconName?: string;
	readonly badgeKind?: TabIconKind;
	readonly channelId: string | null;
}

export function channelTabGuild(channel: Channel): Guild | undefined {
	if (desktopTabsFeatures.tabGuildIcons !== true || channel.guildId === undefined) return undefined;
	return Guilds.getGuild(channel.guildId);
}

function guildIconImage(guild: Guild): string | null {
	return iconImage(
		guild.icon ? AvatarUtils.getGuildIconURL({id: guild.id, icon: guild.icon}, false, ICON_IMAGE_SIZE) : '',
	);
}

function channelKind(channel: Channel): TabIconKind {
	if (channel.type === ChannelTypes.DM_PERSONAL_NOTES) return 'notes';
	if (channel.isPrivate()) return 'dm';
	return tabGlyphKindOf(resolveChannelIcon(channel)) ?? 'text';
}

function channelLook(channel: Channel): TabLook {
	const label = channel.isPrivate() ? getDMDisplayName(channel) : (channel.name ?? '');
	const recipient =
		channel.isPrivate() && channel.recipientIds.length === 1 ? Users.getUser(channel.recipientIds[0]) : undefined;
	if (recipient !== undefined) {
		const url = AvatarUtils.getUserAvatarURL({id: recipient.id, avatar: recipient.avatar}, false, ICON_IMAGE_SIZE);
		return {label, iconKind: 'avatar', iconUrl: iconImage(url), channelId: channel.id};
	}
	const guild = channelTabGuild(channel);
	if (guild !== undefined) {
		return {
			label,
			iconKind: 'guild',
			iconUrl: guildIconImage(guild),
			iconName: guild.name,
			badgeKind: channelKind(channel),
			channelId: channel.id,
		};
	}
	return {label, iconKind: channelKind(channel), iconUrl: null, channelId: channel.id};
}

function tabLook(route: string, labels: NamedRouteLabels): TabLook {
	const named = namedTabRoute(route, labels);
	if (named !== null) return {label: named.label, iconKind: named.kind, iconUrl: null, channelId: null};
	const userId = profileUserId(route);
	if (userId !== null) {
		const user = Users.getUser(userId);
		if (user === undefined) return {label: labels.profile, iconKind: 'profile', iconUrl: null, channelId: null};
		const url = AvatarUtils.getUserAvatarURL({id: user.id, avatar: user.avatar}, false, ICON_IMAGE_SIZE);
		return {label: user.displayName, iconKind: 'avatar', iconUrl: iconImage(url), channelId: null};
	}
	const targetId = locationTabChannelId(route);
	const channel = targetId === null ? undefined : Channels.getChannel(targetId);
	if (channel !== undefined) return channelLook(channel);
	const path = routePath(route);
	const scope = path.startsWith(CHANNEL_ROUTE_PREFIX)
		? path.slice(CHANNEL_ROUTE_PREFIX.length).split('/')[0]
		: undefined;
	const guild = scope !== undefined && scope !== ME_SEGMENT ? Guilds.getGuild(scope) : undefined;
	if (guild !== undefined) {
		return {label: guild.name, iconKind: 'guild', iconUrl: guildIconImage(guild), channelId: null};
	}
	return {label: labels.product, iconKind: 'fallback', iconUrl: null, channelId: null};
}

function describeTab(tab: DesktopTabsTabListEntry, labels: NamedRouteLabels): DesktopTabDescriptor {
	const look = tabLook(tab.route, labels);
	const channelId = look.channelId;
	const mentions = channelId === null ? 0 : ReadStates.getMentionCount(channelId);
	return {
		tabId: tab.tabId,
		label: look.label,
		iconKind: look.iconKind,
		iconUrl: look.iconUrl,
		...(look.iconName === undefined ? {} : {iconName: look.iconName}),
		...(look.badgeKind === undefined ? {} : {badgeKind: look.badgeKind}),
		mentions,
		unread: channelId !== null && mentions === 0 && ReadStates.hasUnread(channelId),
		voiceSince: channelId !== null && VoiceRuntime.channelId === channelId ? desktopVoiceCallSince() : null,
		conversation: splitConversationChannel(tab.route) !== null,
	};
}

export function describeTabs(
	tabs: ReadonlyArray<DesktopTabsTabListEntry>,
	labels: NamedRouteLabels,
): DesktopTabDescriptorBatch {
	return {tabs: tabs.map((tab) => describeTab(tab, labels)), offline: !SessionManager.isConnected};
}
