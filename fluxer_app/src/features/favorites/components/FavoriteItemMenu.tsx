// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {
	ADD_TO_FAVORITES_DESCRIPTOR,
	COPY_LINK_DESCRIPTOR,
	DOWNLOAD_DESCRIPTOR,
	EDIT_TAGS_DESCRIPTOR,
	JUMP_TO_MESSAGE_DESCRIPTOR,
	REMOVE_FROM_FAVORITES_DESCRIPTOR,
	RENAME_DESCRIPTOR,
	RESTORE_DESCRIPTOR,
	SEND_DESCRIPTOR,
	SHOW_IN_FOLDER_DESCRIPTOR,
	UPLOAD_AGAIN_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import {useFavoriteToggle} from '@app/features/favorites/hooks/useFavoriteToggle';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoritesCopies from '@app/features/favorites/state/FavoritesCopies';
import {fetchableFileUrl} from '@app/features/favorites/utils/FavoritesFiles';
import {type FavoriteTarget, favoriteItemLink} from '@app/features/favorites/utils/FavoriteTargets';
import {createDownloadHandler} from '@app/features/messaging/utils/FileDownloadUtils';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import Permission from '@app/features/permissions/state/Permission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isApplePlatform} from '@app/features/platform/utils/PlatformHelpers';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {copyMediaLinkToClipboard} from '@app/features/ui/action_menu/items/MediaMenuData';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {formatKeyHintText} from '@app/features/ui/keybind_hint/KeybindHint';
import type {MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	ArrowCounterClockwiseIcon,
	ChatTextIcon,
	DownloadSimpleIcon,
	FolderOpenIcon,
	LinkIcon,
	PaperPlaneRightIcon,
	PencilSimpleIcon,
	StarIcon,
	TagIcon,
	TrashIcon,
	UploadSimpleIcon,
} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

const DOWNLOAD_FAILED_DESCRIPTOR = msg({
	message: "Couldn't download that. Try again.",
	comment: 'Toast shown when downloading the file of a favorite failed.',
});

const logger = new Logger('FavoriteItemMenu');

export interface FavoriteItemActions {
	onSend?: () => void;
	onRename: () => void;
	onEditTags: () => void;
}

interface FavoriteMenuEntry {
	key: string;
	group: number;
	label: string;
	icon: React.ReactNode;
	onClick: () => void;
	shortcut?: string;
	danger?: boolean;
}

function canOpenChannel(channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	if (!channel) return false;
	return !channel.guildId || Permission.can(Permissions.VIEW_CHANNEL, channel);
}

function downloadType(item: FavoriteItem): 'image' | 'gif' | 'video' | 'audio' | 'file' {
	if (item.kind === 'gif') return item.contentType.startsWith('video/') ? 'video' : 'gif';
	if (item.kind === 'video' || item.kind === 'audio') return item.kind;
	if (item.kind === 'link') return 'file';
	return 'image';
}

function entriesFor(i18n: I18n, item: FavoriteItem, actions: FavoriteItemActions): Array<FavoriteMenuEntry> {
	const entries: Array<FavoriteMenuEntry> = [];
	const hasLocal = FavoritesCopies.hasLocalCopy(item.id);
	if (actions.onSend && (!item.isUnavailable || FavoritesCopies.sendsFromLocalCopy(item))) {
		entries.push({
			key: 'send',
			group: 1,
			label: i18n._(SEND_DESCRIPTOR),
			icon: (
				<PaperPlaneRightIcon weight="fill" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.send-icon" />
			),
			onClick: actions.onSend,
			shortcut: formatKeyHintText(i18n, {key: 'Enter'}),
		});
	}
	entries.push(
		{
			key: 'rename',
			group: 1,
			label: i18n._(RENAME_DESCRIPTOR),
			icon: <PencilSimpleIcon weight="fill" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.rename-icon" />,
			onClick: () => requestAnimationFrame(actions.onRename),
			shortcut: formatKeyHintText(i18n, {key: 'F2'}),
		},
		{
			key: 'tags',
			group: 1,
			label: i18n._(EDIT_TAGS_DESCRIPTOR),
			icon: <TagIcon weight="fill" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.tag-icon" />,
			onClick: () => requestAnimationFrame(actions.onEditTags),
		},
	);
	if (!item.isUnavailable) {
		entries.push({
			key: 'copy-link',
			group: 2,
			label: i18n._(COPY_LINK_DESCRIPTOR),
			icon: <LinkIcon weight="bold" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.link-icon" />,
			onClick: () => void copyMediaLinkToClipboard({i18n, originalSrc: favoriteItemLink(item)}),
		});
	}
	const origin = item.sourceMessageLink;
	if (origin && canOpenChannel(origin.channelId)) {
		entries.push({
			key: 'jump',
			group: 2,
			label: i18n._(JUMP_TO_MESSAGE_DESCRIPTOR),
			icon: <ChatTextIcon weight="fill" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.chat-icon" />,
			onClick: () => goToMessage(origin.channelId, origin.messageId),
		});
	}
	if (hasLocal) {
		entries.push({
			key: 'reveal',
			group: 2,
			label: i18n._(SHOW_IN_FOLDER_DESCRIPTOR),
			icon: <FolderOpenIcon weight="fill" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.folder-icon" />,
			onClick: () => FavoritesCopies.reveal(item.id),
		});
	} else if (item.kind !== 'link' && !item.isUnavailable) {
		entries.push({
			key: 'download',
			group: 2,
			label: i18n._(DOWNLOAD_DESCRIPTOR),
			icon: (
				<DownloadSimpleIcon weight="bold" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.download-icon" />
			),
			onClick: () => {
				void fetchableFileUrl(item.wire)
					.then((url) => {
						if (url) void createDownloadHandler(url, downloadType(item), item.name)();
					})
					.catch((error) => {
						logger.warn('Failed to download a favorite:', error);
						ToastCommands.error(i18n._(DOWNLOAD_FAILED_DESCRIPTOR));
					});
			},
		});
	}
	if (item.copyExpired && !FavoritesCopies.sendsFromLocalCopy(item)) {
		entries.push({
			key: 'upload-again',
			group: 2,
			label: i18n._(UPLOAD_AGAIN_DESCRIPTOR),
			icon: <UploadSimpleIcon weight="bold" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.upload-icon" />,
			onClick: () => void FavoritesCopies.uploadAgain(item),
		});
	} else if (FavoritesCopies.canRestore(item)) {
		entries.push({
			key: 'restore',
			group: 2,
			label: i18n._(RESTORE_DESCRIPTOR),
			icon: (
				<ArrowCounterClockwiseIcon
					weight="bold"
					size={remFromPx(20)}
					data-flx="favorites.favorite-item-menu.restore-icon"
				/>
			),
			onClick: () => void FavoritesCopies.restore(i18n, item),
		});
	}
	entries.push({
		key: 'remove',
		group: 3,
		label: i18n._(REMOVE_FROM_FAVORITES_DESCRIPTOR),
		icon: <TrashIcon weight="fill" size={remFromPx(20)} data-flx="favorites.favorite-item-menu.trash-icon" />,
		danger: true,
		onClick: () => void FavoriteItemCommands.unfavorite(i18n, item),
		shortcut: formatKeyHintText(i18n, isApplePlatform() ? {key: 'Backspace', ctrlOrMeta: true} : {key: 'Delete'}),
	});
	return entries;
}

function groupEntries(entries: ReadonlyArray<FavoriteMenuEntry>): Array<Array<FavoriteMenuEntry>> {
	const groups = new Map<number, Array<FavoriteMenuEntry>>();
	for (const entry of entries) {
		const group = groups.get(entry.group);
		if (group) group.push(entry);
		else groups.set(entry.group, [entry]);
	}
	return [...groups.values()];
}

export const FavoriteItemMenuContent = observer(
	({
		i18n,
		item,
		actions,
		onClose,
	}: {
		i18n: I18n;
		item: FavoriteItem;
		actions: FavoriteItemActions;
		onClose: () => void;
	}) => {
		return (
			<>
				{groupEntries(entriesFor(i18n, item, actions)).map((group) => (
					<MenuGroup key={group[0]!.group} data-flx="favorites.favorite-item-menu.menu-group">
						{group.map((entry) => (
							<MenuItem
								key={entry.key}
								icon={entry.icon}
								shortcut={entry.shortcut}
								danger={entry.danger}
								onClick={() => {
									onClose();
									entry.onClick();
								}}
								data-flx="favorites.favorite-item-menu.menu-item"
							>
								{entry.label}
							</MenuItem>
						))}
					</MenuGroup>
				))}
			</>
		);
	},
);

export function favoriteItemSheetGroups(
	i18n: I18n,
	item: FavoriteItem,
	actions: FavoriteItemActions,
	onClose: () => void,
): Array<MenuGroupType> {
	return groupEntries(entriesFor(i18n, item, actions)).map((group) => ({
		items: group.map((entry) => ({
			icon: entry.icon,
			label: entry.label,
			danger: entry.danger,
			onClick: () => {
				onClose();
				entry.onClick();
			},
		})),
	}));
}

export const FavoriteToggleMenuItem = observer(
	({target, onClose}: {target: FavoriteTarget | null; onClose: () => void}) => {
		const {i18n} = useLingui();
		const favorite = useFavoriteToggle(target);
		if (!target) return null;
		return (
			<MenuItem
				icon={
					<StarIcon
						weight={favorite.isFavorited ? 'fill' : 'bold'}
						size={remFromPx(20)}
						data-flx="favorites.favorite-toggle-menu-item.icon"
					/>
				}
				onClick={() => {
					favorite.toggle();
					onClose();
				}}
				data-flx="favorites.favorite-toggle-menu-item"
			>
				{i18n._(favorite.isFavorited ? REMOVE_FROM_FAVORITES_DESCRIPTOR : ADD_TO_FAVORITES_DESCRIPTOR)}
			</MenuItem>
		);
	},
);
