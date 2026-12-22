// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildMember} from '@app/features/member/models/GuildMember';
import {GuildMemberContextMenu} from '@app/features/ui/action_menu/GuildMemberContextMenu';
import {LinkMenuItems} from '@app/features/ui/action_menu/items/LinkMenuItems';
import {SelectedTextMenuItems} from '@app/features/ui/action_menu/items/SelectedTextMenuItems';
import {TranslateMenuItems} from '@app/features/ui/action_menu/items/TranslateMenuItems';
import {UserContextMenu} from '@app/features/ui/action_menu/UserContextMenu';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import type {User} from '@app/features/user/models/User';
import type React from 'react';

interface ProfileContextMenuUser {
	user: User;
	guildId?: string;
	member?: GuildMember | null;
}

function isEditableTarget(target: Element): boolean {
	return (target instanceof HTMLElement && target.isContentEditable) || target.closest('input, textarea') !== null;
}

function getSelectionTextInside(container: HTMLElement): string {
	const selection = container.ownerDocument.getSelection();
	if (!selection || selection.isCollapsed || selection.rangeCount === 0) return '';
	if (!selection.getRangeAt(0).intersectsNode(container)) return '';
	return selection.toString().trim();
}

export function openProfileContextMenu(
	event: React.MouseEvent<HTMLElement>,
	profileUser: ProfileContextMenuUser | null,
): void {
	if (event.defaultPrevented || !(event.target instanceof Element) || isEditableTarget(event.target)) return;
	const selectionText = getSelectionTextInside(event.currentTarget);
	const anchor = event.target.closest('a[href]');
	const linkUrl = anchor instanceof HTMLAnchorElement ? anchor.href : '';
	if (!selectionText && !linkUrl && !profileUser) return;
	ContextMenuCommands.openFromEvent(event, ({onClose}) => (
		<>
			{selectionText && (
				<SelectedTextMenuItems
					selectionText={selectionText}
					onClose={onClose}
					data-flx="user.profile-context-menu.selected-text-menu-items"
				/>
			)}
			{selectionText && (
				<TranslateMenuItems
					selectionText={selectionText}
					onClose={onClose}
					data-flx="user.profile-context-menu.translate-menu-items"
				/>
			)}
			{linkUrl && (
				<LinkMenuItems url={linkUrl} onClose={onClose} data-flx="user.profile-context-menu.link-menu-items" />
			)}
			{!selectionText &&
				profileUser &&
				(profileUser.guildId ? (
					<GuildMemberContextMenu
						user={profileUser.user}
						onClose={onClose}
						guildId={profileUser.guildId}
						member={profileUser.member ?? undefined}
						data-flx="user.profile-context-menu.guild-member-context-menu"
					/>
				) : (
					<UserContextMenu
						user={profileUser.user}
						onClose={onClose}
						data-flx="user.profile-context-menu.user-context-menu"
					/>
				))}
		</>
	));
}
