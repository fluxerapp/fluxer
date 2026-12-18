// SPDX-License-Identifier: AGPL-3.0-or-later

import {GuildSettingsModal} from '@app/features/app/components/dialogs/LoadableSettingsModals';
import styles from '@app/features/channel/components/shared/MemberListUnavailableFallback.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import GuildSettingsModalState from '@app/features/guild/state/GuildSettingsModal';
import Permission from '@app/features/permissions/state/Permission';
import {VIEW_CHANNEL_MEMBERS_DESCRIPTOR} from '@app/features/permissions/utils/PermissionLabelDescriptors';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {formatGuildSettingsPath} from '@app/features/user/components/settings_utils/GuildSettingsConstants';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {UsersIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

const MEMBER_LIST_HIDDEN_DESCRIPTOR = msg({
	message: 'Member list hidden',
	comment:
		'Title in the member list when the viewer lacks the permission to see the members of this channel. Keep it short.',
});
const MEMBER_LIST_UNAVAILABLE_DESCRIPTOR = msg({
	message: 'Member list unavailable',
	comment: 'Short label in the channel and chat member list unavailable fallback. Keep it concise.',
});
const MEMBER_LIST_NEEDS_PERMISSION_DESCRIPTOR = msg({
	message: 'You need the "{permissionLabel}" permission to see the members of this channel.',
	comment:
		'Description in the member list when it is hidden because the viewer lacks a permission. {permissionLabel} is the translated name of the permission, View channel members, exactly as it appears in the role and channel permission settings.',
});
const MEMBER_LIST_TURN_ON_PERMISSION_DESCRIPTOR = msg({
	message: 'Turn on "{permissionLabel}" for @everyone in {rolesSettingsPath}, or in this channel\'s permissions.',
	comment:
		'Hint shown only to people who can manage roles or channels, under the hidden member list message. {permissionLabel} is the translated name of the permission, View channel members. {rolesSettingsPath} is the translated settings path, for example Community settings > Roles. Keep @everyone as is.',
});
const OPEN_ROLES_DESCRIPTOR = msg({
	message: 'Open roles',
	comment: 'Button under the hidden member list hint. Opens the Roles page of the community settings.',
});
const MEMBER_LISTS_ARE_TEMPORARILY_UNAVAILABLE_IN_THIS_COMMUNITY_DESCRIPTOR = msg({
	message: 'Member lists are temporarily unavailable in this community',
	comment: 'Label in the channel and chat member list unavailable fallback.',
});

const MEMBERS_VISIBLE_AFTER_JOIN_DESCRIPTOR = msg({
	message: 'Members are visible after you join.',
	comment: 'Member list placeholder while someone looks around a community without joining.',
});

type MemberListUnavailableVariant = 'unavailable' | 'visiting';

interface MemberListUnavailableFallbackProps {
	className?: string;
	variant?: MemberListUnavailableVariant;
}

interface MemberListHiddenFallbackProps {
	className?: string;
	channel: Channel;
	onClose?: () => void;
}

function openRolesSettings(guildId: string, onClose?: () => void) {
	if (GuildSettingsModalState.navigateToTab(guildId, 'roles')) {
		return;
	}
	const settingsModal = modal(
		() => (
			<GuildSettingsModal
				guildId={guildId}
				initialTab="roles"
				data-flx="channel.member-list-hidden-fallback.guild-settings-modal"
			/>
		),
		'guild-settings',
	);
	if (onClose) {
		ModalCommands.pushAfterBottomSheetClose(onClose, settingsModal);
	} else {
		ModalCommands.push(settingsModal);
	}
}

export const MemberListHiddenFallback = observer(function MemberListHiddenFallback({
	className,
	channel,
	onClose,
}: MemberListHiddenFallbackProps) {
	const {i18n} = useLingui();
	const guildId = channel.guildId;
	const permissionLabel = i18n._(VIEW_CHANNEL_MEMBERS_DESCRIPTOR);
	const canManageRoles = guildId != null && Permission.can(Permissions.MANAGE_ROLES, {guildId});
	const canManageChannel =
		guildId != null && Permission.can(Permissions.MANAGE_CHANNELS, {channelId: channel.id, guildId});
	const containerClassName = className ? `${styles.container} ${className}` : styles.container;
	return (
		<div className={containerClassName} data-flx="channel.member-list-hidden-fallback.div">
			<div className={styles.content} data-flx="channel.member-list-hidden-fallback.content">
				<UsersIcon className={styles.icon} weight="fill" data-flx="channel.member-list-hidden-fallback.icon" />
				<h3 className={styles.title} data-flx="channel.member-list-hidden-fallback.title">
					{i18n._(MEMBER_LIST_HIDDEN_DESCRIPTOR)}
				</h3>
				<p className={styles.description} data-flx="channel.member-list-hidden-fallback.description">
					{i18n._(MEMBER_LIST_NEEDS_PERMISSION_DESCRIPTOR, {permissionLabel})}
				</p>
				{canManageRoles || canManageChannel ? (
					<p className={styles.hint} data-flx="channel.member-list-hidden-fallback.manage-hint">
						{i18n._(MEMBER_LIST_TURN_ON_PERMISSION_DESCRIPTOR, {
							permissionLabel,
							rolesSettingsPath: formatGuildSettingsPath(i18n, 'roles'),
						})}
					</p>
				) : null}
				{canManageRoles && guildId != null ? (
					<Button
						variant="secondary"
						small
						fitContent
						className={styles.action}
						onClick={() => openRolesSettings(guildId, onClose)}
						data-flx="channel.member-list-hidden-fallback.open-roles"
					>
						{i18n._(OPEN_ROLES_DESCRIPTOR)}
					</Button>
				) : null}
			</div>
		</div>
	);
});

export function MemberListUnavailableFallback({
	className,
	variant = 'unavailable',
}: MemberListUnavailableFallbackProps) {
	const {i18n} = useLingui();
	const containerClassName = className ? `${styles.container} ${className}` : styles.container;
	let title = i18n._(MEMBER_LIST_UNAVAILABLE_DESCRIPTOR);
	let description: string | null = i18n._(MEMBER_LISTS_ARE_TEMPORARILY_UNAVAILABLE_IN_THIS_COMMUNITY_DESCRIPTOR);
	if (variant === 'visiting') {
		title = i18n._(MEMBERS_VISIBLE_AFTER_JOIN_DESCRIPTOR);
		description = null;
	}
	return (
		<div className={containerClassName} data-flx="channel.member-list-unavailable-fallback.div">
			<div className={styles.content} data-flx="channel.member-list-unavailable-fallback.content">
				<UsersIcon className={styles.icon} weight="fill" data-flx="channel.member-list-unavailable-fallback.icon" />
				<h3 className={styles.title} data-flx="channel.member-list-unavailable-fallback.title">
					{title}
				</h3>
				{description === null ? null : (
					<p className={styles.description} data-flx="channel.member-list-unavailable-fallback.description">
						{description}
					</p>
				)}
			</div>
		</div>
	);
}
