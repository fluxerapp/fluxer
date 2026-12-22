// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/ChannelMembers.module.css';
import {RoleIcon} from '@app/features/guild/components/RoleIcon';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import {openRoleContextMenu, openRoleContextMenuForElement} from '@app/features/ui/action_menu/RoleContextMenu';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {useLingui} from '@lingui/react';
import type {CSSProperties, Ref} from 'react';

interface MemberListGroupHeaderProps {
	groupId: string;
	guildRole: GuildRole | null;
	name: string;
	count: number;
	className: string;
	style?: CSSProperties;
	ref?: Ref<HTMLDivElement>;
}

export function MemberListGroupHeader({
	groupId,
	guildRole,
	name,
	count,
	className,
	style,
	ref,
}: MemberListGroupHeaderProps) {
	useLingui();
	return (
		// biome-ignore lint/a11y/noStaticElementInteractions: Role headings have button semantics and handlers; other headings have neither.
		<div
			ref={ref}
			data-member-group-id={groupId}
			className={className}
			style={style}
			{...(guildRole ? {role: 'button', tabIndex: 0} : {role: 'heading', 'aria-level': 3})}
			onContextMenu={guildRole ? (event) => openRoleContextMenu(event, guildRole.id) : undefined}
			onKeyDown={
				guildRole
					? (event) => {
							if (event.key !== 'ContextMenu' && !(event.shiftKey && event.key === 'F10')) return;
							event.preventDefault();
							event.stopPropagation();
							openRoleContextMenuForElement(event.currentTarget, guildRole.id);
						}
					: undefined
			}
			data-member-list-focus-item={guildRole ? 'true' : undefined}
			data-flx="channel.member-list-group-header"
		>
			{guildRole && (
				<RoleIcon
					role={guildRole}
					size={16}
					decorative={true}
					className={styles.groupHeaderRoleIcon}
					data-flx="channel.member-list-group-header.group-header-role-icon"
				/>
			)}
			<span className={styles.groupHeaderLabel} data-flx="channel.member-list-group-header.label">
				{name}
			</span>
			<span className={styles.groupHeaderSeparator} data-flx="channel.member-list-group-header.separator">
				{'—'}
			</span>
			<span className={styles.groupHeaderCount} data-flx="channel.member-list-group-header.count">
				{getCachedNumberFormat(getFormattingLocale()).format(count)}
			</span>
		</div>
	);
}
