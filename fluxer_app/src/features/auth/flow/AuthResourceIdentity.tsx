// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthResourceIdentity.module.css';
import type {AuthStepIdentity} from '@app/features/auth/flow/AuthStep';
import {type DesktopDeepLinkKind, DesktopDeepLinkPrompt} from '@app/features/auth/flow/DesktopDeepLinkPrompt';
import inviteEmbedStyles from '@app/features/channel/components/InviteEmbed.module.css';
import type {Gift} from '@app/features/gift/commands/GiftCommands';
import {getPremiumGiftDurationText} from '@app/features/gift/utils/GiftUtils';
import {GuildBadge} from '@app/features/guild/components/GuildBadge';
import {GuildIcon} from '@app/features/guild/components/popouts/GuildIcon';
import {formatList, formatNumber} from '@app/features/i18n/utils/IntlCache';
import {isGroupDmInvite} from '@app/features/invite/types/InviteTypes';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import type {GuildInvite, Invite} from '@fluxer/schema/src/domains/invite/InviteSchemas';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {Plural, Trans} from '@lingui/react/macro';
import {GiftIcon, PaletteIcon, UsersThreeIcon} from '@phosphor-icons/react';
import type {ReactNode} from 'react';

const MEDIA_PX = 64;

const INVITED_TO_JOIN_DESCRIPTOR = msg({
	message: "You've been invited to join",
	comment: 'Small line above the community name on the sign-in screen opened from an invite link.',
});
const INVITED_TO_GROUP_BY_DESCRIPTOR = msg({
	message: '{inviter} invited you to a group chat',
	comment:
		'Small line above the group name on the sign-in screen opened from a group chat invite. inviter is a display name.',
});
const INVITED_TO_GROUP_DESCRIPTOR = msg({
	message: "You've been invited to a group chat",
	comment:
		'Small line above the group name on the sign-in screen opened from a group chat invite with no known sender.',
});
const ONLINE_COUNT_DESCRIPTOR = msg({
	message: '{formattedPresenceCount} online',
	comment: 'Number of members online now, under the community name on an invite.',
});
const GIFT_FROM_DESCRIPTOR = msg({
	message: '{sender} sent you a gift',
	comment: 'Small line above the gift name on the sign-in screen opened from a gift link. sender is a display name.',
});
const GIFT_RECEIVED_DESCRIPTOR = msg({
	message: "You've received a gift",
	comment: 'Small line above the gift name on the sign-in screen opened from a gift link without a known sender.',
});
const THEME_TITLE_DESCRIPTOR = msg({
	message: 'Someone shared a theme with you',
	comment: 'Heading on the sign-in screen opened from a shared theme link.',
});

function formatCount(value: number): string {
	return formatNumber(value, getFormattingLocale());
}

function MemberCount({memberCount}: {readonly memberCount: number}) {
	const formattedMemberCount = formatCount(memberCount);
	return (
		<Trans>
			{formattedMemberCount}{' '}
			<Plural value={memberCount} one="member" other="members" data-flx="auth.flow.auth-resource-identity.plural" />
		</Trans>
	);
}

const STAT_DOT_CLASS = {
	online: inviteEmbedStyles.statDotOnline,
	members: inviteEmbedStyles.statDotMembers,
} as const;

function Stats({
	items,
}: {
	readonly items: ReadonlyArray<{readonly key: keyof typeof STAT_DOT_CLASS; readonly label: ReactNode}>;
}) {
	return (
		<span className={styles.stats} data-flx="auth.flow.auth-resource-identity.stats">
			{items.map((item) => (
				<span key={item.key} className={styles.stat} data-flx="auth.flow.auth-resource-identity.stat">
					<span
						className={`${inviteEmbedStyles.statDot} ${STAT_DOT_CLASS[item.key]}`}
						aria-hidden="true"
						data-flx="auth.flow.auth-resource-identity.stat-dot"
					/>
					{item.label}
				</span>
			))}
		</span>
	);
}

const GLYPH_TILE_CLASS = {gift: styles.tileGift, theme: styles.tileTheme, group: styles.tileGroup} as const;

function GlyphTile({children, tone}: {readonly children: ReactNode; readonly tone: keyof typeof GLYPH_TILE_CLASS}) {
	return (
		<span className={GLYPH_TILE_CLASS[tone]} aria-hidden="true" data-flx="auth.flow.auth-resource-identity.tile">
			{children}
		</span>
	);
}

function deepLink(code: string, kind: DesktopDeepLinkKind, preferLogin: boolean): ReactNode {
	return (
		<DesktopDeepLinkPrompt
			code={code}
			kind={kind}
			preferLogin={preferLogin}
			data-flx="auth.flow.auth-resource-identity.desktop-deep-link"
		/>
	);
}

function guildIdentity(i18n: I18n, invite: GuildInvite, aside: ReactNode): AuthStepIdentity {
	const guild = invite.guild;
	const features = Array.isArray(guild.features) ? guild.features : [...guild.features];
	const memberCount = invite.member_count ?? 0;
	return {
		media: (
			<GuildIcon
				id={guild.id}
				name={guild.name}
				icon={guild.icon}
				className={styles.guildIcon}
				sizePx={MEDIA_PX}
				maxAcronymLength={2}
				data-flx="auth.flow.auth-resource-identity.guild-icon"
			/>
		),
		eyebrow: i18n._(INVITED_TO_JOIN_DESCRIPTOR),
		title: (
			<span className={styles.titleRow} data-flx="auth.flow.auth-resource-identity.title-row">
				<bdi data-flx="auth.flow.auth-resource-identity.guild-name">{guild.name}</bdi>
				<GuildBadge
					features={features}
					badgeIds={guild.badge_ids}
					variant="large"
					onLightSurface
					separateSeals
					tooltipPosition="bottom"
					linkable
					data-flx="auth.flow.auth-resource-identity.guild-badge"
				/>
			</span>
		),
		meta: (
			<Stats
				items={[
					{
						key: 'online',
						label: i18n._(ONLINE_COUNT_DESCRIPTOR, {formattedPresenceCount: formatCount(invite.presence_count ?? 0)}),
					},
					{
						key: 'members',
						label: (
							<MemberCount
								memberCount={memberCount}
								data-flx="auth.flow.auth-resource-identity.guild-identity.member-count"
							/>
						),
					},
				]}
				data-flx="auth.flow.auth-resource-identity.guild-stats"
			/>
		),
		aside,
	};
}

export function groupName(invite: Invite, inviterName: string | null): string {
	const name = invite.channel.name?.trim();
	if (name) return name;
	const members = (invite.channel.recipients ?? []).map((recipient) => recipient.username);
	if (members.length > 0)
		return formatList(members, {locale: getFormattingLocale(), style: 'long', type: 'conjunction'});
	return inviterName ?? '';
}

export function inviteIdentity(i18n: I18n, invite: Invite, code: string, preferLogin: boolean): AuthStepIdentity {
	const aside = deepLink(code, 'invite', preferLogin);
	if (!isGroupDmInvite(invite)) return guildIdentity(i18n, invite, aside);
	const inviter = invite.inviter;
	const inviterName = inviter ? NicknameUtils.getDisplayName(inviter) : null;
	return {
		media: (
			<GlyphTile tone="group" data-flx="auth.flow.auth-resource-identity.group-tile">
				<UsersThreeIcon weight="fill" data-flx="auth.flow.auth-resource-identity.group-icon" />
			</GlyphTile>
		),
		eyebrow:
			inviterName === null
				? i18n._(INVITED_TO_GROUP_DESCRIPTOR)
				: i18n._(INVITED_TO_GROUP_BY_DESCRIPTOR, {inviter: inviterName}),
		title: <bdi data-flx="auth.flow.auth-resource-identity.invite-identity.bdi">{groupName(invite, inviterName)}</bdi>,
		meta: (
			<Stats
				items={[
					{
						key: 'members',
						label: (
							<MemberCount
								memberCount={invite.member_count ?? 0}
								data-flx="auth.flow.auth-resource-identity.invite-identity.member-count"
							/>
						),
					},
				]}
				data-flx="auth.flow.auth-resource-identity.group-stats"
			/>
		),
		aside,
	};
}

export function guildInviteIdentity(i18n: I18n, invite: GuildInvite, code: string, preferLogin: boolean) {
	return guildIdentity(i18n, invite, deepLink(code, 'invite', preferLogin));
}

export function giftIdentity(i18n: I18n, gift: Gift, preferLogin: boolean): AuthStepIdentity {
	const sender = gift.created_by ? NicknameUtils.getDisplayName(gift.created_by) : null;
	return {
		media: (
			<GlyphTile tone="gift" data-flx="auth.flow.auth-resource-identity.gift-tile">
				<GiftIcon weight="fill" data-flx="auth.flow.auth-resource-identity.gift-icon" />
			</GlyphTile>
		),
		eyebrow: sender ? i18n._(GIFT_FROM_DESCRIPTOR, {sender}) : i18n._(GIFT_RECEIVED_DESCRIPTOR),
		title: getPremiumGiftDurationText(i18n, gift),
		meta: null,
		aside: deepLink(gift.code, 'gift', preferLogin),
	};
}

export function themeIdentity(i18n: I18n, id: string, preferLogin: boolean): AuthStepIdentity {
	return {
		media: (
			<GlyphTile tone="theme" data-flx="auth.flow.auth-resource-identity.theme-tile">
				<PaletteIcon weight="fill" data-flx="auth.flow.auth-resource-identity.theme-icon" />
			</GlyphTile>
		),
		eyebrow: null,
		title: i18n._(THEME_TITLE_DESCRIPTOR),
		meta: null,
		aside: deepLink(id, 'theme', preferLogin),
	};
}
