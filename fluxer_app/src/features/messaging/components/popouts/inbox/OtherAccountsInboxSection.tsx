// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import AccountEngine from '@app/features/account_engine/state/AccountEngine';
import {SENSITIVE_MESSAGE_PREVIEW_DESCRIPTOR} from '@app/features/account_engine/state/AccountEngineMessages';
import {SkeletonCircle} from '@app/features/app/components/skeleton/SkeletonCircle';
import {SkeletonLine} from '@app/features/app/components/skeleton/SkeletonLine';
import {runtimeInstanceKey} from '@app/features/app/state/InstanceSnapshotStore';
import {resolveAccountInstanceLabel} from '@app/features/auth/AccountDisplayUtils';
import {switcherAccounts} from '@app/features/auth/state/AccountSwitcherAccounts';
import Accounts from '@app/features/auth/state/Accounts';
import {isDesktopTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import TabsOtherAccounts from '@app/features/desktop_tabs/state/TabsOtherAccounts';
import {TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import OtherAccountsInbox from '@app/features/inbox/state/OtherAccountsInbox';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import styles from '@app/features/messaging/components/popouts/inbox/OtherAccountsInboxSection.module.css';
import MentionFeed from '@app/features/notification/state/MentionFeed';
import {renderPlaintextWithUserNames} from '@app/features/notification/utils/MessageNotificationPreview';
import {switchToOtherAccount} from '@app/features/search/commands/QuickSwitcherCommands';
import {
	OtherAccountAvatar,
	OtherAccountChannelIcon,
} from '@app/features/search/components/quick_switcher/OtherAccountAvatar';
import {accountChannelTitle} from '@app/features/search/state/QuickSwitcherAccountResults';
import {
	accountsSpanSeveralInstances,
	otherAccountDisplayName,
} from '@app/features/search/state/QuickSwitcherOtherAccounts';
import {AvatarStack} from '@app/features/ui/avatars/AvatarStack';
import {Button} from '@app/features/ui/button/Button';
import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import {MentionBadge} from '@app/features/ui/components/MentionBadge';
import {MockAvatar} from '@app/features/ui/components/MockAvatar';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as AvatarUtils from '@app/features/user/utils/AvatarUtils';
import {getDefaultAvatarURLForIndex} from '@app/features/user/utils/AvatarUtils';
import {formatNameForStreamerMode} from '@app/features/user/utils/NicknameUtils';
import {ME} from '@fluxer/constants/src/AppConstants';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import type {
	AccountEngineAccountActivity,
	AccountEngineChannelActivity,
	AccountEngineMention,
} from '@fluxer/desktop_ipc/src/AccountEngineContract';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CaretDownIcon, CheckIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {reaction} from 'mobx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useId, useMemo, useRef, useState} from 'react';

const OTHER_ACCOUNTS_DESCRIPTOR = msg({
	message: 'Other accounts',
	comment: 'Heading of the inbox section that lists unread channels and mentions on the other signed-in accounts.',
});
const MENTIONS_ON_ACCOUNTS_DESCRIPTOR = msg({
	message:
		'{mentionCount, plural, one {# mention} other {# mentions}} on {accountCount, plural, one {# other account} other {# other accounts}}',
	comment:
		'Summary in the inbox for the other signed-in accounts. mentionCount is the total number of mentions and accountCount is how many other accounts have mentions.',
});
const UNREAD_ON_ACCOUNTS_DESCRIPTOR = msg({
	message: 'Unread messages on {accountCount, plural, one {# other account} other {# other accounts}}',
	comment:
		'Summary in the inbox when the other signed-in accounts have unread messages but no mentions. accountCount is how many other accounts have activity.',
});
const SHOW_OTHER_ACCOUNTS_DESCRIPTOR = msg({
	message: 'Show activity on other accounts',
	comment: 'Accessible label for the button that expands the other accounts section in the inbox.',
});
const HIDE_OTHER_ACCOUNTS_DESCRIPTOR = msg({
	message: 'Hide activity on other accounts',
	comment: 'Accessible label for the button that collapses the other accounts section in the inbox.',
});
const SWITCH_DESCRIPTOR = msg({
	message: 'Switch',
	comment: 'Button in the inbox that switches to another signed-in account.',
});
const SWITCH_TO_ACCOUNT_DESCRIPTOR = msg({
	message: 'Switch to {accountName}',
	comment: 'Accessible label for the switch button in the inbox. accountName is the account display name.',
});
const MARK_AS_READ_DESCRIPTOR = msg({
	message: 'Mark as read',
	comment: 'Tooltip and accessible label for the button that marks a channel on another account as read.',
});
const MARK_CHANNEL_AS_READ_DESCRIPTOR = msg({
	message: 'Mark {channelName} as read on {accountName}',
	comment:
		'Accessible label for marking a channel on another account as read. channelName is the channel name and accountName is the account display name.',
});
const OPEN_CHANNEL_DESCRIPTOR = msg({
	message: '{channelName} in {communityName} on {accountName}',
	comment:
		'Accessible label for an inbox row that opens a channel on another account. channelName, communityName and accountName are names.',
});
const OPEN_DM_DESCRIPTOR = msg({
	message: '{channelName} on {accountName}',
	comment:
		'Accessible label for an inbox row that opens a direct message on another account. channelName is the conversation name and accountName is the account display name.',
});
const MENTION_COUNT_DESCRIPTOR = msg({
	message: '{mentionCount, plural, one {# mention} other {# mentions}}',
	comment: 'Accessible label suffix for the mention count on an inbox row for another account.',
});
const UNREAD_MESSAGES_DESCRIPTOR = msg({
	message: 'Unread messages',
	comment: 'Accessible label suffix on an inbox row for another account with unread messages and no mentions.',
});
const RECENT_MENTIONS_DESCRIPTOR = msg({
	message: 'Recent mentions',
	comment: 'Small heading above the newest mentions of another account in the inbox.',
});
const OPEN_MENTION_DESCRIPTOR = msg({
	message: 'Mention from {authorName} in {channelName} on {accountName}',
	comment:
		'Accessible label for an inbox row that opens a mention on another account. authorName, channelName and accountName are names.',
});
const CHANNEL_IN_COMMUNITY_DESCRIPTOR = msg({
	message: '{channelName} · {communityName}',
	comment:
		'Context under a mention from another account in the inbox. channelName is the channel name and communityName is the community name. Keep the middle dot between the two names.',
});
const MENTIONS_FAILED_DESCRIPTOR = msg({
	message: "Couldn't load this account's mentions.",
	comment: 'Shown in the inbox under another signed-in account when its recent mentions could not be loaded.',
});
const MENTIONS_PARTIAL_DESCRIPTOR = msg({
	message: "This account's own mention filters hide some mentions here.",
	comment:
		'Shown in the inbox under another signed-in account when that account filters out @everyone, role or community mentions that this inbox would show.',
});
const DIRECT_MESSAGE_DESCRIPTOR = msg({
	message: 'Direct message',
	comment: 'Context shown under a mention from a direct message on another account in the inbox.',
});

const COLLAPSED_AVATAR_LIMIT = 5;
const ACCOUNTS_CHANGED_RELOAD_DELAY_MS = 300;
const PENDING_MENTIONS_RETRY_DELAY_MS = 1000;
const PENDING_MENTIONS_RETRY_LIMIT = 5;
const ROW_SELECTOR = '[data-other-accounts-row]';
const GROUPS_SELECTOR = '[data-other-accounts-groups]';

function closeInboxAndSwitch(accountKey: string, redirectAfterSwitch?: string): void {
	PopoutCommands.close();
	void switchToOtherAccount(accountKey, redirectAfterSwitch);
}

function channelRoute(channel: {guildId: string | null; channelId: string}): string {
	return Routes.guildChannel(channel.guildId ?? ME, channel.channelId);
}

function isDirectChannelType(type: number | null): boolean {
	return type === ChannelTypes.DM || type === ChannelTypes.GROUP_DM;
}

function mentionAvatarURL(accountKey: string, mention: AccountEngineMention): string {
	const instance = Accounts.getAccount(accountKey)?.instance ?? null;
	const instanceKey = instance == null ? null : runtimeInstanceKey(instance);
	const author = {id: mention.author.id, avatar: mention.author.avatar};
	try {
		if (instance?.mediaEndpoint && instanceKey != null) {
			return AvatarUtils.getUserAvatarURLForInstance(
				author,
				{mediaEndpoint: instance.mediaEndpoint, instanceKey},
				false,
				48,
			);
		}
		return AvatarUtils.getUserAvatarURL({id: author.id, avatar: null}, false, 48);
	} catch {
		return getDefaultAvatarURLForIndex(0);
	}
}

function mentionPreview(mention: AccountEngineMention, i18n: I18n): string {
	if (mention.gated) return i18n._(SENSITIVE_MESSAGE_PREVIEW_DESCRIPTOR);
	if (mention.content.length === 0) return '';
	return renderPlaintextWithUserNames(
		mention.content,
		MarkdownContext.STANDARD_WITHOUT_JUMBO,
		mention.mentionedUserNames,
		{
			channelId: mention.channelId,
			preserveMarkdown: true,
			hideSpoilers: true,
			includeEmojiNames: true,
			resolveFromStores: false,
			i18n,
		},
	);
}

async function markAsRead(accountKey: string, channel: AccountEngineChannelActivity): Promise<void> {
	if (!(await OtherAccountsInbox.markAsRead(accountKey, channel))) await OtherAccountsInbox.load();
}

function moveRowFocus(event: React.KeyboardEvent<HTMLElement>): void {
	if (event.key !== 'ArrowDown' && event.key !== 'ArrowUp' && event.key !== 'Home' && event.key !== 'End') return;
	const container = event.currentTarget.closest(GROUPS_SELECTOR);
	if (container == null) return;
	const rows = Array.from(container.querySelectorAll<HTMLElement>(ROW_SELECTOR));
	if (rows.length === 0) return;
	const current = rows.indexOf(event.currentTarget);
	let next: number;
	if (event.key === 'Home') next = 0;
	else if (event.key === 'End') next = rows.length - 1;
	else if (current === -1) next = 0;
	else next = Math.min(rows.length - 1, Math.max(0, current + (event.key === 'ArrowDown' ? 1 : -1)));
	event.preventDefault();
	rows[next]?.focus();
}

function accountGroupLabel(
	accountKey: string,
	showHost: boolean,
	i18n: I18n,
): {readonly name: string; readonly host: string | null} | null {
	const tabsAccount = TabsOtherAccounts.getAccount(accountKey);
	if (tabsAccount !== null) {
		return {name: formatNameForStreamerMode(tabsAccount.displayName), host: showHost ? tabsAccount.host : null};
	}
	const account = Accounts.getAccount(accountKey);
	if (account == null) return null;
	return {
		name: otherAccountDisplayName(account, i18n),
		host: showHost ? resolveAccountInstanceLabel(account) : null,
	};
}

interface AccountGroupProps {
	activity: AccountEngineAccountActivity;
	showHost: boolean;
	loading: boolean;
	pendingStalled: boolean;
	onRetryMentions: () => void;
}

const LoadingRow = () => (
	<li className={styles.loadingRow} aria-hidden="true" data-flx="messaging.inbox.other-accounts.loading-row">
		<SkeletonCircle size="2rem" data-flx="messaging.inbox.other-accounts.loading-row.skeleton-circle" />
		<span className={styles.loadingText} data-flx="messaging.inbox.other-accounts.loading-row.loading-text">
			<SkeletonLine width="45%" data-flx="messaging.inbox.other-accounts.loading-row.skeleton-line" />
			<SkeletonLine width="80%" data-flx="messaging.inbox.other-accounts.loading-row.skeleton-line--2" />
		</span>
	</li>
);

const ChannelRow = observer(
	({
		accountKey,
		accountName,
		channel,
	}: {
		accountKey: string;
		accountName: string;
		channel: AccountEngineChannelActivity;
	}) => {
		const {i18n} = useLingui();
		const title = accountChannelTitle(channel, i18n);
		const communityName = isDirectChannelType(channel.type) ? null : channel.guildName;
		const label = [
			communityName == null
				? i18n._(OPEN_DM_DESCRIPTOR, {channelName: title, accountName})
				: i18n._(OPEN_CHANNEL_DESCRIPTOR, {channelName: title, communityName, accountName}),
			channel.mentionCount > 0
				? i18n._(MENTION_COUNT_DESCRIPTOR, {mentionCount: channel.mentionCount})
				: i18n._(UNREAD_MESSAGES_DESCRIPTOR),
		].join(', ');
		const markLabel = i18n._(MARK_CHANNEL_AS_READ_DESCRIPTOR, {channelName: title, accountName});
		return (
			<li className={styles.row} data-flx="messaging.inbox.other-accounts.channel-row">
				<FocusRing offset={-2} data-flx="messaging.inbox.other-accounts.channel-row.focus-ring">
					<button
						type="button"
						className={styles.rowButton}
						aria-label={label}
						onClick={() => closeInboxAndSwitch(accountKey, channelRoute(channel))}
						onKeyDown={moveRowFocus}
						data-other-accounts-row=""
						data-flx="messaging.inbox.other-accounts.channel-row.jump"
					>
						<OtherAccountChannelIcon
							accountKey={accountKey}
							channelType={channel.type}
							highlighted
							data-flx="messaging.inbox.other-accounts.channel-row.icon"
						/>
						<span className={styles.rowText} data-flx="messaging.inbox.other-accounts.channel-row.text">
							<span className={styles.rowTitle} dir="auto" data-flx="messaging.inbox.other-accounts.channel-row.title">
								{title}
							</span>
							{communityName != null && (
								<span
									className={styles.rowSubtitle}
									dir="auto"
									data-flx="messaging.inbox.other-accounts.channel-row.subtitle"
								>
									{communityName}
								</span>
							)}
						</span>
						{channel.mentionCount > 0 ? (
							<MentionBadge
								mentionCount={channel.mentionCount}
								size="small"
								data-flx="messaging.inbox.other-accounts.channel-row.mention-badge"
							/>
						) : (
							<span
								className={styles.unreadDot}
								aria-hidden="true"
								data-flx="messaging.inbox.other-accounts.channel-row.unread-dot"
							/>
						)}
					</button>
				</FocusRing>
				<FocusRing offset={-2} data-flx="messaging.inbox.other-accounts.channel-row.mark-read.focus-ring">
					<Tooltip
						text={i18n._(MARK_AS_READ_DESCRIPTOR)}
						position="top"
						data-flx="messaging.inbox.other-accounts.channel-row.tooltip"
					>
						<button
							type="button"
							className={styles.iconButton}
							aria-label={markLabel}
							disabled={channel.lastMessageId == null}
							onClick={() => void markAsRead(accountKey, channel)}
							data-flx="messaging.inbox.other-accounts.channel-row.mark-read"
						>
							<CheckIcon
								weight="bold"
								className={styles.icon}
								data-flx="messaging.inbox.other-accounts.channel-row.check-icon"
							/>
						</button>
					</Tooltip>
				</FocusRing>
			</li>
		);
	},
);

const MentionRow = ({
	accountKey,
	accountName,
	mention,
}: {
	accountKey: string;
	accountName: string;
	mention: AccountEngineMention;
}) => {
	const {i18n} = useLingui();
	const authorName = formatNameForStreamerMode(mention.author.globalName ?? mention.author.username);
	const channelName =
		mention.channelName ?? (isDirectChannelType(mention.channelType) ? i18n._(DIRECT_MESSAGE_DESCRIPTOR) : accountName);
	const context =
		mention.guildName == null
			? channelName
			: i18n._(CHANNEL_IN_COMMUNITY_DESCRIPTOR, {channelName, communityName: mention.guildName});
	const preview = useMemo(() => mentionPreview(mention, i18n), [mention, i18n]);
	const avatarUrl = useMemo(() => mentionAvatarURL(accountKey, mention), [accountKey, mention]);
	return (
		<li className={styles.mention} data-flx="messaging.inbox.other-accounts.mention-row">
			<FocusRing offset={-2} data-flx="messaging.inbox.other-accounts.mention-row.focus-ring">
				<button
					type="button"
					className={styles.mentionButton}
					aria-label={i18n._(OPEN_MENTION_DESCRIPTOR, {authorName, channelName, accountName})}
					onClick={() =>
						closeInboxAndSwitch(
							accountKey,
							Routes.channelMessage(mention.guildId ?? ME, mention.channelId, mention.messageId),
						)
					}
					onKeyDown={moveRowFocus}
					data-other-accounts-row=""
					data-flx="messaging.inbox.other-accounts.mention-row.jump"
				>
					<MockAvatar
						size={32}
						avatarUrl={avatarUrl}
						userTag={authorName}
						data-flx="messaging.inbox.other-accounts.mention-row.avatar"
					/>
					<span className={styles.mentionBody} data-flx="messaging.inbox.other-accounts.mention-row.body">
						<span className={styles.mentionMeta} data-flx="messaging.inbox.other-accounts.mention-row.meta">
							<span
								className={styles.mentionAuthor}
								dir="auto"
								data-flx="messaging.inbox.other-accounts.mention-row.author"
							>
								{authorName}
							</span>
							<span
								className={styles.mentionContext}
								dir="auto"
								data-flx="messaging.inbox.other-accounts.mention-row.context"
							>
								{context}
							</span>
						</span>
						{preview.length > 0 && (
							<span
								className={styles.mentionPreview}
								dir="auto"
								data-flx="messaging.inbox.other-accounts.mention-row.preview"
							>
								{preview}
							</span>
						)}
					</span>
				</button>
			</FocusRing>
		</li>
	);
};

const AccountGroup = observer(({activity, showHost, loading, pendingStalled, onRetryMentions}: AccountGroupProps) => {
	const {i18n} = useLingui();
	const headingId = useId();
	const label = accountGroupLabel(activity.accountKey, showHost, i18n);
	if (label === null) return null;
	const accountName = label.name;
	const host = label.host;
	const channels = OtherAccountsInbox.visibleChannels(activity);
	const answer = TabsOtherAccounts.getAccount(activity.accountKey)?.answer ?? null;
	const mentionsPending = answer?.mentionsPending === true;
	const mentionsFailed =
		activity.mentions.length === 0 && (answer?.mentionsFailed === true || (mentionsPending && pendingStalled));
	const mentionsPartial = answer?.mentionsPartial === true;
	const headerMentionCount =
		!isDesktopTabsActive() || channels.length > 0 || activity.mentions.length > 0
			? 0
			: (TabsOtherAccounts.getAccount(activity.accountKey)?.mentions ??
				AccountEngine.getMentionCount(activity.accountKey));
	return (
		<section className={styles.group} aria-labelledby={headingId} data-flx="messaging.inbox.other-accounts.group">
			<div className={styles.groupHeader} data-flx="messaging.inbox.other-accounts.group.header">
				<OtherAccountAvatar
					accountKey={activity.accountKey}
					size={24}
					data-flx="messaging.inbox.other-accounts.group.avatar"
				/>
				<h3 id={headingId} className={styles.groupTitle} data-flx="messaging.inbox.other-accounts.group.title">
					<span className={styles.groupName} dir="auto" data-flx="messaging.inbox.other-accounts.group.name">
						{accountName}
					</span>
					{host != null && (
						<span className={styles.groupHost} dir="auto" data-flx="messaging.inbox.other-accounts.group.host">
							{host}
						</span>
					)}
				</h3>
				{headerMentionCount > 0 && (
					<MentionBadge
						mentionCount={headerMentionCount}
						size="small"
						data-flx="messaging.inbox.other-accounts.group.mention-badge"
					/>
				)}
				<Button
					variant="secondary"
					small
					compact
					aria-label={i18n._(SWITCH_TO_ACCOUNT_DESCRIPTOR, {accountName})}
					onClick={() => closeInboxAndSwitch(activity.accountKey)}
					data-flx="messaging.inbox.other-accounts.group.switch"
				>
					{i18n._(SWITCH_DESCRIPTOR)}
				</Button>
			</div>
			{channels.length > 0 && (
				<ul className={styles.rows} data-flx="messaging.inbox.other-accounts.group.rows">
					{channels.map((channel) => (
						<ChannelRow
							key={channel.channelId}
							accountKey={activity.accountKey}
							accountName={accountName}
							channel={channel}
							data-flx="messaging.inbox.other-accounts.group.channel-row"
						/>
					))}
				</ul>
			)}
			{(loading || mentionsPending) && !mentionsFailed && activity.mentions.length === 0 && (
				<ul className={styles.rows} aria-hidden="true" data-flx="messaging.inbox.other-accounts.group.loading">
					<LoadingRow data-flx="messaging.inbox.other-accounts.group.loading-row" />
				</ul>
			)}
			{mentionsFailed && !loading && (
				<div className={styles.notice} data-flx="messaging.inbox.other-accounts.group.mentions-failed">
					<span className={styles.noticeText} data-flx="messaging.inbox.other-accounts.group.mentions-failed.text">
						{i18n._(MENTIONS_FAILED_DESCRIPTOR)}
					</span>
					<Button
						variant="secondary"
						small
						compact
						onClick={onRetryMentions}
						data-flx="messaging.inbox.other-accounts.group.mentions-failed.retry"
					>
						{i18n._(TRY_AGAIN_DESCRIPTOR)}
					</Button>
				</div>
			)}
			{mentionsPartial && (
				<div className={styles.notice} data-flx="messaging.inbox.other-accounts.group.mentions-partial">
					<span className={styles.noticeText} data-flx="messaging.inbox.other-accounts.group.mentions-partial.text">
						{i18n._(MENTIONS_PARTIAL_DESCRIPTOR)}
					</span>
				</div>
			)}
			{activity.mentions.length > 0 && (
				<>
					<div className={styles.subheading} data-flx="messaging.inbox.other-accounts.group.mentions-heading">
						{i18n._(RECENT_MENTIONS_DESCRIPTOR)}
					</div>
					<ul className={styles.rows} data-flx="messaging.inbox.other-accounts.group.mentions">
						{activity.mentions.map((mention) => (
							<MentionRow
								key={mention.messageId}
								accountKey={activity.accountKey}
								accountName={accountName}
								mention={mention}
								data-flx="messaging.inbox.other-accounts.group.mention-row"
							/>
						))}
					</ul>
				</>
			)}
		</section>
	);
});

export const OtherAccountsInboxSection = observer(() => {
	const {i18n} = useLingui();
	const regionId = useId();
	const tabs = isDesktopTabsActive();
	const available = tabs || AccountEngine.available;
	const activityKeys = tabs
		? TabsOtherAccounts.withActivity.map((account) => account.railId)
		: AccountEngine.otherAccountsWithActivity.map((summary) => summary.accountKey);
	const collapsed = OtherAccountsInbox.collapsed;
	const isVisible = available && activityKeys.length > 0;
	const pendingRetries = useRef(0);
	const [pendingStalled, setPendingStalled] = useState(false);
	const handleRetryMentions = useCallback(() => {
		pendingRetries.current = 0;
		setPendingStalled(false);
		void OtherAccountsInbox.load();
	}, []);
	useEffect(() => {
		if (!tabs) return;
		TabsOtherAccounts.refreshAccounts();
		pendingRetries.current = 0;
		let retryTimer: ReturnType<typeof setTimeout> | null = null;
		const disposers = [
			reaction(
				() => {
					const filters = MentionFeed.getFilters();
					return `${filters.includeEveryone}:${filters.includeRoles}`;
				},
				() => void OtherAccountsInbox.load(),
				{fireImmediately: true},
			),
			reaction(
				() => TabsOtherAccounts.revision,
				() => void OtherAccountsInbox.load(),
				{delay: ACCOUNTS_CHANGED_RELOAD_DELAY_MS},
			),
			reaction(
				() => (OtherAccountsInbox.loading ? null : TabsOtherAccounts.mentionsPending),
				(pending) => {
					if (pending === null || retryTimer !== null) return;
					if (!pending) {
						pendingRetries.current = 0;
						setPendingStalled(false);
						return;
					}
					if (pendingRetries.current >= PENDING_MENTIONS_RETRY_LIMIT) {
						setPendingStalled(true);
						return;
					}
					pendingRetries.current += 1;
					retryTimer = setTimeout(() => {
						retryTimer = null;
						void OtherAccountsInbox.load();
					}, PENDING_MENTIONS_RETRY_DELAY_MS);
				},
				{fireImmediately: true},
			),
		];
		return () => {
			for (const dispose of disposers) dispose();
			if (retryTimer !== null) clearTimeout(retryTimer);
			OtherAccountsInbox.reset();
		};
	}, [tabs]);
	useEffect(() => {
		if (tabs || !isVisible || collapsed) return;
		const dispose = reaction(
			() =>
				Array.from(AccountEngine.summaries.values(), (summary) => `${summary.accountKey}:${summary.revision}`).join(
					'|',
				),
			() => void OtherAccountsInbox.load(),
			{fireImmediately: true},
		);
		return () => {
			dispose();
			OtherAccountsInbox.reset();
		};
	}, [tabs, isVisible, collapsed]);
	const handleToggle = useCallback(() => OtherAccountsInbox.toggleCollapsed(), []);
	if (!isVisible) return null;
	const mentionCount = tabs ? TabsOtherAccounts.mentionCount : AccountEngine.otherAccountsMentionCount;
	const summaryText =
		mentionCount > 0
			? i18n._(MENTIONS_ON_ACCOUNTS_DESCRIPTOR, {
					mentionCount,
					accountCount: tabs
						? TabsOtherAccounts.accountsWithMentionsCount
						: AccountEngine.otherAccountsWithMentionsCount,
				})
			: i18n._(UNREAD_ON_ACCOUNTS_DESCRIPTOR, {accountCount: activityKeys.length});
	const showHost = tabs ? TabsOtherAccounts.spanSeveralHosts : accountsSpanSeveralInstances(switcherAccounts());
	const activityByKey = new Map(OtherAccountsInbox.visibleAccounts.map((entry) => [entry.accountKey, entry]));
	const loadedKeys = new Set(OtherAccountsInbox.activity.map((entry) => entry.accountKey));
	const groups = tabs
		? activityKeys.map(
				(accountKey): AccountEngineAccountActivity =>
					activityByKey.get(accountKey) ?? {accountKey, channels: [], totalChannelCount: 0, mentions: []},
			)
		: activityKeys
				.map((accountKey) => activityByKey.get(accountKey))
				.filter((entry): entry is AccountEngineAccountActivity => entry != null);
	return (
		<section
			className={styles.section}
			aria-label={i18n._(OTHER_ACCOUNTS_DESCRIPTOR)}
			data-flx="messaging.inbox.other-accounts.section"
		>
			<FocusRing offset={-2} data-flx="messaging.inbox.other-accounts.summary.focus-ring">
				<button
					type="button"
					className={styles.summary}
					aria-expanded={!collapsed}
					aria-controls={regionId}
					aria-label={`${summaryText}. ${i18n._(collapsed ? SHOW_OTHER_ACCOUNTS_DESCRIPTOR : HIDE_OTHER_ACCOUNTS_DESCRIPTOR)}`}
					onClick={handleToggle}
					data-flx="messaging.inbox.other-accounts.summary.toggle"
				>
					<span className={styles.stack} aria-hidden="true" data-flx="messaging.inbox.other-accounts.summary.stack">
						<AvatarStack
							size={24}
							maxVisible={COLLAPSED_AVATAR_LIMIT}
							className={styles.stackAvatars}
							data-flx="messaging.inbox.other-accounts.summary.avatar-stack"
						>
							{activityKeys.map((accountKey) => (
								<OtherAccountAvatar
									key={accountKey}
									accountKey={accountKey}
									size={24}
									data-flx="messaging.inbox.other-accounts.summary.stack-avatar"
								/>
							))}
						</AvatarStack>
					</span>
					<span className={styles.summaryText} data-flx="messaging.inbox.other-accounts.summary.text">
						{summaryText}
					</span>
					<CaretDownIcon
						weight="bold"
						className={clsx(styles.caret, collapsed && styles.caretCollapsed)}
						data-flx="messaging.inbox.other-accounts.summary.caret"
					/>
				</button>
			</FocusRing>
			{!collapsed && (
				<div
					id={regionId}
					className={styles.groups}
					data-other-accounts-groups=""
					data-flx="messaging.inbox.other-accounts.groups"
				>
					{groups.map((activity) => (
						<AccountGroup
							key={activity.accountKey}
							activity={activity}
							showHost={showHost}
							loading={tabs && OtherAccountsInbox.loading && !loadedKeys.has(activity.accountKey)}
							pendingStalled={pendingStalled}
							onRetryMentions={handleRetryMentions}
							data-flx="messaging.inbox.other-accounts.group"
						/>
					))}
				</div>
			)}
		</section>
	);
});
