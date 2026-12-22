// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/GuildsLayout.module.css';
import {SkeletonLine} from '@app/features/app/components/skeleton/SkeletonLine';
import type {SidebarStageLine, SidebarVoiceRow} from '@app/features/app/hooks/useSidebarVoiceSummary';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {GuildBadge} from '@app/features/guild/components/GuildBadge';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildCounts} from '@app/features/guild/state/GuildCount';
import {formatNumber} from '@app/features/i18n/utils/IntlCache';
import type {KeyCombo} from '@app/features/input/state/InputKeybind';
import {AvatarStack} from '@app/features/ui/avatars/AvatarStack';
import {KeybindHint} from '@app/features/ui/keybind_hint/KeybindHint';
import type {User} from '@app/features/user/models/User';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {
	STAGE_AUDIENCE_COUNT_DESCRIPTOR,
	STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR,
	STAGE_SPEAKING_COUNT_DESCRIPTOR,
	STAGE_TWO_SPEAKERS_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {flxElementClassName} from '@app/lib/react';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {BellSlashIcon, HeadphonesIcon, MicrophoneIcon, MonitorPlayIcon} from '@phosphor-icons/react';
import type React from 'react';

const INVITES_PAUSED_RAID_TOOLTIP_DESCRIPTOR = msg({
	message: 'Invites are paused after a suspected raid',
	comment: 'Community sidebar tooltip shown while invites are paused after a suspected raid.',
});
const INVITES_PAUSED_MANUAL_TOOLTIP_DESCRIPTOR = msg({
	message: 'Invites are currently paused in this community',
	comment: 'Short label in the sidebar navigation guild list item.',
});
const ONLINE_MEMBER_COUNT_DESCRIPTOR = msg({
	message: '{onlineCount} online',
	comment: 'Community tooltip stat showing how many members are currently online.',
});
const ONLINE_COUNT_LOADING_LABEL_DESCRIPTOR = msg({
	message: 'online',
	comment: 'Community tooltip stat label shown next to a loading skeleton while the online count is loading.',
});
const TOTAL_MEMBER_COUNT_DESCRIPTOR = msg({
	message: '{memberCount} {rawMemberCount, plural, one {member} other {members}}',
	comment:
		'Community tooltip stat showing the total member count. memberCount is already localized for display; rawMemberCount controls plural grammar.',
});
const MEMBER_COUNT_LOADING_LABEL_DESCRIPTOR = msg({
	message: 'members',
	comment: 'Community tooltip stat label shown next to a loading skeleton while the member count is loading.',
});

const ONLINE_COUNT_SKELETON_WIDTH = '2.125rem';
const MEMBER_COUNT_SKELETON_WIDTH = '2.5rem';
const COUNT_SKELETON_HEIGHT = '0.6875rem';

interface GuildListItemTooltipProps {
	readonly guild: Guild;
	readonly canManageGuild: boolean;
	readonly isMuted: boolean;
	readonly mutedText: string | null;
	readonly guildCounts: GuildCounts | null;
	readonly formattingLocale: string;
	readonly voiceRows: ReadonlyArray<SidebarVoiceRow>;
	readonly stageLines: ReadonlyArray<SidebarStageLine>;
	readonly navigationKeybind: KeyCombo | null;
}

function VoiceRow({guildId, row}: {readonly guildId: string; readonly row: SidebarVoiceRow}) {
	let icon: React.ReactNode = (
		<ChannelIcon
			channel={{type: ChannelTypes.GUILD_VOICE}}
			className={styles.guildVoiceIcon}
			data-flx="app.sidebar-nav.guild-list-item-tooltip.voice-row.guild-voice-icon"
		/>
	);
	if (row.key === 'stage') {
		icon = (
			<ChannelIcon
				channel={{type: ChannelTypes.GUILD_STAGE_VOICE}}
				className={styles.guildVoiceIcon}
				data-flx="app.sidebar-nav.guild-list-item-tooltip.voice-row.guild-stage-icon"
			/>
		);
	}
	if (row.key === 'screenshare') {
		icon = (
			<MonitorPlayIcon
				weight="bold"
				className={styles.guildVoiceIcon}
				data-flx="app.sidebar-nav.guild-list-item-tooltip.voice-row.guild-voice-icon--2"
			/>
		);
	}
	return (
		<flx-app-guild-list-item-voice-info
			className={flxElementClassName(styles.guildVoiceInfo)}
			data-flx="app.sidebar-nav.guild-list-item-tooltip.voice-row.guild-voice-info"
		>
			{icon}
			<AvatarStack
				users={row.users}
				size={28}
				maxVisible={3}
				className={styles.guildVoiceAvatarStack}
				guildId={guildId}
				channelId={null}
				enableProfileModal={true}
				showTooltips={true}
				remainingContent={null}
				data-flx="app.sidebar-nav.guild-list-item-tooltip.voice-row.guild-voice-avatar-stack"
			/>
		</flx-app-guild-list-item-voice-info>
	);
}

function stageLineSpeakerNames(i18n: I18n, speakers: ReadonlyArray<User>, guildId: string, channelId: string): string {
	const name = (user: User) => NicknameUtils.getNickname(user, guildId, channelId);
	const [first, second] = speakers;
	if (!first) return '';
	if (!second) return name(first);
	if (speakers.length === 2) return i18n._(STAGE_TWO_SPEAKERS_DESCRIPTOR, {first: name(first), second: name(second)});
	return i18n._(STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR, {name: name(first), count: speakers.length - 1});
}

function StageLine({guildId, line}: {readonly guildId: string; readonly line: SidebarStageLine}) {
	const {i18n} = useLingui();
	const speakerCount = line.speakers.length;
	return (
		<flx-app-guild-list-item-stage-info
			className={flxElementClassName(styles.guildStageInfo)}
			data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.guild-stage-info"
		>
			<span className={styles.guildStageRow} data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.title-row">
				<ChannelIcon
					channel={{type: ChannelTypes.GUILD_STAGE_VOICE}}
					className={styles.guildStageIcon}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.guild-stage-icon"
				/>
				<span className={styles.guildStageTitle} data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.title">
					{line.title}
				</span>
			</span>
			{speakerCount > 0 && (
				<span
					className={styles.guildStageRow}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.speaker-row"
				>
					<AvatarStack
						users={line.speakers}
						size={16}
						maxVisible={3}
						className={styles.guildVoiceAvatarStack}
						guildId={guildId}
						channelId={line.channelId}
						enableProfileModal={true}
						showTooltips={true}
						remainingContent={null}
						data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.speaker-avatar-stack"
					/>
					<span
						className={styles.guildStageSpeakers}
						data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.speaker-names"
					>
						{stageLineSpeakerNames(i18n, line.speakers, guildId, line.channelId)}
					</span>
				</span>
			)}
			{(speakerCount > 0 || line.listenerCount > 0) && (
				<span className={styles.guildStageCounts} data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.counts">
					{speakerCount > 0 && (
						<span
							className={styles.guildStageCount}
							data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.speaker-count"
						>
							<MicrophoneIcon
								weight="fill"
								aria-hidden={true}
								className={styles.guildStageCountIcon}
								data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.speaker-count-icon"
							/>
							{i18n._(STAGE_SPEAKING_COUNT_DESCRIPTOR, {count: speakerCount})}
						</span>
					)}
					{line.listenerCount > 0 && (
						<span
							className={styles.guildStageCount}
							data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.listener-count"
						>
							<HeadphonesIcon
								weight="fill"
								aria-hidden={true}
								className={styles.guildStageCountIcon}
								data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line.listener-count-icon"
							/>
							{i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: line.listenerCount})}
						</span>
					)}
				</span>
			)}
		</flx-app-guild-list-item-stage-info>
	);
}

export function GuildListItemTooltip({
	guild,
	canManageGuild,
	isMuted,
	mutedText,
	guildCounts,
	formattingLocale,
	voiceRows,
	stageLines,
	navigationKeybind,
}: GuildListItemTooltipProps) {
	const {i18n} = useLingui();
	const renderOnlineCount = (): React.ReactNode => {
		if (guildCounts == null) {
			return (
				<span
					className={styles.guildTooltipStatText}
					aria-hidden="true"
					data-flx="app.sidebar-nav.guild-list-item-tooltip.render-online-count.guild-tooltip-stat-text"
				>
					<SkeletonLine
						width={ONLINE_COUNT_SKELETON_WIDTH}
						height={COUNT_SKELETON_HEIGHT}
						data-flx="app.sidebar-nav.guild-list-item-tooltip.render-online-count.skeleton-line"
					/>
					<span data-flx="app.sidebar-nav.guild-list-item-tooltip.render-online-count.span">
						{i18n._(ONLINE_COUNT_LOADING_LABEL_DESCRIPTOR)}
					</span>
				</span>
			);
		}
		return (
			<span
				className={styles.guildTooltipStatText}
				data-flx="app.sidebar-nav.guild-list-item-tooltip.render-online-count.guild-tooltip-stat-text--2"
			>
				{i18n._(ONLINE_MEMBER_COUNT_DESCRIPTOR, {
					onlineCount: formatNumber(guildCounts.onlineCount, formattingLocale),
				})}
			</span>
		);
	};
	const renderMemberCount = (): React.ReactNode => {
		if (guildCounts == null) {
			return (
				<span
					className={styles.guildTooltipStatText}
					aria-hidden="true"
					data-flx="app.sidebar-nav.guild-list-item-tooltip.render-member-count.guild-tooltip-stat-text"
				>
					<SkeletonLine
						width={MEMBER_COUNT_SKELETON_WIDTH}
						height={COUNT_SKELETON_HEIGHT}
						data-flx="app.sidebar-nav.guild-list-item-tooltip.render-member-count.skeleton-line"
					/>
					<span data-flx="app.sidebar-nav.guild-list-item-tooltip.render-member-count.span">
						{i18n._(MEMBER_COUNT_LOADING_LABEL_DESCRIPTOR)}
					</span>
				</span>
			);
		}
		return (
			<span
				className={styles.guildTooltipStatText}
				data-flx="app.sidebar-nav.guild-list-item-tooltip.render-member-count.guild-tooltip-stat-text--2"
			>
				{i18n._(TOTAL_MEMBER_COUNT_DESCRIPTOR, {
					memberCount: formatNumber(guildCounts.memberCount, formattingLocale),
					rawMemberCount: guildCounts.memberCount,
				})}
			</span>
		);
	};
	let invitesPausedMessage: string | null = null;
	if (canManageGuild && guild.features.has(GuildFeatures.INVITES_DISABLED)) {
		if (guild.features.has(GuildFeatures.RAID_DETECTED)) {
			invitesPausedMessage = i18n._(INVITES_PAUSED_RAID_TOOLTIP_DESCRIPTOR);
		} else {
			invitesPausedMessage = i18n._(INVITES_PAUSED_MANUAL_TOOLTIP_DESCRIPTOR);
		}
	}
	return (
		<flx-app-guild-list-item-tooltip
			className={flxElementClassName(styles.guildTooltipContainer, styles.guildTooltipFixedWidth)}
			data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-container"
		>
			<flx-app-guild-list-item-tooltip-header
				className={flxElementClassName(styles.guildTooltipHeader)}
				data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-header"
			>
				<GuildBadge
					features={guild.features}
					badgeIds={guild.badgeIds}
					visibleCustomBadges={2}
					showTooltip={false}
					onLightSurface
					data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-badge"
				/>
				<span className={styles.guildTooltipName} data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-name">
					{guild.name}
				</span>
			</flx-app-guild-list-item-tooltip-header>
			{guild.unavailable && (
				<span
					className={styles.guildTooltipMessage}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-message"
				>
					<Trans>Something went wrong. We're working on it.</Trans>
				</span>
			)}
			{invitesPausedMessage != null && (
				<span
					className={styles.guildTooltipMessage}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-message--2"
				>
					{invitesPausedMessage}
				</span>
			)}
			{isMuted && (
				<flx-app-guild-list-item-muted-info
					className={flxElementClassName(styles.guildMutedInfo)}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-muted-info"
				>
					<BellSlashIcon
						weight="fill"
						className={styles.guildMutedIcon}
						data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-muted-icon"
					/>
					<span className={styles.guildMutedText} data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-muted-text">
						{mutedText}
					</span>
				</flx-app-guild-list-item-muted-info>
			)}
			<flx-app-guild-list-item-tooltip-stats
				className={flxElementClassName(styles.guildTooltipStats)}
				aria-busy={guildCounts == null}
				data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-stats"
			>
				<flx-app-guild-list-item-tooltip-stat
					className={flxElementClassName(styles.guildTooltipStat)}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-stat"
				>
					<flx-app-guild-list-item-stat-dot
						className={flxElementClassName(styles.guildTooltipStatDot, styles.guildTooltipStatDotOnline)}
						data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-stat-dot"
					/>
					{renderOnlineCount()}
				</flx-app-guild-list-item-tooltip-stat>
				<flx-app-guild-list-item-tooltip-stat
					className={flxElementClassName(styles.guildTooltipStat)}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-stat--2"
				>
					<flx-app-guild-list-item-stat-dot
						className={flxElementClassName(styles.guildTooltipStatDot, styles.guildTooltipStatDotMembers)}
						data-flx="app.sidebar-nav.guild-list-item-tooltip.guild-tooltip-stat-dot--2"
					/>
					{renderMemberCount()}
				</flx-app-guild-list-item-tooltip-stat>
			</flx-app-guild-list-item-tooltip-stats>
			{stageLines.map((line) => (
				<StageLine
					key={line.channelId}
					guildId={guild.id}
					line={line}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.stage-line"
				/>
			))}
			{voiceRows.map((row) => (
				<VoiceRow
					key={row.key}
					guildId={guild.id}
					row={row}
					data-flx="app.sidebar-nav.guild-list-item-tooltip.voice-row"
				/>
			))}
			{navigationKeybind != null && (
				<KeybindHint combo={navigationKeybind} data-flx="app.sidebar-nav.guild-list-item-tooltip.keybind-hint" />
			)}
		</flx-app-guild-list-item-tooltip>
	);
}
