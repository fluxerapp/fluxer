// SPDX-License-Identifier: AGPL-3.0-or-later

import * as LinkChannelCommands from '@app/features/channel/commands/LinkChannelCommands';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {PreloadableUserPopout} from '@app/features/channel/components/PreloadableUserPopout';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import {locationTabLinkProps} from '@app/features/desktop_tabs/utils/OpenInLocationTab';
import {openSelfAssignableRolesPage} from '@app/features/guild/commands/SelfAssignableRoleCommands';
import Guilds from '@app/features/guild/state/Guilds';
import {shouldShowSelfAssignableRolesEntry} from '@app/features/guild/utils/SelfAssignableRoles';
import {ROLES_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {isKeyboardActivationKey} from '@app/features/input/utils/KeyboardUtils';
import {MentionLabel} from '@app/features/messaging/components/markdown/renderers/MentionLabel';
import type {RendererProps} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import {channelTabRoute} from '@app/features/messaging/utils/InAppLinkUtils';
import {MentionKind} from '@app/features/messaging/utils/markdown/parser/Enums';
import type {MentionNode} from '@app/features/messaging/utils/markdown/parser/Nodes';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import SelectedGuild from '@app/features/navigation/state/SelectedGuild';
import markupStyles from '@app/features/theme/styles/Markup.module.css';
import mentionRendererStyles from '@app/features/theme/styles/MentionRenderer.module.css';
import * as ColorUtils from '@app/features/theme/utils/ColorUtils';
import {
	openThreadFromEvent,
	preventShiftSelection,
	type ThreadOpenEvent,
} from '@app/features/threads/commands/ThreadNavigation';
import {ThreadContextMenu} from '@app/features/threads/components/ThreadContextMenu';
import ChannelThreads from '@app/features/threads/state/ChannelThreads';
import ThreadGuilds from '@app/features/threads/state/ThreadGuilds';
import {ChannelContextMenu} from '@app/features/ui/action_menu/ChannelContextMenu';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useContextMenuTrigger} from '@app/features/ui/hooks/useContextMenuTrigger';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {ChannelTypes, isGuildVoiceLikeChannelType} from '@fluxer/constants/src/ChannelConstants';
import {msg} from '@lingui/core/macro';
import {ShieldIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const UNKNOWN_ROLE_DESCRIPTOR = msg({
	message: 'Unknown role',
	comment: 'Short label in the messaging mention renderer. Keep it concise.',
});
const UNKNOWN_CHANNEL_DESCRIPTOR = msg({
	message: 'unknown-channel',
	comment: 'Short label in the messaging mention renderer. Keep it concise.',
});
const CHANNEL_LINK_DESCRIPTOR = msg({
	message: 'channel link',
	comment: 'Short label in the messaging mention renderer. Keep it concise.',
});
const ROLES_PAGE_LINK_DESCRIPTOR = msg({
	message: 'roles page link',
	comment:
		'Screen reader description of a clickable mention in a message that opens the community Roles page, where members pick roles for themselves. Keep it concise and lowercase, like "channel link".',
});
const UNKNOWN_MENTION_DESCRIPTOR = msg({message: 'unknown-mention'});

function isMentionableThreadFeatureChannel(channel: Channel): boolean {
	if (!ThreadGuilds.isActive(channel.guildId)) return false;
	if (channel.isThread()) return ChannelThreads.getThread(channel.id) != null;
	return channel.isThreadOnly();
}

interface InteractiveMentionProps {
	readonly roleDescription: string;
	readonly onActivate: (event: React.MouseEvent<HTMLElement> | React.KeyboardEvent<HTMLElement>) => void;
	readonly menuOpen?: boolean;
	readonly onMouseDown?: React.MouseEventHandler<HTMLElement>;
	readonly onContextMenu?: React.MouseEventHandler<HTMLElement>;
	readonly tabRoute?: string | null;
	readonly children: React.ReactNode;
}

function InteractiveMention({
	roleDescription,
	onActivate,
	menuOpen,
	onMouseDown,
	onContextMenu,
	tabRoute,
	children,
}: InteractiveMentionProps): React.ReactElement {
	return (
		<FocusRing offset={-2} data-flx="messaging.markdown.renderers.mention-renderer.interactive-mention.focus-ring">
			<span
				role="button"
				tabIndex={0}
				className={clsx(markupStyles.mention, markupStyles.interactive)}
				aria-haspopup={menuOpen === undefined ? undefined : 'menu'}
				aria-expanded={menuOpen}
				aria-roledescription={roleDescription}
				onMouseDown={onMouseDown}
				{...locationTabLinkProps(tabRoute)}
				onClick={(event) => {
					event.stopPropagation();
					onActivate(event);
				}}
				onKeyDown={(event) => {
					if (!isKeyboardActivationKey(event.key)) return;
					event.preventDefault();
					event.stopPropagation();
					onActivate(event);
				}}
				onContextMenu={onContextMenu}
				data-flx="messaging.markdown.renderers.mention-renderer.interactive-mention.button.stop-propagation"
			>
				{children}
			</span>
		</FocusRing>
	);
}

interface InteractiveChannelMentionProps {
	channel: Channel;
	roleDescription: string;
}

function InteractiveChannelMention({channel, roleDescription}: InteractiveChannelMentionProps): React.ReactElement {
	const {isOpen, withTracking} = useContextMenuTrigger();
	const activate = (event: ThreadOpenEvent) => {
		if (LinkChannelCommands.openLinkChannel(channel)) {
			return;
		}
		const guildId = channel.guildId;
		if (guildId == null) {
			throw new Error('Interactive channel mentions must belong to a guild');
		}
		if (channel.isThread()) {
			openThreadFromEvent(channel, event);
			return;
		}
		NavigationCommands.selectChannel(guildId, channel.id);
	};
	return (
		<InteractiveMention
			roleDescription={roleDescription}
			onActivate={activate}
			tabRoute={channelTabRoute(channel)}
			menuOpen={isOpen}
			onMouseDown={channel.isThread() ? preventShiftSelection : undefined}
			onContextMenu={(event) => {
				event.preventDefault();
				event.stopPropagation();
				ContextMenuCommands.openFromEvent(
					event,
					({onClose}) =>
						channel.isThread() ? (
							<ThreadContextMenu
								thread={channel}
								onClose={onClose}
								data-flx="messaging.markdown.renderers.mention-renderer.thread-context-menu"
							/>
						) : (
							<ChannelContextMenu
								channel={channel}
								onClose={onClose}
								data-flx="messaging.markdown.renderers.mention-renderer.channel-context-menu"
							/>
						),
					withTracking(),
				);
			}}
			data-flx="messaging.markdown.renderers.mention-renderer.interactive-channel-mention.interactive-mention.prevent-shift-selection"
		>
			<MentionLabel
				icon={
					<ChannelIcon
						channel={channel}
						className={mentionRendererStyles.channelIcon}
						data-flx="messaging.markdown.renderers.mention-renderer.interactive-channel-mention.channel-icon"
					/>
				}
				data-flx="messaging.markdown.renderers.mention-renderer.interactive-channel-mention.mention-label"
			>
				{channel.name}
			</MentionLabel>
		</InteractiveMention>
	);
}

interface RolesNavigationMentionProps {
	guildId: string | null;
	interactive: boolean;
	label: string;
	roleDescription: string;
}

const RolesNavigationMention = observer(function RolesNavigationMention({
	guildId,
	interactive,
	label,
	roleDescription,
}: RolesNavigationMentionProps): React.ReactElement {
	const guild = guildId == null ? null : Guilds.getGuild(guildId);
	const content = (
		<MentionLabel
			icon={
				<ShieldIcon
					weight="fill"
					className={mentionRendererStyles.channelIcon}
					data-flx="messaging.markdown.renderers.mention-renderer.roles-navigation-mention.shield-icon"
				/>
			}
			data-flx="messaging.markdown.renderers.mention-renderer.roles-navigation-mention.mention-label"
		>
			{label}
		</MentionLabel>
	);
	if (!interactive || guild == null || !shouldShowSelfAssignableRolesEntry(guild)) {
		return (
			<span
				className={markupStyles.mention}
				data-flx="messaging.markdown.renderers.mention-renderer.roles-navigation-mention.span"
			>
				{content}
			</span>
		);
	}
	return (
		<InteractiveMention
			roleDescription={roleDescription}
			onActivate={() => openSelfAssignableRolesPage(guild.id)}
			data-flx="messaging.markdown.renderers.mention-renderer.roles-navigation-mention.interactive-mention"
		>
			{content}
		</InteractiveMention>
	);
});

export const MentionRenderer = observer(function MentionRenderer({
	node,
	id,
	options,
}: RendererProps<MentionNode>): React.ReactElement {
	const {kind} = node;
	const {channelId} = options;
	const i18n = options.i18n!;
	const shouldDisableInteractions = options.disableInteractions === true;
	switch (kind.kind) {
		case MentionKind.User: {
			const user = kind.id ? Users.getUser(kind.id) : null;
			const channel = channelId ? Channels.getChannel(channelId) : undefined;
			const resolvedGuildId = channel?.guildId || options.guildId || '';
			const name = user ? NicknameUtils.getNickname(user, resolvedGuildId || null, channelId) : null;
			const genericMention = (
				<span key={id} className={markupStyles.mention} data-flx="messaging.markdown.renderers.mention-renderer.span">
					<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label">
						{`@${name || kind.id}`}
					</MentionLabel>
				</span>
			);
			if (!user) {
				return genericMention;
			}
			if (shouldDisableInteractions) {
				return (
					<span
						key={id}
						className={markupStyles.mention}
						data-flx="messaging.markdown.renderers.mention-renderer.span--2"
					>
						<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label--2">
							{`@${name || user.displayName}`}
						</MentionLabel>
					</span>
				);
			}
			return (
				<PreloadableUserPopout
					key={id}
					user={user}
					isWebhook={false}
					guildId={resolvedGuildId}
					position="right-start"
					data-flx="messaging.markdown.renderers.mention-renderer.preloadable-user-popout"
				>
					<FocusRing offset={-2} data-flx="messaging.markdown.renderers.mention-renderer.focus-ring">
						<span
							role="button"
							tabIndex={0}
							className={clsx(markupStyles.mention, markupStyles.interactive)}
							onClick={(e) => e.stopPropagation()}
							onKeyDown={(e) => {
								if (!isKeyboardActivationKey(e.key)) return;
								e.preventDefault();
								e.stopPropagation();
							}}
							data-flx="messaging.markdown.renderers.mention-renderer.button.stop-propagation"
						>
							<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label--3">
								{`@${name || user.displayName}`}
							</MentionLabel>
						</span>
					</FocusRing>
				</PreloadableUserPopout>
			);
		}
		case MentionKind.Role: {
			const channel = channelId ? Channels.getChannel(channelId) : null;
			const resolvedGuildId = channel?.guildId || options.guildId || SelectedGuild.selectedGuildId;
			const guild = resolvedGuildId != null ? Guilds.getGuild(resolvedGuildId) : null;
			const role = guild?.roles[kind.id];
			if (!role) {
				return (
					<span
						key={id}
						className={markupStyles.mention}
						data-flx="messaging.markdown.renderers.mention-renderer.span--3"
					>
						<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label--4">
							@{i18n._(UNKNOWN_ROLE_DESCRIPTOR)}
						</MentionLabel>
					</span>
				);
			}
			const style = role.color
				? ({
						'--mention-color': ColorUtils.int2rgb(role.color),
						backgroundColor: ColorUtils.int2rgba(role.color, 0.1),
						boxShadow: `inset 0 0 0 1px ${ColorUtils.int2rgba(role.color, 0.3)}`,
					} as React.CSSProperties)
				: undefined;
			return (
				<span
					key={id}
					className={markupStyles.mention}
					style={style}
					data-flx="messaging.markdown.renderers.mention-renderer.span--4"
				>
					<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label--5">
						@{role.name}
					</MentionLabel>
				</span>
			);
		}
		case MentionKind.Channel: {
			const fallbackMention = options.mentionChannels?.find((mention) => mention.id === kind.id);
			const unknownMention = (
				<span
					key={id}
					className={markupStyles.mention}
					data-flx="messaging.markdown.renderers.mention-renderer.span--5"
				>
					<MentionLabel
						icon=<ChannelIcon
							channel={{type: ChannelTypes.GUILD_TEXT}}
							className={mentionRendererStyles.channelIcon}
							data-flx="messaging.markdown.renderers.mention-renderer.channel-icon"
						/>
						data-flx="messaging.markdown.renderers.mention-renderer.mention-label--6"
					>
						{i18n._(UNKNOWN_CHANNEL_DESCRIPTOR)}
					</MentionLabel>
				</span>
			);
			const channel = Channels.getChannel(kind.id);
			if (!channel) {
				if (fallbackMention) {
					return (
						<span
							key={id}
							className={markupStyles.mention}
							data-flx="messaging.markdown.renderers.mention-renderer.span--6"
						>
							<MentionLabel
								icon=<ChannelIcon
									channel={fallbackMention}
									className={mentionRendererStyles.channelIcon}
									data-flx="messaging.markdown.renderers.mention-renderer.channel-icon--2"
								/>
								data-flx="messaging.markdown.renderers.mention-renderer.mention-label--7"
							>
								{fallbackMention.name}
							</MentionLabel>
						</span>
					);
				}
				return unknownMention;
			}
			if (channel.type === ChannelTypes.GUILD_CATEGORY) {
				return (
					<span key={id} data-flx="messaging.markdown.renderers.mention-renderer.span--7">
						#{channel.name}
					</span>
				);
			}
			if (
				channel.type !== ChannelTypes.GUILD_TEXT &&
				channel.type !== ChannelTypes.GUILD_ANNOUNCEMENT &&
				!isGuildVoiceLikeChannelType(channel.type) &&
				channel.type !== ChannelTypes.GUILD_LINK &&
				!isMentionableThreadFeatureChannel(channel)
			) {
				return unknownMention;
			}
			if (shouldDisableInteractions) {
				return (
					<span
						key={id}
						className={markupStyles.mention}
						data-flx="messaging.markdown.renderers.mention-renderer.span--8"
					>
						<MentionLabel
							icon=<ChannelIcon
								channel={channel}
								className={mentionRendererStyles.channelIcon}
								data-flx="messaging.markdown.renderers.mention-renderer.channel-icon--3"
							/>
							data-flx="messaging.markdown.renderers.mention-renderer.mention-label--8"
						>
							{channel.name}
						</MentionLabel>
					</span>
				);
			}
			return (
				<InteractiveChannelMention
					key={id}
					channel={channel}
					roleDescription={i18n._(CHANNEL_LINK_DESCRIPTOR)}
					data-flx="messaging.markdown.renderers.mention-renderer.interactive-channel-mention"
				/>
			);
		}
		case MentionKind.Everyone: {
			return (
				<span
					key={id}
					className={markupStyles.mention}
					data-flx="messaging.markdown.renderers.mention-renderer.span--9"
				>
					<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label--9">
						@everyone
					</MentionLabel>
				</span>
			);
		}
		case MentionKind.Here: {
			return (
				<span
					key={id}
					className={markupStyles.mention}
					data-flx="messaging.markdown.renderers.mention-renderer.span--10"
				>
					<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label--10">@here</MentionLabel>
				</span>
			);
		}
		case MentionKind.Command: {
			const {name, subcommandGroup, subcommand} = kind;
			const commandName = [
				`/${name}`,
				...(subcommandGroup ? [subcommandGroup] : []),
				...(subcommand ? [subcommand] : []),
			].join(' ');
			return (
				<span
					key={id}
					className={markupStyles.mention}
					data-flx="messaging.markdown.renderers.mention-renderer.span--11"
				>
					<MentionLabel data-flx="messaging.markdown.renderers.mention-renderer.mention-label--11">
						{commandName}
					</MentionLabel>
				</span>
			);
		}
		case MentionKind.GuildNavigation: {
			const channel = channelId ? Channels.getChannel(channelId) : undefined;
			return (
				<RolesNavigationMention
					key={id}
					guildId={channel?.guildId || options.guildId || null}
					interactive={!shouldDisableInteractions}
					label={i18n._(ROLES_DESCRIPTOR)}
					roleDescription={i18n._(ROLES_PAGE_LINK_DESCRIPTOR)}
					data-flx="messaging.markdown.renderers.mention-renderer.roles-navigation-mention"
				/>
			);
		}
		default:
			return (
				<span key={id} data-flx="messaging.markdown.renderers.mention-renderer.span--13">
					{`<${i18n._(UNKNOWN_MENTION_DESCRIPTOR)}>`}
				</span>
			);
	}
});
