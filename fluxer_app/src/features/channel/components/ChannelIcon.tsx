// SPDX-License-Identifier: AGPL-3.0-or-later

import {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import Permission from '@app/features/permissions/state/Permission';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {AnnouncementChannelIcon} from '@app/features/ui/components/icons/AnnouncementChannelIcon';
import {EncryptedVoiceChannelIcon} from '@app/features/ui/components/icons/EncryptedVoiceChannelIcon';
import {ForumChannelIcon} from '@app/features/ui/components/icons/ForumChannelIcon';
import {LinkChannelIcon} from '@app/features/ui/components/icons/LinkChannelIcon';
import {LockedAnnouncementChannelIcon} from '@app/features/ui/components/icons/LockedAnnouncementChannelIcon';
import {LockedForumChannelIcon} from '@app/features/ui/components/icons/LockedForumChannelIcon';
import {LockedLinkChannelIcon} from '@app/features/ui/components/icons/LockedLinkChannelIcon';
import {LockedMediaChannelIcon} from '@app/features/ui/components/icons/LockedMediaChannelIcon';
import {LockedStageChannelIcon} from '@app/features/ui/components/icons/LockedStageChannelIcon';
import {LockedTextChannelIcon} from '@app/features/ui/components/icons/LockedTextChannelIcon';
import {LockedVoiceChannelIcon} from '@app/features/ui/components/icons/LockedVoiceChannelIcon';
import {MatureAnnouncementChannelIcon} from '@app/features/ui/components/icons/MatureAnnouncementChannelIcon';
import {MatureForumChannelIcon} from '@app/features/ui/components/icons/MatureForumChannelIcon';
import {MatureLinkChannelIcon} from '@app/features/ui/components/icons/MatureLinkChannelIcon';
import {MatureMediaChannelIcon} from '@app/features/ui/components/icons/MatureMediaChannelIcon';
import {MatureStageChannelIcon} from '@app/features/ui/components/icons/MatureStageChannelIcon';
import {MatureTextChannelIcon} from '@app/features/ui/components/icons/MatureTextChannelIcon';
import {MatureVoiceChannelIcon} from '@app/features/ui/components/icons/MatureVoiceChannelIcon';
import {MediaChannelIcon} from '@app/features/ui/components/icons/MediaChannelIcon';
import {PrivateThreadChannelIcon} from '@app/features/ui/components/icons/PrivateThreadChannelIcon';
import {StageChannelIcon} from '@app/features/ui/components/icons/StageChannelIcon';
import {TextChannelIcon} from '@app/features/ui/components/icons/TextChannelIcon';
import {ThreadChannelIcon} from '@app/features/ui/components/icons/ThreadChannelIcon';
import {VoiceChannelIcon} from '@app/features/ui/components/icons/VoiceChannelIcon';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {computeChannelE2EEStatus, hasFluxerVoiceStates} from '@app/features/voice/state/ChannelE2EEStatus';
import {ChannelTypes, isGuildVoiceLikeChannelType, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {AtIcon, CaretDownIcon, type Icon, type IconProps, NotePencilIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import React from 'react';

export type ChannelIconSize = 'xs' | 'sm' | 'md' | 'lg' | 'xl';

const SIZE_REM: Record<ChannelIconSize, string> = {xs: '0.75rem', sm: '1rem', md: '1.25rem', lg: '1.5rem', xl: '2rem'};

export interface ChannelIconSource {
	type: number;
	id?: string;
	nsfw?: boolean;
	guildId?: string | null;
	parentId?: string | null;
	permissionOverwrites?: Readonly<Record<string, {deny: bigint}>>;
}

export interface ChannelIconState {
	noConnect?: boolean;
	e2ee?: boolean;
	live?: boolean;
	archived?: boolean;
}

type ChannelGlyph = Icon;

const CategoryGlyph = React.forwardRef<SVGSVGElement, IconProps>((props, ref) => (
	<CaretDownIcon ref={ref} {...props} weight="bold" data-flx="channel.channel-icon.category-glyph" />
));

const PersonalNotesGlyph = React.forwardRef<SVGSVGElement, IconProps>((props, ref) => (
	<NotePencilIcon ref={ref} {...props} weight="fill" data-flx="channel.channel-icon.personal-notes-glyph" />
));

const DirectMessageGlyph = React.forwardRef<SVGSVGElement, IconProps>((props, ref) => (
	<AtIcon ref={ref} {...props} weight="fill" data-flx="channel.channel-icon.direct-message-glyph" />
));

function isRoleLocked(channel: ChannelIconSource): boolean {
	if (!channel.guildId || !channel.permissionOverwrites) return false;
	const overwrite = channel.permissionOverwrites[channel.guildId];
	if (!overwrite) return false;
	const deniesView = (overwrite.deny & Permissions.VIEW_CHANNEL) === Permissions.VIEW_CHANNEL;
	switch (channel.type) {
		case ChannelTypes.GUILD_VOICE:
		case ChannelTypes.GUILD_STAGE_VOICE:
			return deniesView || (overwrite.deny & Permissions.CONNECT) === Permissions.CONNECT;
		case ChannelTypes.GUILD_TEXT:
		case ChannelTypes.GUILD_ANNOUNCEMENT:
		case ChannelTypes.GUILD_FORUM:
		case ChannelTypes.GUILD_MEDIA:
		case ChannelTypes.GUILD_LINK:
			return deniesView;
		default:
			return false;
	}
}

function pick(channel: ChannelIconSource, base: ChannelGlyph, locked: ChannelGlyph, mature: ChannelGlyph) {
	if (channel.nsfw) return mature;
	if (isRoleLocked(channel)) return locked;
	return base;
}

function resolveParent(channel: ChannelIconSource): ChannelIconSource | null {
	if (!channel.parentId) return null;
	const parent = Channels.getChannel(channel.parentId);
	if (parent == null) return null;
	return parent.type === ChannelTypes.GUILD_FORUM || parent.type === ChannelTypes.GUILD_MEDIA ? parent : null;
}

export function resolveChannelIcon(channel: ChannelIconSource, state: ChannelIconState = {}): ChannelGlyph {
	switch (channel.type) {
		case ChannelTypes.GUILD_TEXT:
			return pick(channel, TextChannelIcon, LockedTextChannelIcon, MatureTextChannelIcon);
		case ChannelTypes.GUILD_ANNOUNCEMENT:
			return pick(channel, AnnouncementChannelIcon, LockedAnnouncementChannelIcon, MatureAnnouncementChannelIcon);
		case ChannelTypes.GUILD_VOICE:
			if (state.e2ee) return EncryptedVoiceChannelIcon;
			if (state.noConnect) return LockedVoiceChannelIcon;
			return pick(channel, VoiceChannelIcon, LockedVoiceChannelIcon, MatureVoiceChannelIcon);
		case ChannelTypes.GUILD_STAGE_VOICE:
			if (state.noConnect) return LockedStageChannelIcon;
			return pick(channel, StageChannelIcon, LockedStageChannelIcon, MatureStageChannelIcon);
		case ChannelTypes.GUILD_LINK:
			return pick(channel, LinkChannelIcon, LockedLinkChannelIcon, MatureLinkChannelIcon);
		case ChannelTypes.GUILD_FORUM:
			return pick(channel, ForumChannelIcon, LockedForumChannelIcon, MatureForumChannelIcon);
		case ChannelTypes.GUILD_MEDIA:
			return pick(channel, MediaChannelIcon, LockedMediaChannelIcon, MatureMediaChannelIcon);
		case ChannelTypes.GUILD_CATEGORY:
			return CategoryGlyph;
		case ChannelTypes.DM_PERSONAL_NOTES:
			return PersonalNotesGlyph;
		case ChannelTypes.DM:
		case ChannelTypes.GROUP_DM:
			return DirectMessageGlyph;
		case ChannelTypes.ANNOUNCEMENT_THREAD:
		case ChannelTypes.PUBLIC_THREAD:
		case ChannelTypes.PRIVATE_THREAD: {
			const parent = resolveParent(channel);
			if (parent) return resolveChannelIcon(parent);
			return channel.type === ChannelTypes.PRIVATE_THREAD ? PrivateThreadChannelIcon : ThreadChannelIcon;
		}
		default:
			return TextChannelIcon;
	}
}

function deriveState(channel: ChannelIconSource): ChannelIconState {
	if (!(channel instanceof Channel) || !isGuildVoiceLikeChannelType(channel.type)) return {};
	const guildId = channel.guildId ?? null;
	const connected = VoiceRuntime.connected && VoiceRuntime.channelId === channel.id;
	return {
		noConnect: !Permission.can(Permissions.CONNECT, channel),
		e2ee:
			connected &&
			!hasFluxerVoiceStates(guildId, channel.id) &&
			computeChannelE2EEStatus(guildId, channel.id) === 'encrypted',
	};
}

function stateColor(state: ChannelIconState): string | undefined {
	if (state.live) return 'var(--status-online)';
	if (state.archived) return 'var(--text-tertiary-muted)';
	return undefined;
}

function resolveGlyphSize(size: ChannelIconSize | number | string | undefined): string | undefined {
	if (typeof size === 'number') return remFromPx(size);
	if (size != null && Object.hasOwn(SIZE_REM, size)) return SIZE_REM[size as ChannelIconSize];
	return size;
}

interface ChannelIconProps {
	channel: ChannelIconSource;
	size?: ChannelIconSize | number | string;
	state?: ChannelIconState;
	className?: string;
	style?: React.CSSProperties;
	'data-flx'?: string;
}

export const ChannelIcon = observer(function ChannelIcon({
	channel,
	size,
	state,
	className,
	style,
	'data-flx': dataFlx = 'channel.channel-icon.icon',
}: ChannelIconProps) {
	const resolvedState = {...deriveState(channel), ...state};
	const Glyph = resolveChannelIcon(channel, resolvedState);
	const color = stateColor(resolvedState);
	return (
		<Glyph
			className={className}
			style={color ? {...style, color} : style}
			size={resolveGlyphSize(size)}
			aria-hidden={true}
			data-flx={dataFlx}
		/>
	);
});
