// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	AccountGateBarrier,
	AccountLimitedBarrier,
	AccountTooNewBarrier,
	AnnouncementFollowBarrier,
	NotMemberLongEnoughBarrier,
	SendMessageDisabledBarrier,
} from '@app/features/channel/components/barriers/BarrierComponents';
import {ChannelTextarea} from '@app/features/channel/components/ChannelTextarea';
import {VerificationBarrier} from '@app/features/channel/components/VerificationBarrier';
import type {Channel} from '@app/features/channel/models/Channel';
import DeveloperOptions from '@app/features/devtools/state/DeveloperOptions';
import Guilds from '@app/features/guild/state/Guilds';
import GuildVerification from '@app/features/guild/state/GuildVerification';
import Permission from '@app/features/permissions/state/Permission';
import Users from '@app/features/user/state/Users';
import {canPerform} from '@app/features/user/utils/AccountGates';
import {AccountVerificationNeeds, TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {observer} from 'mobx-react-lite';

interface GuildChannelChatAreaProps {
	channel: Channel;
	inputSuppressed?: boolean;
}

const GuildChannelComposer = observer(function GuildChannelComposer({
	channel,
	inputSuppressed,
}: {
	channel: Channel;
	inputSuppressed: boolean;
}) {
	if (channel.type === ChannelTypes.GUILD_ANNOUNCEMENT && !Permission.can(Permissions.SEND_MESSAGES, channel)) {
		return (
			<AnnouncementFollowBarrier
				channel={channel}
				data-flx="channel.channel-view.guild-channel-view.render-composer.announcement-follow-barrier"
			/>
		);
	}
	return (
		<ChannelTextarea
			channel={channel}
			inputSuppressed={inputSuppressed}
			data-flx="channel.channel-view.guild-channel-view.render-composer.channel-textarea"
		/>
	);
});

export const GuildChannelChatArea = observer(function GuildChannelChatArea({
	channel,
	inputSuppressed = false,
}: GuildChannelChatAreaProps) {
	const guild = channel.guildId ? Guilds.getGuild(channel.guildId) : null;
	const passesVerification = channel.isPrivate() || GuildVerification.canAccessGuild(channel.guildId || '');
	if (guild?.visiting) return null;
	if (DeveloperOptions.mockVerificationBarrier !== 'none' && !channel.isPrivate()) {
		switch (DeveloperOptions.mockVerificationBarrier) {
			case 'unclaimed_account': {
				const gate = canPerform(null, TierGatedActions.MESSAGE);
				return gate.allowed ? null : (
					<AccountGateBarrier
						gate={gate}
						data-flx="channel.channel-view.guild-channel-view.render-chat-area.unclaimed-account-barrier"
					/>
				);
			}
			case 'unverified_email':
				return (
					<AccountGateBarrier
						gate={{action: TierGatedActions.GUILD_VERIFICATION, need: AccountVerificationNeeds.CONFIRM_EMAIL}}
						data-flx="channel.channel-view.guild-channel-view.render-chat-area.unverified-email-barrier"
					/>
				);
			case 'account_too_new':
				return (
					<AccountTooNewBarrier
						initialTimeRemaining={DeveloperOptions.mockBarrierTimeRemaining || 300000}
						data-flx="channel.channel-view.guild-channel-view.render-chat-area.account-too-new-barrier"
					/>
				);
			case 'not_member_long':
				return (
					<NotMemberLongEnoughBarrier
						initialTimeRemaining={DeveloperOptions.mockBarrierTimeRemaining || 600000}
						data-flx="channel.channel-view.guild-channel-view.render-chat-area.not-member-long-enough-barrier"
					/>
				);
			case 'account_limited':
				return (
					<AccountLimitedBarrier data-flx="channel.channel-view.guild-channel-view.render-chat-area.account-limited-barrier" />
				);
			case 'send_message_disabled':
				return (
					<SendMessageDisabledBarrier data-flx="channel.channel-view.guild-channel-view.render-chat-area.send-message-disabled-barrier" />
				);
			default:
				return passesVerification ? (
					<GuildChannelComposer
						channel={channel}
						inputSuppressed={inputSuppressed}
						data-flx="channel.channel-view.guild-channel-chat-area.guild-channel-composer"
					/>
				) : (
					<VerificationBarrier
						channel={channel}
						data-flx="channel.channel-view.guild-channel-view.render-chat-area.verification-barrier"
					/>
				);
		}
	}
	if (Users.currentUser?.accountLimited) {
		return (
			<AccountLimitedBarrier data-flx="channel.channel-view.guild-channel-view.render-chat-area.account-limited-barrier--2" />
		);
	}
	return passesVerification ? (
		<GuildChannelComposer
			channel={channel}
			inputSuppressed={inputSuppressed}
			data-flx="channel.channel-view.guild-channel-chat-area.guild-channel-composer--2"
		/>
	) : (
		<VerificationBarrier
			channel={channel}
			data-flx="channel.channel-view.guild-channel-view.render-chat-area.verification-barrier--2"
		/>
	);
});
