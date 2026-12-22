// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MessageID} from '@app/api/BrandedTypes';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {ensureTextChannel, isOperationDisabled} from '@app/api/channel/services/message/MessageHelpers';
import {assertThreadInteractionAllowed} from '@app/api/channel/services/thread/ThreadInteractionGuards';
import type {User} from '@app/api/models/User';
import {assertAccountNotLimited} from '@app/api/user/AccountLimit';
import {assertGuildMemberCanCommunicate} from '@app/api/utils/GuildCommunicationUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {GuildOperations} from '@fluxer/constants/src/GuildConstants';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';

export async function assertMessageHistoryAccess(
	authChannel: AuthenticatedChannel,
	messageId: MessageID,
): Promise<void> {
	const {guild, hasPermission} = authChannel;
	if (!guild) return;
	if (await hasPermission(Permissions.READ_MESSAGE_HISTORY)) return;
	const cutoff = guild.message_history_cutoff;
	if (!cutoff || snowflakeToDate(messageId).getTime() < new Date(cutoff).getTime()) {
		throw new UnknownMessageError();
	}
}

export async function assertCanInteractWithMessage({
	authChannel,
	messageId,
	operation,
	user,
}: {
	authChannel: AuthenticatedChannel;
	messageId: MessageID;
	operation: ValueOf<typeof GuildOperations>;
	user: User | null;
}): Promise<void> {
	ensureTextChannel(authChannel.channel);
	assertThreadInteractionAllowed(authChannel, 'react');
	assertGuildMemberCanCommunicate(authChannel.member);
	await assertMessageHistoryAccess(authChannel, messageId);
	if (isOperationDisabled(authChannel.guild, operation)) {
		throw new FeatureTemporarilyDisabledError();
	}
	if (user) assertAccountNotLimited(user);
}
