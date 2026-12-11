// SPDX-License-Identifier: AGPL-3.0-or-later

import {useCountedSetItems, useCountedSetUsers} from '@app/features/messaging/hooks/useCountedSetStore';
import MessageReactions, {type FetchStatus} from '@app/features/messaging/state/MessageReactions';
import type {ReactionEmoji} from '@app/features/messaging/utils/ReactionUtils';
import type {User} from '@app/features/user/models/User';
import type {MessageReaction} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

interface ReactionUsersSnapshot {
	reactors: ReadonlyArray<User>;
	fetchStatus: FetchStatus;
	hasMore: boolean;
	initialFetchLimit: number;
}

export function useMessageReactions(messageId: string): ReadonlyArray<MessageReaction> {
	return useCountedSetItems(MessageReactions, messageId);
}

export function useReactionUsers(messageId: string, emoji: ReactionEmoji | null): ReactionUsersSnapshot {
	const {users, ...rest} = useCountedSetUsers(MessageReactions, messageId, emoji);
	return {reactors: users, ...rest};
}
