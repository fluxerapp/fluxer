// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelHeaderIcon} from '@app/features/channel/components/channel_header_components/ChannelHeaderIcon';
import type {Channel} from '@app/features/channel/models/Channel';
import {JUMP_TO_ORIGINAL_POST_DESCRIPTOR} from '@app/features/forum/utils/ForumMessageDescriptors';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import {useLingui} from '@lingui/react/macro';
import {ArrowLineUpIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

export function jumpToOriginalPost(post: Channel): void {
	goToMessage(post.id, post.id);
}

export const JumpToOriginalPostButton = observer(({post}: {post: Channel}) => {
	const {i18n} = useLingui();
	return (
		<ChannelHeaderIcon
			icon={ArrowLineUpIcon}
			iconWeight="bold"
			label={i18n._(JUMP_TO_ORIGINAL_POST_DESCRIPTOR)}
			onClick={() => jumpToOriginalPost(post)}
			data-flx="forum.jump-to-original-post-button.channel-header-icon.jump-to-original-post"
		/>
	);
});
