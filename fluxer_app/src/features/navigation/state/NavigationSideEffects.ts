// SPDX-License-Identifier: AGPL-3.0-or-later

import Initialization from '@app/features/app/state/Initialization';
import {ResettableStates} from '@app/features/app/state/ResettableStates';
import Channels from '@app/features/channel/state/Channels';
import {getPostForum} from '@app/features/forum/utils/ForumChannelUtils';
import Messages from '@app/features/messaging/state/MessagingMessages';
import LocationSplit from '@app/features/navigation/state/LocationSplit';
import Navigation from '@app/features/navigation/state/Navigation';
import {Logger} from '@app/features/platform/utils/AppLogger';
import ReadStates from '@app/features/read_state/state/ReadStates';
import {ensureThreadLoaded} from '@app/features/threads/commands/ThreadCommands';
import ThreadGuilds from '@app/features/threads/state/ThreadGuilds';
import ThreadPanel from '@app/features/threads/state/ThreadPanel';
import Notification from '@app/features/ui/state/Notification';
import {JumpTypes} from '@fluxer/constants/src/JumpConstants';
import {reaction} from 'mobx';

const logger = new Logger('NavigationSideEffects');

function isUnopenedPost(channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	return channel !== undefined && getPostForum(channel) !== undefined && ReadStates.ackMessageId(channelId) == null;
}

function selectChannelMessages(guildId: string | undefined, channelId: string, messageId: string | null): void {
	if (messageId == null && isUnopenedPost(channelId)) {
		Messages.setPendingJumpDispatch(channelId, {messageId: channelId, flash: false, jumpType: JumpTypes.INSTANT});
		Messages.handleChannelSelect({guildId, channelId, messageId: channelId});
		return;
	}
	Messages.handleChannelSelect({guildId, channelId, messageId: messageId ?? undefined});
}

class NavigationSideEffects {
	private lastChannelId: string | null = null;
	private lastMessageId: string | null = null;
	private lastThreadKey: string | null = null;
	private disposer: (() => void) | null = null;

	initialize(): void {
		if (this.disposer) return;
		const disposeRoute = reaction(
			() => ({
				guildId: Navigation.guildId,
				channelId: Navigation.channelId,
				messageId: Navigation.messageId,
				threadId: Navigation.threadId,
				threadMessageId: Navigation.threadMessageId,
				threadsActive: Navigation.threadId != null && ThreadGuilds.isActive(Navigation.guildId),
				stale: Initialization.isStale,
			}),
			({guildId, channelId, messageId, threadId, threadMessageId, threadsActive, stale}) => {
				if (stale) return;
				this.handleRouteChange(guildId, channelId, messageId);
				this.handleThreadRouteChange(guildId, threadsActive ? threadId : null, threadMessageId);
			},
			{fireImmediately: true},
		);
		const disposeSplit = reaction(
			() => ({channelId: LocationSplit.visibleChannelId, stale: Initialization.isStale}),
			({channelId, stale}) => {
				if (stale || channelId === null) return;
				Messages.handleChannelSelect({guildId: LocationSplit.visibleGuildId ?? undefined, channelId});
			},
		);
		this.disposer = () => {
			disposeRoute();
			disposeSplit();
		};
	}

	private handleRouteChange(guildId: string | null, channelId: string | null, messageId: string | null): void {
		const channelChanged = channelId !== this.lastChannelId;
		const messageChanged = messageId !== this.lastMessageId;
		if (!channelChanged && !messageChanged) return;
		this.lastChannelId = channelId;
		this.lastMessageId = messageId;
		const createTarget = ThreadPanel.createTarget;
		if (createTarget && createTarget.parentId !== channelId) {
			ThreadPanel.closeCreate();
		}
		if (!channelId) return;
		logger.debug(`Route change: guild=${guildId}, channel=${channelId}, message=${messageId}`);
		selectChannelMessages(guildId ?? undefined, channelId, messageId);
		Notification.handleChannelSelect({channelId});
	}

	reset(): void {
		this.lastChannelId = null;
		this.lastMessageId = null;
		this.lastThreadKey = null;
	}

	handleGatewayReady(): void {
		const {guildId, threadId, threadMessageId} = Navigation;
		if (Initialization.isStale || threadId == null || Channels.getChannel(threadId)) return;
		this.lastThreadKey = null;
		this.handleThreadRouteChange(guildId, ThreadGuilds.isActive(guildId) ? threadId : null, threadMessageId);
	}

	private handleThreadRouteChange(guildId: string | null, threadId: string | null, messageId: string | null): void {
		const key = threadId ? `${threadId}:${messageId ?? ''}` : null;
		if (key === this.lastThreadKey) return;
		this.lastThreadKey = key;
		if (!guildId || !threadId) return;
		void ensureThreadLoaded(guildId, threadId).then((loaded) => {
			if (!loaded || Navigation.threadId !== threadId) return;
			selectChannelMessages(guildId, threadId, messageId);
			Notification.handleChannelSelect({channelId: threadId});
		});
	}
}

const navigationSideEffects = new NavigationSideEffects();

ResettableStates.register(navigationSideEffects, () => navigationSideEffects.reset());

export default navigationSideEffects;
