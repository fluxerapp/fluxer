// SPDX-License-Identifier: AGPL-3.0-or-later

import {Divider} from '@app/features/channel/components/ChannelDivider';
import {resolveChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {Message as MessageComponent} from '@app/features/channel/components/ChannelMessage';
import {SearchResultMessageList} from '@app/features/channel/components/SearchResultMessageList';
import {SystemMessage} from '@app/features/channel/components/SystemMessage';
import {SystemMessageUsername} from '@app/features/channel/components/SystemMessageUsername';
import Channels from '@app/features/channel/state/Channels';
import {locationTabLinkProps} from '@app/features/desktop_tabs/utils/OpenInLocationTab';
import {useSystemMessageData} from '@app/features/messaging/hooks/useSystemMessageData';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import MessageReferences, {MessageReferenceState} from '@app/features/messaging/state/MessageReferences';
import {getCollapsedGroupVersion} from '@app/features/messaging/utils/MessageGroupingUtils';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import messageStyles from '@app/features/theme/styles/Message.module.css';
import {openThreadFromEvent, preventShiftSelection, threadRoute} from '@app/features/threads/commands/ThreadNavigation';
import styles from '@app/features/threads/components/ThreadSystemMessages.module.css';
import ChannelThreads from '@app/features/threads/state/ChannelThreads';
import * as D from '@app/features/threads/utils/ThreadMessageDescriptors';
import {ChannelTypes, MessagePreviewContext} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {TrashIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useCallback, useState} from 'react';

export const ThreadCreatedMessage = observer(({message}: {message: Message}) => {
	const {i18n} = useLingui();
	const {author, channel, guild} = useSystemMessageData(message);
	const threadId = message.messageReference?.channel_id ?? null;
	const thread = threadId ? ChannelThreads.getThread(threadId) : undefined;
	const threadName = thread?.name ?? message.content;
	const handleSeeAll = useCallback(() => {
		ComponentBus.dispatch('THREAD_BROWSER_OPEN');
	}, []);
	if (!channel) return null;
	const messageContent = (
		<>
			<SystemMessageUsername
				key={author.id}
				author={author}
				guild={guild}
				message={message}
				data-flx="threads.thread-created-message.system-message-username"
			/>{' '}
			<span data-flx="threads.thread-created-message.started">{i18n._(D.STARTED_A_THREAD_DESCRIPTOR)}</span>{' '}
			{thread ? (
				<button
					type="button"
					className={messageStyles.systemMessageLink}
					onMouseDown={preventShiftSelection}
					onClick={(event) => openThreadFromEvent(thread, event)}
					{...locationTabLinkProps(threadRoute(thread))}
					data-flx="threads.thread-created-message.system-message-link.open"
				>
					{threadName}
				</button>
			) : (
				<span className={styles.threadName} data-flx="threads.thread-created-message.thread-name">
					{threadName}
				</span>
			)}
			<span data-flx="threads.thread-created-message.separator">{'. '}</span>
			<button
				type="button"
				className={messageStyles.systemMessageLink}
				onClick={handleSeeAll}
				data-flx="threads.thread-created-message.system-message-link.see-all"
			>
				{i18n._(D.SEE_ALL_THREADS_DESCRIPTOR)}
			</button>
		</>
	);
	return (
		<SystemMessage
			icon={resolveChannelIcon({type: ChannelTypes.PUBLIC_THREAD})}
			iconWeight="fill"
			message={message}
			messageContent={messageContent}
			data-flx="threads.thread-created-message.system-message"
		/>
	);
});

function getShownStarter(message: Message) {
	const reference = message.messageReference;
	const resolution = MessageReferences.getMessageReference(reference?.channel_id ?? '', reference?.message_id ?? '');
	const parent = reference?.channel_id ? Channels.getChannel(reference.channel_id) : undefined;
	let starter = message.referencedMessage;
	if (resolution.state === MessageReferenceState.LOADED) {
		starter = resolution.message;
	} else if (resolution.state === MessageReferenceState.DELETED) {
		starter = null;
	}
	return starter && parent ? {starter, parent} : null;
}

export const ThreadStarterDivider = observer(({message}: {message: Message}) =>
	getShownStarter(message) ? <Divider spacing={8} data-flx="threads.thread-starter-divider.divider" /> : null,
);

export const ThreadStarterMessage = observer(({message}: {message: Message}) => {
	const {i18n} = useLingui();
	const [revealed, setRevealed] = useState(false);
	const shown = getShownStarter(message);
	if (shown) {
		const {starter, parent} = shown;
		return (
			<div className={styles.starter} data-flx="threads.thread-starter-message.starter">
				<SearchResultMessageList
					channel={parent}
					messages={[starter]}
					revealedGroupKeys={revealed ? new Set([starter.id]) : new Set()}
					onGroupRevealChange={(_groupKey, nextRevealed) => setRevealed(nextRevealed)}
					messagePreviewContext={MessagePreviewContext.LIST_POPOUT}
					collapsedGroupVersion={getCollapsedGroupVersion()}
					renderMessage={(starterMessage) => (
						<MessageComponent
							message={starterMessage}
							channel={parent}
							previewContext={MessagePreviewContext.LIST_POPOUT}
							data-flx="threads.thread-starter-message.message-component"
						/>
					)}
					data-flx="threads.thread-system-messages.thread-starter-message.search-result-message-list"
				/>
			</div>
		);
	}
	return (
		<div className={styles.starterDeleted} data-flx="threads.thread-starter-message.starter-deleted">
			<TrashIcon size={remFromPx(16)} data-flx="threads.thread-starter-message.trash-icon" />
			<span data-flx="threads.thread-starter-message.text">{i18n._(D.STARTER_MESSAGE_DELETED_DESCRIPTOR)}</span>
		</div>
	);
});
