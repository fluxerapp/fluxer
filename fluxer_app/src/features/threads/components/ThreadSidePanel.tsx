// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelChatLayout} from '@app/features/channel/components/ChannelChatLayout';
import headerStyles from '@app/features/channel/components/ChannelHeader.module.css';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {Messages} from '@app/features/channel/components/ChannelMessages';
import {ChannelHeaderIcon} from '@app/features/channel/components/channel_header_components/ChannelHeaderIcon';
import {
	ChannelPinsButton,
	PINNED_MESSAGES_DESCRIPTOR,
} from '@app/features/channel/components/channel_header_components/ChannelPinsButton';
import {
	clickOverflowSlot,
	isOverflowSlotHidden,
} from '@app/features/channel/components/channel_header_components/HeaderOverflow';
import {MemberListContainer} from '@app/features/channel/components/MemberListContainer';
import type {Channel} from '@app/features/channel/models/Channel';
import {JumpToOriginalPostButton} from '@app/features/forum/components/JumpToOriginalPostButton';
import {getPostForum} from '@app/features/forum/utils/ForumChannelUtils';
import {
	BACK_DESCRIPTOR,
	CLOSE_DESCRIPTOR as D_CLOSE_THREAD_PANEL_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import Navigation from '@app/features/navigation/state/Navigation';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {closeThreadPanel, openThreadFullView} from '@app/features/threads/commands/ThreadNavigation';
import {ThreadComposerArea} from '@app/features/threads/components/ThreadComposerArea';
import {ThreadContextMenu} from '@app/features/threads/components/ThreadContextMenu';
import {ThreadCreatePane} from '@app/features/threads/components/ThreadCreatePane';
import {ThreadMembersList} from '@app/features/threads/components/ThreadMembersPanel';
import styles from '@app/features/threads/components/ThreadSidePanel.module.css';
import ChannelThreads from '@app/features/threads/state/ChannelThreads';
import ThreadGuilds from '@app/features/threads/state/ThreadGuilds';
import ThreadPanel from '@app/features/threads/state/ThreadPanel';
import ThreadPanelWidth from '@app/features/threads/state/ThreadPanelWidth';
import * as D from '@app/features/threads/utils/ThreadMessageDescriptors';
import {PinIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {usePopout} from '@app/features/ui/hooks/usePopout';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import type {MenuSheetItem} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import {SidePanelResizeHandle} from '@app/features/ui/resizable_pane/SidePanelResizeHandle';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {useLingui} from '@lingui/react/macro';
import {ArrowsOutSimpleIcon, DotsThreeIcon, UsersIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useRef} from 'react';

const ThreadMembersButton = observer(({thread}: {thread: Channel}) => {
	const {i18n} = useLingui();
	const {isOpen, openProps} = usePopout(`thread-members-${thread.id}`);
	return (
		<Popout
			{...openProps}
			position="bottom-end"
			render={() => (
				<div className={styles.membersPopout} data-flx="threads.thread-side-panel.members-popout">
					<MemberListContainer
						channelId={thread.id}
						className={styles.membersPopoutList}
						data-flx="threads.thread-side-panel.member-list-container"
					>
						<ThreadMembersList thread={thread} data-flx="threads.thread-side-panel.thread-members-list" />
					</MemberListContainer>
				</div>
			)}
			data-flx="threads.thread-side-panel.popout.members"
		>
			<ChannelHeaderIcon
				icon={UsersIcon}
				label={i18n._(D.THREAD_MEMBERS_DESCRIPTOR)}
				isSelected={isOpen}
				aria-haspopup={true}
				aria-expanded={isOpen}
				data-flx="threads.thread-side-panel.channel-header-icon.members"
			/>
		</Popout>
	);
});

const PanelHeader = observer(({thread, title}: {thread?: Channel; title: string}) => {
	const {i18n} = useLingui();
	const membersSlotRef = useRef<HTMLSpanElement>(null);
	const pinsSlotRef = useRef<HTMLSpanElement>(null);
	const handleMore = useCallback(
		(event: React.MouseEvent) => {
			if (!thread) return;
			const membersSlot = membersSlotRef.current;
			const pinsSlot = pinsSlotRef.current;
			ContextMenuCommands.openFromEvent(event, ({onClose}) => {
				const leadingItems: Array<MenuSheetItem> = [];
				if (isOverflowSlotHidden(membersSlot)) {
					leadingItems.push({
						icon: (
							<UsersIcon
								size={remFromPx(16)}
								weight="fill"
								data-flx="threads.thread-side-panel.panel-header.members-item-icon"
							/>
						),
						label: i18n._(D.THREAD_MEMBERS_DESCRIPTOR),
						onClick: () => {
							onClose();
							clickOverflowSlot(membersSlot);
						},
					});
				}
				if (isOverflowSlotHidden(pinsSlot)) {
					leadingItems.push({
						icon: <PinIcon data-flx="threads.thread-side-panel.panel-header.pins-item-icon" />,
						label: i18n._(PINNED_MESSAGES_DESCRIPTOR),
						onClick: () => {
							onClose();
							clickOverflowSlot(pinsSlot);
						},
					});
				}
				return (
					<ThreadContextMenu
						thread={thread}
						onClose={onClose}
						leadingItems={leadingItems}
						data-flx="threads.thread-side-panel.panel-header.thread-context-menu"
					/>
				);
			});
		},
		[thread, i18n],
	);
	const mobile = MobileLayout.enabled;
	const post = thread ? getPostForum(thread) !== undefined : false;
	return (
		<div className={styles.header} data-flx="threads.thread-side-panel.panel-header.header">
			{mobile && (
				<FocusRing offset={-2} data-flx="threads.thread-side-panel.panel-header.focus-ring">
					<button
						type="button"
						className={headerStyles.backButton}
						aria-label={i18n._(BACK_DESCRIPTOR)}
						onClick={closeThreadPanel}
						data-flx="threads.thread-side-panel.panel-header.back-button"
					>
						<ArrowLeftIcon
							className={headerStyles.backIconBold}
							weight="bold"
							data-flx="threads.thread-side-panel.panel-header.back-icon"
						/>
					</button>
				</FocusRing>
			)}
			{thread && (
				<ChannelIcon
					channel={thread}
					className={styles.headerIcon}
					data-flx="threads.thread-side-panel.panel-header.icon"
				/>
			)}
			<span className={styles.headerTitle} data-flx="threads.thread-side-panel.panel-header.title">
				{title}
			</span>
			<div
				className={clsx(styles.headerActions, !mobile && styles.headerActionsWithClose)}
				data-flx="threads.thread-side-panel.panel-header.actions"
			>
				{thread && !post && (
					<>
						<span
							ref={membersSlotRef}
							className={clsx(styles.overflowSlot, styles.keepMembers)}
							data-flx="threads.thread-side-panel.panel-header.overflow-slot.members"
						>
							<ThreadMembersButton
								thread={thread}
								data-flx="threads.thread-side-panel.panel-header.thread-members-button"
							/>
						</span>
						<span
							className={clsx(styles.overflowSlot, styles.keepFullView)}
							data-flx="threads.thread-side-panel.panel-header.overflow-slot.full-view"
						>
							<ChannelHeaderIcon
								icon={ArrowsOutSimpleIcon}
								label={i18n._(D.OPEN_FULL_VIEW_DESCRIPTOR)}
								onClick={() => openThreadFullView(thread)}
								data-flx="threads.thread-side-panel.panel-header.channel-header-icon.full-view"
							/>
						</span>
					</>
				)}
				{thread && post && (
					<JumpToOriginalPostButton
						post={thread}
						data-flx="threads.thread-side-panel.panel-header.jump-to-original-post-button"
					/>
				)}
				{thread && !mobile && (
					<span
						ref={pinsSlotRef}
						className={clsx(styles.overflowSlot, styles.keepPins)}
						data-flx="threads.thread-side-panel.panel-header.overflow-slot.pins"
					>
						<ChannelPinsButton channel={thread} data-flx="threads.thread-side-panel.panel-header.channel-pins-button" />
					</span>
				)}
				{thread && (
					<ChannelHeaderIcon
						icon={DotsThreeIcon}
						iconWeight="bold"
						label={i18n._(D.THREAD_SETTINGS_DESCRIPTOR)}
						onClick={handleMore}
						data-flx="threads.thread-side-panel.panel-header.channel-header-icon.more"
					/>
				)}
				{!mobile && (
					<ChannelHeaderIcon
						icon={XIcon}
						iconWeight="bold"
						label={i18n._(D_CLOSE_THREAD_PANEL_DESCRIPTOR)}
						onClick={closeThreadPanel}
						className={headerStyles.iconButtonDefault}
						data-flx="threads.thread-side-panel.panel-header.channel-header-icon.close"
					/>
				)}
			</div>
		</div>
	);
});

const ThreadChat = observer(({thread}: {thread: Channel}) => (
	<ChannelChatLayout
		messages={<Messages key={thread.id} channel={thread} data-flx="threads.thread-chat.messages" />}
		textarea={<ThreadComposerArea thread={thread} data-flx="threads.thread-chat.thread-composer-area" />}
		jumpSections={false}
		data-flx="threads.thread-chat.channel-chat-layout"
	/>
));

export function useThreadPanelState(parent: Channel | undefined): {
	thread: Channel | undefined;
	createMessageId: string | null | undefined;
} {
	if (!parent || !ThreadGuilds.isActive(parent.guildId)) return {thread: undefined, createMessageId: undefined};
	const openThreadId = Navigation.threadId;
	const thread = openThreadId ? ChannelThreads.getThread(openThreadId) : undefined;
	if (thread && thread.parentId === parent.id) return {thread, createMessageId: undefined};
	const target = ThreadPanel.getCreateTarget(parent.id);
	return {thread: undefined, createMessageId: target ? target.messageId : undefined};
}

const ThreadSidePanel = observer(({parent}: {parent: Channel}) => {
	const {i18n} = useLingui();
	const {thread, createMessageId} = useThreadPanelState(parent);
	if (!thread && createMessageId === undefined) return null;
	const mobile = MobileLayout.enabled;
	return (
		<aside
			className={styles.panel}
			style={mobile ? {width: '100%', maxWidth: '100%'} : {width: remFromPx(ThreadPanelWidth.width)}}
			aria-label={thread?.name ?? i18n._(D.NEW_THREAD_DESCRIPTOR)}
			data-jump-section="side-panel"
			data-flx="threads.thread-side-panel.panel"
		>
			{!mobile && (
				<SidePanelResizeHandle
					width={ThreadPanelWidth.width}
					onResize={ThreadPanelWidth.setWidth}
					data-flx="threads.thread-side-panel.resize-handle"
				/>
			)}
			<PanelHeader
				thread={thread}
				title={thread?.name ?? i18n._(D.NEW_THREAD_DESCRIPTOR)}
				data-flx="threads.thread-side-panel.panel-header"
			/>
			<div className={styles.content} data-flx="threads.thread-side-panel.content">
				{thread ? (
					<ThreadChat key={thread.id} thread={thread} data-flx="threads.thread-side-panel.thread-chat" />
				) : (
					<ThreadCreatePane
						key={`${parent.id}:${createMessageId ?? ''}`}
						parent={parent}
						messageId={createMessageId ?? null}
						data-flx="threads.thread-side-panel.thread-create-pane"
					/>
				)}
			</div>
		</aside>
	);
});

export const ThreadSplitView = observer(({parent, children}: {parent: Channel; children: React.ReactNode}) => {
	const {thread, createMessageId} = useThreadPanelState(parent);
	if (!ThreadGuilds.isActive(parent.guildId)) return <>{children}</>;
	const panelOpen = thread !== undefined || createMessageId !== undefined;
	if (panelOpen && MobileLayout.enabled) {
		return <ThreadSidePanel parent={parent} data-flx="threads.thread-split-view.thread-side-panel--mobile" />;
	}
	return (
		<div className={styles.split} data-flx="threads.thread-split-view.split">
			<div className={styles.splitMain} data-flx="threads.thread-split-view.split-main">
				{children}
			</div>
			{panelOpen && <ThreadSidePanel parent={parent} data-flx="threads.thread-split-view.thread-side-panel" />}
		</div>
	);
});
