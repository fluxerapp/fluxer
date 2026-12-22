// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {LongPressable} from '@app/features/app/components/LongPressable';
import previewStyles from '@app/features/app/components/shared/MessagePreview.module.css';
import {SavedMessageMissingCard} from '@app/features/app/components/shared/SavedMessageMissingCard';
import {Message as MessageComponent} from '@app/features/channel/components/ChannelMessage';
import type {ChannelSourceGuild} from '@app/features/channel/components/ChannelSourcePreview';
import {Channel} from '@app/features/channel/models/Channel';
import {locationTabLinkProps} from '@app/features/desktop_tabs/utils/OpenInLocationTab';
import * as BookmarkCommands from '@app/features/favorites/commands/BookmarkCommands';
import {
	ADD_A_LABEL_DESCRIPTOR,
	COPY_TAKEN_ON_DESCRIPTOR,
	COULD_NOT_CHANGE_BOOKMARK_DESCRIPTOR,
	EDIT_LABEL_DESCRIPTOR,
	EDITED_AFTER_SAVE_DESCRIPTOR,
	FROM_ADULT_CHANNEL_DESCRIPTOR,
	NO_LONGER_AVAILABLE_DESCRIPTOR,
	POLL_DESCRIPTOR,
	SAVED_ON_DESCRIPTOR,
} from '@app/features/favorites/components/BookmarkMessages';
import styles from '@app/features/favorites/components/Bookmarks.module.css';
import {JUMP_TO_MESSAGE_DESCRIPTOR} from '@app/features/favorites/components/FavoritesMessages';
import type {BookmarkItem} from '@app/features/favorites/state/Bookmarks';
import {
	COPY_TEXT_DESCRIPTOR,
	JUMP_DESCRIPTOR,
	MORE_OPTIONS_DESCRIPTOR,
	REMOVE_BOOKMARK_DESCRIPTOR,
	REPORT_MESSAGE_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Message} from '@app/features/messaging/models/MessagingMessage';
import {
	AttachmentMediaDimensionsContext,
	type MediaDimensionConstraints,
} from '@app/features/messaging/utils/MediaDimensionConfig';
import {openReportMessageModal} from '@app/features/moderation/utils/ReportActionUtils';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Input} from '@app/features/ui/components/form/FormInput';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {MessagePreviewContext, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {FAVORITE_NAME_MAX_LENGTH} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {
	ChartBarHorizontalIcon,
	ChatTextIcon,
	CopyIcon,
	DotsThreeIcon,
	FlagIcon,
	PencilSimpleIcon,
	TagIcon,
	TrashIcon,
	WarningCircleIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useMemo, useState} from 'react';

const POPOUT_MEDIA_BOUNDS: MediaDimensionConstraints = {maxWidth: 256, maxHeight: 160};
const PAGE_MEDIA_BOUNDS: MediaDimensionConstraints = {maxWidth: 320, maxHeight: 200};
const MOBILE_MEDIA_BOUNDS: MediaDimensionConstraints = {maxWidth: 550, maxHeight: 160};

const readonlyBehaviorOverrides = {
	disableContextMenu: true,
	disableDoubleClick: true,
};

export type BookmarkAction = 'jump' | 'copy' | 'label' | 'report' | 'remove';

export function bookmarkActions(item: BookmarkItem): Array<BookmarkAction> {
	const actions: Array<BookmarkAction> = [];
	if (item.available) actions.push('jump');
	if (item.message && !item.content_hidden && item.message.content.length > 0) actions.push('copy');
	actions.push('label');
	if (item.snapshot === 'full' && !item.content_hidden) actions.push('report');
	actions.push('remove');
	return actions;
}

export function bookmarkChannel(item: BookmarkItem): Channel {
	return new Channel(
		{
			id: item.source.channel_id,
			guild_id: item.source.guild_id ?? undefined,
			type: item.origin.channel.type,
			name: item.origin.channel.name ?? undefined,
			topic: null,
			url: null,
			icon: null,
			owner_id: null,
			last_message_id: null,
			last_pin_timestamp: null,
			recipients: item.origin.recipients ?? undefined,
			parent_id: null,
			bitrate: null,
			user_limit: null,
			voice_connection_limit: null,
			rtc_region: null,
			nsfw: false,
			nsfw_override: null,
			content_warning_level: 0,
			content_warning_text: null,
			rate_limit_per_user: 0,
			nicks: {},
		},
		{skipUserCache: true},
	);
}

export function bookmarkGuild(item: BookmarkItem): ChannelSourceGuild | null {
	return item.origin.guild ?? null;
}

function snapshotAttachments<T extends {url?: string | null; expired?: boolean | null}>(
	attachments: ReadonlyArray<T> | null | undefined,
) {
	return (attachments ?? []).map((attachment) => {
		if (!attachment.url) return {...attachment, proxy_url: null, width: null, height: null, expires_at: null};
		return attachment.expired ? attachment : {...attachment, expires_at: null};
	});
}

function snapshotMessage(item: BookmarkItem): Message | null {
	if (!item.message || item.content_hidden) return null;
	const {poll_question: _pollQuestion, ...wire} = item.message;
	const brokenReply = Boolean(wire.message_reference) && (wire.message_snapshots ?? []).length === 0;
	const input = {
		...wire,
		...(brokenReply ? {type: MessageTypes.DEFAULT, message_reference: undefined} : {}),
		guild_id: item.source.guild_id ?? undefined,
		attachments: snapshotAttachments(wire.attachments),
		message_snapshots: (wire.message_snapshots ?? []).map((forward) => ({
			...forward,
			attachments: snapshotAttachments(forward.attachments),
		})),
	} as unknown as ConstructorParameters<typeof Message>[0];
	return new Message(input, {skipUserCache: true, missingReactions: 'preserve', skipReactionHydration: true});
}

function formatDay(value: string): string {
	const date = new Date(value);
	const sameYear = date.getFullYear() === new Date().getFullYear();
	return new Intl.DateTimeFormat(
		getFormattingLocale(),
		sameYear ? {month: 'short', day: 'numeric'} : {dateStyle: 'medium'},
	).format(date);
}

function sameDay(a: string, b: string | undefined): boolean {
	if (!b) return false;
	return new Date(a).toDateString() === new Date(b).toDateString();
}

export function bookmarkActionLabel(action: BookmarkAction): MessageDescriptor {
	switch (action) {
		case 'jump':
			return JUMP_TO_MESSAGE_DESCRIPTOR;
		case 'copy':
			return COPY_TEXT_DESCRIPTOR;
		case 'label':
			return EDIT_LABEL_DESCRIPTOR;
		case 'report':
			return REPORT_MESSAGE_DESCRIPTOR;
		case 'remove':
			return REMOVE_BOOKMARK_DESCRIPTOR;
	}
}

export const BOOKMARK_MENU_ICONS: Record<BookmarkAction, React.ReactNode> = {
	jump: <ChatTextIcon weight="fill" data-flx="favorites.bookmark-card.menu-icon.jump" />,
	copy: <CopyIcon weight="fill" data-flx="favorites.bookmark-card.menu-icon.copy" />,
	label: <TagIcon weight="fill" data-flx="favorites.bookmark-card.menu-icon.label" />,
	report: <FlagIcon weight="fill" data-flx="favorites.bookmark-card.menu-icon.report" />,
	remove: <TrashIcon weight="fill" data-flx="favorites.bookmark-card.menu-icon.remove" />,
};

export function runBookmarkAction(
	i18n: I18n,
	item: BookmarkItem,
	action: Exclude<BookmarkAction, 'jump' | 'label'>,
): void {
	switch (action) {
		case 'copy':
			void TextCopyCommands.copy(i18n, item.message?.content ?? '');
			return;
		case 'report': {
			const message = snapshotMessage(item);
			if (message) openReportMessageModal(message, {channel: bookmarkChannel(item), savedItemId: item.id});
			return;
		}
		case 'remove':
			BookmarkCommands.remove(item).catch(() => ToastCommands.error(i18n._(COULD_NOT_CHANGE_BOOKMARK_DESCRIPTOR)));
			return;
	}
}

const LabelEditor = ({item, onDone}: {item: BookmarkItem; onDone: () => void}) => {
	const {i18n} = useLingui();
	const [value, setValue] = useState(item.name ?? '');
	const save = () => {
		onDone();
		if ((item.name ?? '') === value.trim()) return;
		BookmarkCommands.rename(item, value).catch(() => ToastCommands.error(i18n._(COULD_NOT_CHANGE_BOOKMARK_DESCRIPTOR)));
	};
	return (
		<div className={styles.labelEditor} data-flx="favorites.bookmark-card.label-editor">
			<Input
				autoFocus
				value={value}
				maxLength={FAVORITE_NAME_MAX_LENGTH}
				placeholder={i18n._(ADD_A_LABEL_DESCRIPTOR)}
				aria-label={i18n._(EDIT_LABEL_DESCRIPTOR)}
				className={styles.labelInput}
				onChange={(event) => setValue(event.target.value)}
				onBlur={save}
				onKeyDown={(event) => {
					if (event.key === 'Enter') {
						event.preventDefault();
						save();
					}
					if (event.key === 'Escape') {
						event.preventDefault();
						event.stopPropagation();
						onDone();
					}
				}}
				data-flx="favorites.bookmark-card.label-editor.input"
			/>
		</div>
	);
};

const BookmarkPoll = ({question}: {question: string}) => {
	const {i18n} = useLingui();
	return (
		<div className={styles.poll} data-flx="favorites.bookmark-card.poll">
			<span className={styles.pollLabel} data-flx="favorites.bookmark-card.poll-label">
				<ChartBarHorizontalIcon
					weight="fill"
					className={styles.pollIcon}
					aria-hidden={true}
					data-flx="favorites.bookmark-card.poll-icon"
				/>
				{i18n._(POLL_DESCRIPTOR)}
			</span>
			<span className={styles.pollQuestion} data-flx="favorites.bookmark-card.poll-question">
				{question}
			</span>
		</div>
	);
};

const BookmarkFooter = ({
	item,
	editingLabel,
	onDone,
}: {
	item: BookmarkItem;
	editingLabel: boolean;
	onDone: () => void;
}) => {
	const {i18n} = useLingui();
	const backfilled = item.snapshot_source === 'backfill' && item.snapshot_at;
	const savedAt = backfilled && item.snapshot_at ? item.snapshot_at : item.saved_at;
	const showSaved = Boolean(backfilled) || !sameDay(savedAt, item.message?.timestamp);
	const savedLine = i18n._(backfilled ? COPY_TAKEN_ON_DESCRIPTOR : SAVED_ON_DESCRIPTOR, {date: formatDay(savedAt)});
	const showLabel = Boolean(item.name) && !editingLabel;
	if (editingLabel) return <LabelEditor item={item} onDone={onDone} data-flx="favorites.bookmark-card.label-editor" />;
	if (!showLabel && !showSaved && item.available && !item.edited_since_saved) return null;
	return (
		<div className={styles.footer} data-flx="favorites.bookmark-card.footer">
			{showLabel && (
				<span className={styles.label} data-flx="favorites.bookmark-card.label">
					<TagIcon weight="fill" className={styles.footerIcon} data-flx="favorites.bookmark-card.label-icon" />
					<span className={styles.labelText} data-flx="favorites.bookmark-card.label-text">
						{item.name}
					</span>
				</span>
			)}
			{showSaved && <span data-flx="favorites.bookmark-card.saved">{savedLine}</span>}
			{!item.available && (
				<span className={clsx(styles.state, styles.stateWarning)} data-flx="favorites.bookmark-card.unavailable">
					<WarningCircleIcon
						weight="fill"
						className={styles.footerIcon}
						data-flx="favorites.bookmark-card.unavailable-icon"
					/>
					{i18n._(NO_LONGER_AVAILABLE_DESCRIPTOR)}
				</span>
			)}
			{item.edited_since_saved && (
				<span className={styles.state} data-flx="favorites.bookmark-card.edited">
					<PencilSimpleIcon
						weight="fill"
						className={styles.footerIcon}
						data-flx="favorites.bookmark-card.edited-icon"
					/>
					{i18n._(EDITED_AFTER_SAVE_DESCRIPTOR)}
				</span>
			)}
		</div>
	);
};

const BookmarkMenu = ({
	item,
	onJump,
	onEditLabel,
}: {
	item: BookmarkItem;
	onJump: (item: BookmarkItem) => void;
	onEditLabel: (itemId: string | null) => void;
}) => {
	const {i18n} = useLingui();
	const actions = bookmarkActions(item);
	const run = (action: BookmarkAction) => {
		if (action === 'jump') onJump(item);
		else if (action === 'label') requestAnimationFrame(() => onEditLabel(item.id));
		else runBookmarkAction(i18n, item, action);
	};
	const groups: Array<Array<BookmarkAction>> = [
		actions.filter((action) => action !== 'report'),
		actions.filter((action) => action === 'report'),
	];
	return (
		<>
			{groups
				.filter((group) => group.length > 0)
				.map((group) => (
					<MenuGroup key={group.join('-')} data-flx="favorites.bookmark-card.menu-group">
						{group.map((action) => (
							<MenuItem
								key={action}
								icon={BOOKMARK_MENU_ICONS[action]}
								danger={action === 'report'}
								onClick={() => run(action)}
								data-flx={`favorites.bookmark-card.menu-item.${action}`}
							>
								{i18n._(bookmarkActionLabel(action))}
							</MenuItem>
						))}
					</MenuGroup>
				))}
		</>
	);
};

interface BookmarkCardProps {
	item: BookmarkItem;
	mobile: boolean;
	page: boolean;
	onJump: (item: BookmarkItem) => void;
	onOpenMenu?: (item: BookmarkItem) => void;
	editingLabel: boolean;
	onEditLabel: (itemId: string | null) => void;
}

function bookmarkRoute({source}: BookmarkItem): string {
	return source.guild_id
		? Routes.channelMessage(source.guild_id, source.channel_id, source.message_id)
		: Routes.dmChannelMessage(source.channel_id, source.message_id);
}

export const BookmarkCard = observer(
	({item, mobile, page, onJump, onOpenMenu, editingLabel, onEditLabel}: BookmarkCardProps) => {
		const {i18n} = useLingui();
		const channel = useMemo(() => bookmarkChannel(item), [item]);
		const message = useMemo(() => snapshotMessage(item), [item]);
		let mediaBounds = POPOUT_MEDIA_BOUNDS;
		if (mobile) mediaBounds = MOBILE_MEDIA_BOUNDS;
		else if (page) mediaBounds = PAGE_MEDIA_BOUNDS;
		if (item.snapshot === 'none') {
			return (
				<SavedMessageMissingCard
					entryId={item.id}
					onRemove={() => runBookmarkAction(i18n, item, 'remove')}
					data-flx="favorites.bookmark-card.saved-message-missing-card"
				/>
			);
		}
		const body = (
			<>
				<div className={styles.media} data-flx="favorites.bookmark-card.media">
					{message ? (
						<AttachmentMediaDimensionsContext.Provider value={mediaBounds}>
							<MessageComponent
								message={message}
								channel={channel}
								previewContext={MessagePreviewContext.LIST_POPOUT}
								behaviorOverrides={readonlyBehaviorOverrides}
								suppressMessageActions
								hideReactions
								pollSlot={
									item.message?.poll_question ? (
										<BookmarkPoll
											question={item.message.poll_question}
											data-flx="favorites.bookmark-card.bookmark-poll"
										/>
									) : undefined
								}
								data-flx="favorites.bookmark-card.message"
							/>
						</AttachmentMediaDimensionsContext.Provider>
					) : (
						<p className={styles.hidden} data-flx="favorites.bookmark-card.hidden">
							{i18n._(FROM_ADULT_CHANNEL_DESCRIPTOR)}
						</p>
					)}
				</div>
				<BookmarkFooter
					item={item}
					editingLabel={editingLabel}
					onDone={() => onEditLabel(null)}
					data-flx="favorites.bookmark-card.bookmark-footer"
				/>
			</>
		);
		if (mobile) {
			return (
				<LongPressable
					className={clsx(previewStyles.previewCardMobile, styles.card, styles.cardMobile)}
					data-message-id={item.message?.id}
					data-is-group-start="true"
					onLongPress={() => onOpenMenu?.(item)}
					onClick={() => (item.available ? onJump(item) : onOpenMenu?.(item))}
					data-flx="favorites.bookmark-card.long-press.click"
				>
					{body}
				</LongPressable>
			);
		}
		const openMenu = (event: React.MouseEvent) =>
			ContextMenuCommands.openFromEvent(event, () => (
				<BookmarkMenu item={item} onJump={onJump} onEditLabel={onEditLabel} data-flx="favorites.bookmark-card.menu" />
			));
		const moreLabel = i18n._(MORE_OPTIONS_DESCRIPTOR);
		const removeLabel = i18n._(REMOVE_BOOKMARK_DESCRIPTOR);
		return (
			<div
				role="group"
				className={clsx(previewStyles.previewCard, styles.card)}
				data-message-id={item.message?.id}
				data-is-group-start="true"
				onContextMenu={openMenu}
				data-flx="favorites.bookmark-card"
			>
				{body}
				{!editingLabel && (
					<div className={previewStyles.actionButtons} data-flx="favorites.bookmark-card.actions">
						{item.available && (
							<FocusRing offset={-2} data-flx="favorites.bookmark-card.jump-focus-ring">
								<button
									type="button"
									className={previewStyles.actionButton}
									onClick={() => onJump(item)}
									{...locationTabLinkProps(bookmarkRoute(item))}
									data-flx="favorites.bookmark-card.button.jump"
								>
									{i18n._(JUMP_DESCRIPTOR)}
								</button>
							</FocusRing>
						)}
						<Tooltip text={removeLabel} position="top" data-flx="favorites.bookmark-card.remove-tooltip">
							<FocusRing offset={-2} data-flx="favorites.bookmark-card.remove-focus-ring">
								<button
									type="button"
									className={previewStyles.actionIconButton}
									aria-label={removeLabel}
									onClick={() => runBookmarkAction(i18n, item, 'remove')}
									data-flx="favorites.bookmark-card.button.remove"
								>
									<XIcon
										weight="bold"
										className={previewStyles.actionIcon}
										data-flx="favorites.bookmark-card.remove-icon"
									/>
								</button>
							</FocusRing>
						</Tooltip>
						<Tooltip text={moreLabel} position="top" data-flx="favorites.bookmark-card.more-tooltip">
							<FocusRing offset={-2} data-flx="favorites.bookmark-card.more-focus-ring">
								<button
									type="button"
									className={previewStyles.actionIconButton}
									aria-label={moreLabel}
									onClick={openMenu}
									data-flx="favorites.bookmark-card.button.more"
								>
									<DotsThreeIcon
										weight="bold"
										className={previewStyles.actionIcon}
										data-flx="favorites.bookmark-card.more-icon"
									/>
								</button>
							</FocusRing>
						</Tooltip>
					</div>
				)}
			</div>
		);
	},
);
