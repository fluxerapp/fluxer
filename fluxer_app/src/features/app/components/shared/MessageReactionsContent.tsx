// SPDX-License-Identifier: AGPL-3.0-or-later

import {LongPressable} from '@app/features/app/components/LongPressable';
import styles from '@app/features/app/components/shared/MessageReactionsContent.module.css';
import {useHover} from '@app/features/app/hooks/useHover';
import reactionStyles from '@app/features/channel/components/MessageReactions.module.css';
import {ReactionImage} from '@app/features/messaging/components/ReactionImage';
import {
	getEmojiName,
	getEmojiNameWithColons,
	getReactionKey,
	type ReactionEmoji,
	useEmojiURL,
} from '@app/features/messaging/utils/ReactionUtils';
import {Avatar} from '@app/features/ui/components/Avatar';
import {Scroller, type ScrollerHandle} from '@app/features/ui/components/Scroller';
import {Spinner} from '@app/features/ui/components/Spinner';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {appZoomPx} from '@app/features/ui/utils/AppZoomUtils';
import type {User} from '@app/features/user/models/User';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import type {MessageReaction} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {msg, plural} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {type MouseEvent, type ReactNode, type UIEvent, useCallback, useLayoutEffect, useRef} from 'react';

const SELECTED_FILTER_REVEAL_PADDING = 8;

const MESSAGE_DESCRIPTOR = msg({
	message: '{emojiName}, {reactionCountText}',
	comment:
		'Short label in the shared app message reactions content. Preserve placeholders {emojiName}, {reactionCountText}; they are inserted by code.',
});
const REMOVE_REACTION_FROM_DESCRIPTOR = msg({
	message: 'Remove reaction from {displayName}',
	comment:
		'Short label in the shared app message reactions content. Preserve {displayName}; it is inserted by code. Keep the tone plain and specific.',
});

export interface CountFilterItem {
	key: string;
	count: number;
	ariaLabel: string;
	label?: string;
	tooltip?: string;
	animated?: boolean;
	renderIcon?: (isHovering: boolean) => ReactNode;
}

interface CountFilterButtonProps {
	item: CountFilterItem;
	appearance: 'pill' | 'row';
	isSelected: boolean;
	onSelect: () => void;
	onContextMenu?: (event: MouseEvent<HTMLButtonElement>) => void;
	showTooltip: boolean;
}

const CountFilterButton = observer(
	({item, appearance, isSelected, onSelect, onContextMenu, showTooltip}: CountFilterButtonProps) => {
		const [hoverRef, isHovering] = useHover();
		const icon = item.renderIcon?.(isHovering) ?? null;
		const button = (
			<FocusRing offset={-2} data-flx="app.message-reactions-content.count-filter-button.focus-ring">
				<button
					type="button"
					aria-label={item.ariaLabel}
					aria-pressed={isSelected}
					onClick={onSelect}
					onContextMenu={onContextMenu}
					ref={item.animated ? hoverRef : undefined}
					className={
						appearance === 'pill'
							? clsx(
									reactionStyles.reactionButton,
									styles.filterButton,
									isSelected ? styles.filterButtonSelected : styles.filterButtonIdle,
								)
							: clsx(styles.rowFilterButton, isSelected && styles.rowFilterButtonSelected)
					}
					data-flx="app.message-reactions-content.count-filter-button.filter-button.select"
				>
					{appearance === 'pill' ? (
						<div
							className={reactionStyles.reactionInner}
							data-flx="app.message-reactions-content.count-filter-button.div"
						>
							{icon}
							<div
								className={reactionStyles.countWrapper}
								data-flx="app.message-reactions-content.count-filter-button.div--2"
							>
								{item.count}
							</div>
						</div>
					) : (
						<>
							{icon}
							<span
								className={styles.rowFilterLabel}
								data-flx="app.message-reactions-content.count-filter-button.label"
							>
								{item.label}
							</span>
							<span
								className={styles.rowFilterCount}
								data-flx="app.message-reactions-content.count-filter-button.count"
							>
								{item.count}
							</span>
						</>
					)}
				</button>
			</FocusRing>
		);
		if (!showTooltip || !item.tooltip) {
			return button;
		}
		return (
			<Tooltip text={item.tooltip} position="left" data-flx="app.message-reactions-content.count-filter-button.tooltip">
				{button}
			</Tooltip>
		);
	},
);

interface CountFilterListProps {
	items: ReadonlyArray<CountFilterItem>;
	selectedKey: string | null;
	onSelect: (key: string) => void;
	variant: 'modal' | 'sheet';
	appearance?: 'pill' | 'row';
	onItemLongPress?: (key: string) => void;
	onItemContextMenu?: (key: string, event: MouseEvent<HTMLButtonElement>) => void;
}

export const CountFilterList = observer(
	({
		items,
		selectedKey,
		onSelect,
		variant,
		appearance = 'pill',
		onItemLongPress,
		onItemContextMenu,
	}: CountFilterListProps) => {
		const isHorizontal = variant === 'sheet';
		const hasItems = items.length > 0;
		const scrollerRef = useRef<ScrollerHandle>(null);
		const hasRevealedRef = useRef(false);
		useLayoutEffect(() => {
			const viewport = scrollerRef.current?.getViewportElement();
			const node = viewport?.querySelector<HTMLElement>('[aria-pressed="true"]');
			if (!viewport || !node) {
				return;
			}
			const animate = hasRevealedRef.current;
			hasRevealedRef.current = true;
			const viewportRect = viewport.getBoundingClientRect();
			const nodeRect = node.getBoundingClientRect();
			const isFullyVisible = isHorizontal
				? nodeRect.left >= viewportRect.left && nodeRect.right <= viewportRect.right
				: nodeRect.top >= viewportRect.top && nodeRect.bottom <= viewportRect.bottom;
			if (isFullyVisible) {
				return;
			}
			scrollerRef.current?.revealElement({
				node,
				padding: appZoomPx(SELECTED_FILTER_REVEAL_PADDING, node.ownerDocument),
				animate,
			});
		}, [hasItems, isHorizontal, selectedKey]);
		if (!hasItems) {
			return null;
		}
		const listClassName = clsx(
			styles.filtersList,
			isHorizontal ? styles.filtersListHorizontal : styles.filtersListVertical,
			appearance === 'row' && !isHorizontal && styles.filtersListRows,
		);
		const itemClassName = clsx(
			styles.filterItem,
			isHorizontal ? styles.filterItemHorizontal : styles.filterItemVertical,
			appearance === 'row' && !isHorizontal && styles.filterItemRow,
		);
		return (
			<Scroller
				ref={scrollerRef}
				key="message-reactions-filter-scroller"
				orientation={isHorizontal ? 'horizontal' : 'vertical'}
				className={styles.filtersScroller}
				data-flx="app.message-reactions-content.count-filter-list.filters-scroller"
			>
				<div className={listClassName} data-flx="app.message-reactions-content.count-filter-list.div">
					{items.map((item) => {
						const button = (
							<CountFilterButton
								item={item}
								appearance={appearance}
								isSelected={item.key === selectedKey}
								onSelect={() => onSelect(item.key)}
								onContextMenu={
									onItemContextMenu
										? (event: MouseEvent<HTMLButtonElement>) => onItemContextMenu(item.key, event)
										: undefined
								}
								showTooltip={variant === 'modal'}
								data-flx="app.message-reactions-content.count-filter-list.count-filter-button.select"
							/>
						);
						if (onItemLongPress) {
							return (
								<LongPressable
									key={item.key}
									className={itemClassName}
									onLongPress={() => onItemLongPress(item.key)}
									data-flx="app.message-reactions-content.count-filter-list.long-pressable"
								>
									{button}
								</LongPressable>
							);
						}
						return (
							<div
								key={item.key}
								className={itemClassName}
								data-flx="app.message-reactions-content.count-filter-list.div--2"
							>
								{button}
							</div>
						);
					})}
				</div>
			</Scroller>
		);
	},
);

export const ReactionEmojiIcon = observer(
	({emoji, isHovering, className}: {emoji: ReactionEmoji; isHovering: boolean; className?: string}) => {
		const emojiUrl = useEmojiURL({emoji, isHovering});
		if (!emojiUrl) return null;
		return (
			<ReactionImage
				className={clsx('emoji', reactionStyles.emoji, className)}
				src={emojiUrl}
				alt={getEmojiName(emoji)}
				aria-hidden={true}
				draggable={false}
				data-flx="app.message-reactions-content.reaction-emoji-icon.emoji"
			/>
		);
	},
);

interface MessageReactionsFiltersProps {
	messageId: string;
	reactions: ReadonlyArray<MessageReaction>;
	selectedReaction: MessageReaction;
	onSelectReaction: (reaction: MessageReaction) => void;
	canManageMessages: boolean;
	variant: 'modal' | 'sheet';
	onReactionLongPress?: (reaction: MessageReaction) => void;
	onReactionContextMenu?: (reaction: MessageReaction, event: MouseEvent<HTMLButtonElement>) => void;
}

export const MessageReactionsFilters = observer(
	({
		messageId,
		reactions,
		selectedReaction,
		onSelectReaction,
		variant,
		onReactionLongPress,
		onReactionContextMenu,
	}: MessageReactionsFiltersProps) => {
		const {i18n} = useLingui();
		const byKey = new Map(reactions.map((reaction) => [getReactionKey(messageId, reaction.emoji), reaction]));
		const items = reactions.map(
			(reaction): CountFilterItem => ({
				key: getReactionKey(messageId, reaction.emoji),
				count: reaction.count,
				ariaLabel: i18n._(MESSAGE_DESCRIPTOR, {
					emojiName: getEmojiName(reaction.emoji),
					reactionCountText: plural({count: reaction.count}, {one: '# reaction', other: '# reactions'}),
				}),
				tooltip: getEmojiNameWithColons(reaction.emoji),
				animated: reaction.emoji.animated === true,
				renderIcon: (isHovering) => (
					<ReactionEmojiIcon
						emoji={reaction.emoji}
						isHovering={isHovering}
						data-flx="app.message-reactions-content.message-reactions-filters.reaction-emoji-icon"
					/>
				),
			}),
		);
		const withReaction = (key: string, run: (reaction: MessageReaction) => void) => {
			const reaction = byKey.get(key);
			if (reaction) run(reaction);
		};
		return (
			<CountFilterList
				items={items}
				selectedKey={getReactionKey(messageId, selectedReaction.emoji)}
				onSelect={(key) => withReaction(key, onSelectReaction)}
				variant={variant}
				onItemLongPress={onReactionLongPress ? (key) => withReaction(key, onReactionLongPress) : undefined}
				onItemContextMenu={
					onReactionContextMenu
						? (key, event) => withReaction(key, (reaction) => onReactionContextMenu(reaction, event))
						: undefined
				}
				data-flx="app.message-reactions-content.message-reactions-filters.count-filter-list"
			/>
		);
	},
);

interface ReactorListItemProps {
	channelId: string;
	reactor: User;
	canManageMessages: boolean;
	currentUserId: string | null;
	guildId?: string;
	avatarSize: number;
	isFirst: boolean;
	onRemoveReactor?: (reactor: User) => void;
}

const ReactorListItem = observer(
	({
		channelId,
		reactor,
		canManageMessages,
		currentUserId,
		guildId,
		avatarSize,
		isFirst,
		onRemoveReactor,
	}: ReactorListItemProps) => {
		const {i18n} = useLingui();
		const handleRemove = useCallback(() => {
			onRemoveReactor?.(reactor);
		}, [onRemoveReactor, reactor]);
		const isOwnReaction = currentUserId != null && reactor.id === currentUserId;
		const showRemoveButton = Boolean(onRemoveReactor) && (canManageMessages || isOwnReaction);
		const itemClassName = clsx(styles.reactorItem, !isFirst && styles.reactorItemBorder);
		const displayName = NicknameUtils.getNickname(reactor, guildId, channelId);
		const content = (
			<>
				<Avatar
					user={reactor}
					size={avatarSize}
					guildId={guildId}
					data-flx="app.message-reactions-content.reactor-list-item.avatar"
				/>
				<div className={styles.reactorInfo} data-flx="app.message-reactions-content.reactor-list-item.reactor-info">
					<span className={styles.reactorName} data-flx="app.message-reactions-content.reactor-list-item.reactor-name">
						{displayName}
					</span>
					<span className={styles.reactorTag} data-flx="app.message-reactions-content.reactor-list-item.reactor-tag">
						{NicknameUtils.formatUserTagForStreamerMode(reactor)}
					</span>
				</div>
				{showRemoveButton && (
					<FocusRing offset={-2} data-flx="app.message-reactions-content.reactor-list-item.focus-ring">
						<button
							type="button"
							onClick={handleRemove}
							className={styles.removeReactionButton}
							aria-label={i18n._(REMOVE_REACTION_FROM_DESCRIPTOR, {displayName})}
							data-flx="app.message-reactions-content.reactor-list-item.remove-reaction-button"
						>
							<XIcon
								weight="bold"
								className={styles.removeReactionIcon}
								data-flx="app.message-reactions-content.reactor-list-item.remove-reaction-icon"
							/>
						</button>
					</FocusRing>
				)}
			</>
		);
		return (
			<div
				className={itemClassName}
				data-user-id={reactor.id}
				data-channel-id={channelId}
				data-flx="app.message-reactions-content.reactor-list-item.div"
			>
				{content}
			</div>
		);
	},
);

interface MessageReactionsReactorsListProps {
	channelId: string;
	reactors: ReadonlyArray<User>;
	isLoading: boolean;
	hasMore?: boolean;
	onLoadMore?: () => void;
	canManageMessages: boolean;
	currentUserId: string | null;
	guildId?: string;
	avatarSize?: number;
	scrollerKey: string;
	loadingLabel?: string;
	emptyLabel?: string;
	showLoadingLabel?: boolean;
	onRemoveReactor?: (reactor: User) => void;
}

export const MessageReactionsReactorsList = observer(
	({
		channelId,
		reactors,
		isLoading,
		hasMore = false,
		onLoadMore,
		canManageMessages,
		currentUserId,
		guildId,
		avatarSize = 24,
		scrollerKey,
		loadingLabel,
		emptyLabel,
		showLoadingLabel = false,
		onRemoveReactor,
	}: MessageReactionsReactorsListProps) => {
		const loadingLabelClassName = showLoadingLabel ? styles.loadingLabel : styles.srOnly;
		const handleScroll = useCallback(
			(event: UIEvent<HTMLDivElement>) => {
				if (!onLoadMore || !hasMore || isLoading) {
					return;
				}
				const target = event.currentTarget;
				const scrollPercentage = (target.scrollTop + target.offsetHeight) / target.scrollHeight;
				if (scrollPercentage > 0.8) {
					onLoadMore();
				}
			},
			[hasMore, isLoading, onLoadMore],
		);
		return (
			<div
				className={styles.reactionListPanel}
				data-flx="app.message-reactions-content.message-reactions-reactors-list.reaction-list-panel"
			>
				<Scroller
					className={styles.reactorScroller}
					key={scrollerKey}
					onScroll={onLoadMore ? handleScroll : undefined}
					data-flx="app.message-reactions-content.message-reactions-reactors-list.reactor-scroller"
				>
					{reactors.map((reactor, index) => (
						<ReactorListItem
							key={reactor.id}
							channelId={channelId}
							reactor={reactor}
							canManageMessages={canManageMessages}
							currentUserId={currentUserId}
							guildId={guildId}
							avatarSize={avatarSize}
							isFirst={index === 0}
							onRemoveReactor={onRemoveReactor}
							data-flx="app.message-reactions-content.message-reactions-reactors-list.reactor-list-item"
						/>
					))}
					{isLoading && reactors.length === 0 && (
						<div
							className={styles.loadingContainer}
							data-flx="app.message-reactions-content.message-reactions-reactors-list.loading-container"
						>
							<Spinner size="medium" data-flx="app.message-reactions-content.message-reactions-reactors-list.spinner" />
							{loadingLabel && (
								<span
									className={loadingLabelClassName}
									data-flx="app.message-reactions-content.message-reactions-reactors-list.span"
								>
									{loadingLabel}
								</span>
							)}
						</div>
					)}
					{isLoading && reactors.length > 0 && (
						<div
							className={styles.loadingContainer}
							data-flx="app.message-reactions-content.message-reactions-reactors-list.loading-container--2"
						>
							<Spinner
								size="small"
								data-flx="app.message-reactions-content.message-reactions-reactors-list.spinner--2"
							/>
						</div>
					)}
					{!isLoading && reactors.length === 0 && emptyLabel && (
						<div
							className={styles.emptyState}
							data-flx="app.message-reactions-content.message-reactions-reactors-list.empty-state"
						>
							<span
								className={styles.emptyStateText}
								data-flx="app.message-reactions-content.message-reactions-reactors-list.empty-state-text"
							>
								{emptyLabel}
							</span>
						</div>
					)}
				</Scroller>
			</div>
		);
	},
);
