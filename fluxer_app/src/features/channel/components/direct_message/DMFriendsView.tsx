// SPDX-License-Identifier: AGPL-3.0-or-later

import {reportSkeletonFriendsHeaderLayout} from '@app/features/app/components/skeleton/SkeletonLayoutMemory';
import {measureSkeletonWidthPx, useSkeletonLayoutReport} from '@app/features/app/hooks/useSkeletonLayoutMemoryCapture';
import {ActiveNowSidebar} from '@app/features/channel/components/active_now/ActiveNowSidebar';
import {ChannelHeader} from '@app/features/channel/components/ChannelHeader';
import {AddFriendView} from '@app/features/channel/components/direct_message/AddFriendView';
import styles from '@app/features/channel/components/direct_message/DMFriendsView.module.css';
import {
	FRIENDS_VIEW_TABS,
	useFriendsHeaderFit,
} from '@app/features/channel/components/direct_message/useFriendsHeaderFit';
import type {FriendsTab} from '@app/features/channel/components/friends/FriendsTypes';
import {FriendsList} from '@app/features/channel/components/friends/views/FriendsList';
import {PendingFriendsView} from '@app/features/channel/components/friends/views/PendingFriendsView';
import {
	MORE_DESCRIPTOR,
	ONLINE_DESCRIPTOR,
	SEARCH_FRIENDS_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {Relationship} from '@app/features/relationship/models/Relationship';
import FriendsTabState from '@app/features/relationship/state/FriendsTab';
import Relationships from '@app/features/relationship/state/Relationships';
import {ADD_FRIEND_DESCRIPTOR} from '@app/features/relationship/utils/RelationshipMessageDescriptors';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Input} from '@app/features/ui/components/form/FormInput';
import {MentionBadge} from '@app/features/ui/components/MentionBadge';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useContextMenuTrigger} from '@app/features/ui/hooks/useContextMenuTrigger';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {getNextTabIndex, getTabNavigationDirection} from '@app/features/ui/tabs/TabKeyboardNavigation';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as UserProfileCommands from '@app/features/user/commands/UserProfileCommands';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {RelationshipTypes} from '@fluxer/constants/src/UserConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {DotsThreeIcon, MagnifyingGlassIcon, UserPlusIcon, UsersThreeIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import React, {useCallback, useEffect, useMemo, useRef, useState} from 'react';

const MY_FRIENDS_DESCRIPTOR = msg({
	message: 'My friends',
	comment: 'Page title for the DM-list friends view.',
});
const FRIENDS_SECTIONS_DESCRIPTOR = msg({
	message: 'Friends sections',
	comment: 'Accessible label for the friends-view section tablist.',
});
const ALL_DESCRIPTOR = msg({
	message: 'All',
	comment: 'Tab label in the DM friends view showing all friends.',
});
const PENDING_DESCRIPTOR = msg({
	message: 'Pending',
	comment: 'Tab label in the DM friends view showing pending friend requests.',
});
const SEARCH_ONLINE_FRIENDS_DESCRIPTOR = msg({
	message: 'Search online friends',
	comment: 'Placeholder text in the search input of the Online tab in the DM friends view.',
});
const SEARCH_PENDING_REQUESTS_DESCRIPTOR = msg({
	message: 'Search pending requests',
	comment: 'Placeholder text in the search input of the Pending tab in the DM friends view.',
});
const FRIENDS_TAB_ORDER: ReadonlyArray<FriendsTab> = ['online', 'all', 'pending', 'add'];

interface TabLabelProps {
	label: string;
	badge?: number;
	compact?: boolean;
}

const TabLabel: React.FC<TabLabelProps> = ({label, badge, compact}) => (
	<div className={styles.tabContent} data-flx="channel.direct-message.dm-friends-view.tab-content">
		{compact ? (
			<UserPlusIcon
				weight="bold"
				className={styles.tabIcon}
				data-flx="channel.direct-message.dm-friends-view.tab-icon"
			/>
		) : (
			<span data-flx="channel.direct-message.dm-friends-view.tab-label">{label}</span>
		)}
		{badge !== undefined && badge > 0 && (
			<MentionBadge mentionCount={badge} data-flx="channel.direct-message.dm-friends-view.mention-badge" />
		)}
	</div>
);

interface TabButtonProps extends Omit<React.ButtonHTMLAttributes<HTMLButtonElement>, 'onClick'> {
	tab: FriendsTab;
	activeTab: FriendsTab;
	onClick: (tab: FriendsTab) => void;
	label: string;
	panelId: string;
	badge?: number;
	primary?: boolean;
	compact?: boolean;
}

const TabButton = observer(
	React.forwardRef<HTMLButtonElement, TabButtonProps>(
		({tab, activeTab, onClick, label, panelId, badge, primary, compact, ...props}, ref) => {
			const isSelected = activeTab === tab;
			const isVisuallyActive = isSelected && !primary;
			return (
				<Tooltip
					text={compact ? label : ''}
					position="bottom"
					data-flx="channel.direct-message.dm-friends-view.tooltip"
				>
					<FocusRing within offset={-2} data-flx="channel.direct-message.dm-friends-view.focus-ring">
						<button
							ref={ref}
							id={`dm-friends-tab-${tab}`}
							type="button"
							role="tab"
							aria-selected={isSelected}
							aria-controls={panelId}
							aria-label={compact ? label : undefined}
							tabIndex={isSelected ? 0 : -1}
							className={clsx(styles.tabButton, {
								[styles.active]: isVisuallyActive,
								[styles.primary]: primary,
								[styles.compact]: compact,
							})}
							onClick={() => onClick(tab)}
							data-flx="channel.direct-message.dm-friends-view.tab-button.click"
							{...props}
						>
							<TabLabel
								label={label}
								badge={badge}
								compact={compact}
								data-flx="channel.direct-message.dm-friends-view.tab-label"
							/>
						</button>
					</FocusRing>
				</Tooltip>
			);
		},
	),
);
export const DMFriendsView: React.FC = observer(() => {
	const {i18n} = useLingui();
	const [activeTab, setActiveTab] = useState<FriendsTab>('online');
	const mobileLayout = MobileLayout;
	const relationships = Relationships.getRelationships();
	const pendingCount = relationships.filter((relation) => relation.type === RelationshipTypes.INCOMING_REQUEST).length;
	const tabRefs = useRef<Partial<Record<FriendsTab, HTMLButtonElement | null>>>({});
	const [searchQuery, setSearchQuery] = useState('');
	const {fit, containerRef, tablistRef, measureRef} = useFriendsHeaderFit(activeTab, !mobileLayout.enabled);
	const moreMenu = useContextMenuTrigger();
	useEffect(() => {
		const pendingTab = FriendsTabState.consumeTab();
		if (pendingTab) {
			setActiveTab(pendingTab);
		}
	}, []);
	const pendingBadgeVisible = pendingCount > 0;
	useSkeletonLayoutReport(() => {
		const measure = measureRef.current;
		reportSkeletonFriendsHeaderLayout({
			activeTab,
			tabWidthsPx: (['online', 'all', 'pending', 'addLabel'] as const).map((item) =>
				measureSkeletonWidthPx(measure?.querySelector(`[data-fit-item="${item}"]`) ?? null),
			),
			pendingBadgeVisible,
		});
	}, `${activeTab}:${pendingBadgeVisible}:${i18n.locale}`);
	const openProfile = useCallback((userId: string) => {
		UserProfileCommands.openUserProfile(userId);
	}, []);
	useFluxerDocumentTitle(i18n._(MY_FRIENDS_DESCRIPTOR));
	const renderTabContent = () => {
		const relationshipsRecord = relationships.reduce(
			(acc, rel) => {
				acc[rel.id] = rel;
				return acc;
			},
			{} as Record<string, Relationship>,
		);
		switch (activeTab) {
			case 'add':
				return <AddFriendView data-flx="channel.direct-message.dm-friends-view.render-tab-content.add-friend-view" />;
			case 'pending':
				return (
					<PendingFriendsView
						relationships={relationshipsRecord}
						openProfile={openProfile}
						searchQuery={searchQuery}
						data-flx="channel.direct-message.dm-friends-view.render-tab-content.pending-friends-view"
					/>
				);
			case 'online':
				return (
					<FriendsList
						showOnlineOnly={true}
						openProfile={openProfile}
						searchQuery={searchQuery}
						data-flx="channel.direct-message.dm-friends-view.render-tab-content.friends-list"
					/>
				);
			case 'all':
				return (
					<FriendsList
						showOnlineOnly={false}
						openProfile={openProfile}
						searchQuery={searchQuery}
						data-flx="channel.direct-message.dm-friends-view.render-tab-content.friends-list--2"
					/>
				);
		}
	};
	const tabLabels: Record<FriendsTab, string> = {
		online: i18n._(ONLINE_DESCRIPTOR),
		all: i18n._(ALL_DESCRIPTOR),
		pending: i18n._(PENDING_DESCRIPTOR),
		add: i18n._(ADD_FRIEND_DESCRIPTOR),
	};
	const tabBadges: Partial<Record<FriendsTab, number>> = {pending: pendingCount};
	const visibleTabs = FRIENDS_TAB_ORDER.filter((tab) => !fit.hiddenTabs.some((hiddenTab) => hiddenTab === tab));
	const hiddenBadge = fit.hiddenTabs.reduce((sum, tab) => sum + (tabBadges[tab] ?? 0), 0);
	const selectTab = (tab: FriendsTab) => {
		setActiveTab(tab);
		requestAnimationFrame(() => tabRefs.current[tab]?.focus());
	};
	const handleKeyDown = (e: React.KeyboardEvent, tab: FriendsTab) => {
		const direction = getTabNavigationDirection(e.key, 'horizontal');
		if (!direction) return;
		const nextIndex = getNextTabIndex(visibleTabs.indexOf(tab), visibleTabs.length, direction);
		if (nextIndex == null) return;
		const nextTab = visibleTabs[nextIndex] ?? null;
		if (!nextTab) return;
		e.preventDefault();
		e.stopPropagation();
		selectTab(nextTab);
	};
	const openMoreMenu = (event: React.MouseEvent<HTMLButtonElement>) => {
		ContextMenuCommands.openFromElementBottomRight(
			event,
			({onClose}) => (
				<MenuGroup data-flx="channel.direct-message.dm-friends-view.more-menu.menu-group">
					{fit.hiddenTabs.map((tab) => (
						<MenuItem
							key={tab}
							onClick={() => {
								onClose();
								selectTab(tab);
							}}
							data-flx="channel.direct-message.dm-friends-view.more-menu.menu-item"
						>
							<span className={styles.menuLabel} data-flx="channel.direct-message.dm-friends-view.more-menu.label">
								{tabLabels[tab]}
								{(tabBadges[tab] ?? 0) > 0 && (
									<MentionBadge
										mentionCount={tabBadges[tab] ?? 0}
										data-flx="channel.direct-message.dm-friends-view.more-menu.mention-badge"
									/>
								)}
							</span>
						</MenuItem>
					))}
				</MenuGroup>
			),
			moreMenu.withTracking(),
		);
	};
	const moreLabel = i18n._(MORE_DESCRIPTOR);
	const FriendsHeaderContent = (
		<div
			ref={containerRef}
			className={styles.headerContent}
			data-flx="channel.direct-message.dm-friends-view.header-content"
		>
			{!mobileLayout.enabled && fit.showTitle && (
				<>
					<div className={styles.titleSection} data-flx="channel.direct-message.dm-friends-view.title-section">
						<UsersThreeIcon
							weight="fill"
							className={styles.titleIcon}
							data-flx="channel.direct-message.dm-friends-view.title-icon"
						/>
						<span className={styles.titleText} data-flx="channel.direct-message.dm-friends-view.title-text">
							{i18n._(MY_FRIENDS_DESCRIPTOR)}
						</span>
					</div>
					<div className={styles.divider} data-flx="channel.direct-message.dm-friends-view.divider" />
				</>
			)}
			<div className={styles.tabsWrapper} data-flx="channel.direct-message.dm-friends-view.tabs-wrapper">
				<div
					ref={tablistRef}
					className={styles.tabsInner}
					role="tablist"
					aria-label={i18n._(FRIENDS_SECTIONS_DESCRIPTOR)}
					data-flx="channel.direct-message.dm-friends-view.tabs-inner"
				>
					{visibleTabs.map((tab) => (
						<TabButton
							key={tab}
							ref={(el) => {
								tabRefs.current[tab] = el;
							}}
							tab={tab}
							activeTab={activeTab}
							onClick={setActiveTab}
							label={tabLabels[tab]}
							panelId={`dm-friends-panel-${tab}`}
							badge={tabBadges[tab]}
							primary={tab === 'add'}
							compact={tab === 'add' && fit.compactAdd}
							onKeyDown={(e) => handleKeyDown(e, tab)}
							data-flx="channel.direct-message.dm-friends-view.tab-button.set-active-tab"
						/>
					))}
				</div>
				{fit.hiddenTabs.length > 0 && (
					<Tooltip text={moreLabel} position="bottom" data-flx="channel.direct-message.dm-friends-view.more-tooltip">
						<FocusRing offset={-2} data-flx="channel.direct-message.dm-friends-view.more-focus-ring">
							<button
								type="button"
								className={clsx(styles.tabButton, styles.compact, moreMenu.isOpen && styles.active)}
								aria-label={moreLabel}
								aria-haspopup="menu"
								aria-expanded={moreMenu.isOpen}
								onClick={openMoreMenu}
								data-flx="channel.direct-message.dm-friends-view.more-tabs"
							>
								<div className={styles.tabContent} data-flx="channel.direct-message.dm-friends-view.more-content">
									<DotsThreeIcon
										weight="bold"
										className={styles.tabIcon}
										data-flx="channel.direct-message.dm-friends-view.more-icon"
									/>
									{hiddenBadge > 0 && (
										<MentionBadge
											mentionCount={hiddenBadge}
											data-flx="channel.direct-message.dm-friends-view.more-badge"
										/>
									)}
								</div>
							</button>
						</FocusRing>
					</Tooltip>
				)}
			</div>
			<div
				ref={measureRef}
				className={styles.measure}
				aria-hidden
				inert
				data-flx="channel.direct-message.dm-friends-view.measure"
			>
				<div
					className={styles.titleSection}
					data-fit-item="title"
					data-flx="channel.direct-message.dm-friends-view.measure-title"
				>
					<UsersThreeIcon
						weight="fill"
						className={styles.titleIcon}
						data-flx="channel.direct-message.dm-friends-view.measure-title-icon"
					/>
					<span className={styles.titleText} data-flx="channel.direct-message.dm-friends-view.measure-title-text">
						{i18n._(MY_FRIENDS_DESCRIPTOR)}
					</span>
				</div>
				<div
					className={styles.divider}
					data-fit-item="divider"
					data-flx="channel.direct-message.dm-friends-view.measure-divider"
				/>
				{FRIENDS_VIEW_TABS.map((tab) => (
					<button
						key={tab}
						type="button"
						tabIndex={-1}
						className={styles.tabButton}
						data-fit-item={tab}
						data-flx="channel.direct-message.dm-friends-view.measure-tab"
					>
						<TabLabel
							label={tabLabels[tab]}
							badge={tabBadges[tab]}
							data-flx="channel.direct-message.dm-friends-view.tab-label--2"
						/>
					</button>
				))}
				<button
					type="button"
					tabIndex={-1}
					className={clsx(styles.tabButton, styles.primary)}
					data-fit-item="addLabel"
					data-flx="channel.direct-message.dm-friends-view.measure-add-label"
				>
					<TabLabel label={tabLabels.add} data-flx="channel.direct-message.dm-friends-view.tab-label--3" />
				</button>
				<button
					type="button"
					tabIndex={-1}
					className={clsx(styles.tabButton, styles.primary, styles.compact)}
					data-fit-item="addIcon"
					data-flx="channel.direct-message.dm-friends-view.measure-add-icon"
				>
					<TabLabel label={tabLabels.add} compact data-flx="channel.direct-message.dm-friends-view.tab-label--4" />
				</button>
				{(['more', 'moreBadge'] as const).map((item) => (
					<button
						key={item}
						type="button"
						tabIndex={-1}
						className={clsx(styles.tabButton, styles.compact)}
						data-fit-item={item}
						data-flx="channel.direct-message.dm-friends-view.measure-more"
					>
						<div className={styles.tabContent} data-flx="channel.direct-message.dm-friends-view.measure-more-content">
							<DotsThreeIcon
								weight="bold"
								className={styles.tabIcon}
								data-flx="channel.direct-message.dm-friends-view.measure-more-icon"
							/>
							{item === 'moreBadge' && pendingCount > 0 && (
								<MentionBadge
									mentionCount={pendingCount}
									data-flx="channel.direct-message.dm-friends-view.measure-more-badge"
								/>
							)}
						</div>
					</button>
				))}
			</div>
		</div>
	);
	const searchPlaceholder = useMemo(() => {
		switch (activeTab) {
			case 'online':
				return i18n._(SEARCH_ONLINE_FRIENDS_DESCRIPTOR);
			case 'all':
				return i18n._(SEARCH_FRIENDS_DESCRIPTOR);
			case 'pending':
				return i18n._(SEARCH_PENDING_REQUESTS_DESCRIPTOR);
			default:
				return i18n._(SEARCH_FRIENDS_DESCRIPTOR);
		}
	}, [activeTab, i18n.locale]);
	const showSearchBar = activeTab !== 'add';
	const activePanelId = `dm-friends-panel-${activeTab}`;
	return (
		<div className={styles.container} data-flx="channel.direct-message.dm-friends-view.container">
			<div
				className={styles.mainColumn}
				data-jump-section="messages"
				data-flx="channel.direct-message.dm-friends-view.main-column"
			>
				<ChannelHeader
					leftContent={FriendsHeaderContent}
					showMembersToggle={false}
					showPins={false}
					data-flx="channel.direct-message.dm-friends-view.channel-header"
				/>
				<div className={styles.content} data-flx="channel.direct-message.dm-friends-view.content">
					{showSearchBar && (
						<div className={styles.searchWrapper} data-flx="channel.direct-message.dm-friends-view.search-wrapper">
							<Input
								value={searchQuery}
								onChange={(event) => setSearchQuery(event.currentTarget.value)}
								placeholder={searchPlaceholder}
								aria-label={searchPlaceholder}
								spellCheck={false}
								autoComplete="off"
								leftIcon={
									<MagnifyingGlassIcon
										weight="bold"
										className={styles.searchIcon}
										data-flx="channel.direct-message.dm-friends-view.search-icon"
									/>
								}
								data-flx="channel.direct-message.dm-friends-view.input.set-search-query"
							/>
						</div>
					)}
					<div
						id={activePanelId}
						className={styles.tabBody}
						role="tabpanel"
						aria-labelledby={`dm-friends-tab-${activeTab}`}
						data-flx="channel.direct-message.dm-friends-view.tab-body"
					>
						{renderTabContent()}
					</div>
				</div>
			</div>
			<ActiveNowSidebar data-flx="channel.direct-message.dm-friends-view.active-now-sidebar" />
		</div>
	);
});
