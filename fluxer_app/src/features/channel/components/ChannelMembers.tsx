// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {OutlineFrame} from '@app/features/app/components/layout/OutlineFrame';
import {
	getRememberedSkeletonMemberGroups,
	reportSkeletonMemberLayout,
	SKELETON_UNMEASURED_WIDTH_PX,
	SkeletonMemberSurfaceKind,
} from '@app/features/app/components/skeleton/SkeletonLayoutMemory';
import {useSkeletonLayoutReport} from '@app/features/app/hooks/useSkeletonLayoutMemoryCapture';
import Authentication from '@app/features/auth/state/Authentication';
import styles from '@app/features/channel/components/ChannelMembers.module.css';
import {hasVisibleCompactMemberCustomStatus} from '@app/features/channel/components/CompactMemberCustomStatus';
import {MemberListContainer} from '@app/features/channel/components/MemberListContainer';
import {MemberListGroupHeader} from '@app/features/channel/components/MemberListGroupHeader';
import {MemberListItem} from '@app/features/channel/components/MemberListItem';
import {
	MEMBER_LIST_GROUP_HEADER_HEIGHT_PX,
	MEMBER_LIST_ITEM_HEIGHT_PX,
	MEMBER_LIST_METRICS_STYLE,
	MEMBER_LIST_SCROLL_CHUNK_PX,
	MEMBER_LIST_SUBSCRIPTION_VIEWPORT_RATIO,
} from '@app/features/channel/components/MemberListMetrics';
import {
	MemberListSkeleton,
	MemberListSkeletonRow,
	MemberListSkeletonVariant,
} from '@app/features/channel/components/MemberListSkeleton';
import {
	MemberListHiddenFallback,
	MemberListUnavailableFallback,
} from '@app/features/channel/components/shared/MemberListUnavailableFallback';
import type {Channel} from '@app/features/channel/models/Channel';
import type {Guild} from '@app/features/guild/models/Guild';
import {OFFLINE_DESCRIPTOR, ONLINE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {useMemberListSubscription} from '@app/features/member/hooks/useMemberListSubscription';
import {
	forgetMemberListScroll,
	recallMemberListScroll,
	rememberMemberListScroll,
} from '@app/features/member/state/MemberListScrollMemory';
import {resolveMemberListViewportModel} from '@app/features/member/state/MemberListViewportStateMachine';
import MemberSidebar from '@app/features/member/state/MemberSidebar';
import {
	buildMemberListLayout,
	buildMemberListRowOffsets,
	getGroupLayoutForRow,
	getTotalRowsFromLayout,
	quantizeMemberListScrollSpan,
} from '@app/features/member/utils/MemberListLayout';
import {
	areNormalizedMemberListRangesEqual,
	buildInitialMemberListRenderWindow,
	buildMemberListRangeWindow,
	buildMemberListRenderWindow,
	type NormalizedMemberListRanges,
	normalizeMemberListRanges,
} from '@app/features/member/utils/MemberListRangeUtils';
import type {GroupDMMemberGroup} from '@app/features/member/utils/MemberListUtils';
import * as MemberListUtils from '@app/features/member/utils/MemberListUtils';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import Presence from '@app/features/presence/state/Presence';
import {getRemScaleForDocument} from '@app/features/theme/layout/RemFromPx';
import type {ScrollerHandle} from '@app/features/ui/components/Scroller';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {ChannelTypes, isGuildVoiceLikeChannelType, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {MEMBER_LIST_RANGE_MAX_SPAN} from '@fluxer/constants/src/GatewayConstants';
import {GuildOperations} from '@fluxer/constants/src/GuildConstants';
import {useLingui as useLinguiRuntime} from '@lingui/react';
import {useLingui} from '@lingui/react/macro';
import clsx from 'clsx';
import {observer} from 'mobx-react-lite';
import type {ReactNode, UIEvent} from 'react';
import {useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState} from 'react';

const INITIAL_SUBSCRIPTION_RANGE: [number, number] = [0, MEMBER_LIST_RANGE_MAX_SPAN];
const INITIAL_SUBSCRIPTION_RANGES = normalizeMemberListRanges([INITIAL_SUBSCRIPTION_RANGE]);
function initialMemberListRenderRanges(): NormalizedMemberListRanges {
	return buildInitialMemberListRenderWindow(
		window.innerHeight,
		Math.min(MEMBER_LIST_ITEM_HEIGHT_PX, MEMBER_LIST_GROUP_HEADER_HEIGHT_PX) * getAppRemScale(),
	);
}
const EMPTY_MEMBER_LIST_RANGES = normalizeMemberListRanges([]);
const SUBSCRIPTION_OVERSCAN_PAGES = 0;
const MIN_SUBSCRIPTION_BUFFER_ROWS = 1;
const RESIDENT_SUBSCRIPTION_RANGE: [number, number] = [0, MEMBER_LIST_RANGE_MAX_SPAN];
const EMPTY_MEMBER_GROUPS: NonNullable<ReturnType<typeof MemberSidebar.getList>>['groups'] = [];
const ROW_MOTION_SETTLE_MS = 220;
const ROW_ENTER_MS = 200;
const ANCHOR_CANDIDATE_COUNT = 3;
const ANCHOR_MAX_ROW_SHIFT = 3;

interface RowAnchor {
	key: string;
	top: number;
}

interface RenderedRowLayout {
	identityKey: string;
	rowTops: ReadonlyMap<string, number>;
	order: ReadonlyArray<string>;
	rangesKey: string;
}

const EMPTY_ROW_LAYOUT: RenderedRowLayout = {identityKey: '', rowTops: new Map(), order: [], rangesKey: ''};

function pickRowAnchors(rowTops: ReadonlyMap<string, number>, scrollTop: number): Array<RowAnchor> {
	const anchors: Array<RowAnchor> = [];
	if (scrollTop <= 0) {
		return anchors;
	}
	for (const [key, top] of rowTops) {
		if (top < scrollTop) {
			continue;
		}
		anchors.push({key, top});
		anchors.sort((left, right) => left.top - right.top);
		if (anchors.length > ANCHOR_CANDIDATE_COUNT) {
			anchors.pop();
		}
	}
	return anchors;
}

function resolveAnchorShift(
	anchors: ReadonlyArray<RowAnchor>,
	rowTops: ReadonlyMap<string, number>,
	limit: number,
): number {
	const shifts: Array<number> = [];
	for (const anchor of anchors) {
		const top = rowTops.get(anchor.key);
		if (top !== undefined) {
			shifts.push(top - anchor.top);
		}
	}
	for (let index = 0; index < shifts.length; index += 1) {
		const shift = shifts[index]!;
		if (Math.abs(shift) <= limit || shift === shifts[index + 1]) {
			return shift;
		}
	}
	return 0;
}

function measureMemberGroupHeadingWidthPx(element: HTMLElement | null): number {
	if (element == null) {
		return SKELETON_UNMEASURED_WIDTH_PX;
	}
	const firstChild = element.firstElementChild;
	const lastChild = element.lastElementChild;
	if (firstChild == null || lastChild == null) {
		return SKELETON_UNMEASURED_WIDTH_PX;
	}
	const left = firstChild.getBoundingClientRect().left;
	const right = lastChild.getBoundingClientRect().right;
	if (!Number.isFinite(left) || !Number.isFinite(right) || right <= left) {
		return SKELETON_UNMEASURED_WIDTH_PX;
	}
	return Math.round((right - left) / getRemScaleForDocument(element.ownerDocument));
}

interface GroupHeadingWidthTracking {
	groupHeadingWidths: Map<string, number>;
	registerGroupHeading: (node: HTMLDivElement | null) => void;
	captureGroupHeadingWidths: () => void;
}

function useGroupHeadingWidthTracking(): GroupHeadingWidthTracking {
	const trackingRef = useRef<GroupHeadingWidthTracking | null>(null);
	if (trackingRef.current == null) {
		const groupHeadingWidths = new Map<string, number>();
		const groupHeadingNodes = new Map<string, HTMLDivElement>();
		trackingRef.current = {
			groupHeadingWidths,
			registerGroupHeading: (node) => {
				if (node == null) {
					return;
				}
				const groupId = node.dataset.memberGroupId;
				if (groupId == null) {
					return;
				}
				groupHeadingNodes.set(groupId, node);
			},
			captureGroupHeadingWidths: () => {
				for (const [groupId, node] of groupHeadingNodes) {
					if (!node.isConnected) {
						groupHeadingNodes.delete(groupId);
						continue;
					}
					const widthPx = measureMemberGroupHeadingWidthPx(node);
					if (widthPx !== SKELETON_UNMEASURED_WIDTH_PX) {
						groupHeadingWidths.set(groupId, widthPx);
					}
				}
			},
		};
	}
	return trackingRef.current;
}

interface GroupDMMemberListGroupProps {
	group: GroupDMMemberGroup;
	channelId: string;
	ownerId: string | null;
	onHeadingRef: (node: HTMLDivElement | null) => void;
}

const GroupDMMemberListGroup = observer(({group, channelId, ownerId, onHeadingRef}: GroupDMMemberListGroupProps) => (
	<div className={styles.groupContainer} data-flx="channel.channel-members.group-dm-member-list-group.group-container">
		<MemberListGroupHeader
			ref={onHeadingRef}
			groupId={group.id}
			guildRole={null}
			name={group.displayName}
			count={group.count}
			className={styles.groupHeader}
			data-flx="channel.channel-members.group-dm-member-list-group.group-header"
		/>
		<div className={styles.membersList} data-flx="channel.channel-members.group-dm-member-list-group.members-list">
			{group.users.map((user) => {
				const status = Presence.getStatus(user.id);
				return (
					<MemberListItem
						key={user.id}
						user={user}
						channelId={channelId}
						status={status}
						isOwner={user.id === ownerId}
						disableBackdrop={true}
						data-flx="channel.channel-members.group-dm-member-list-group.member-list-item"
					/>
				);
			})}
		</div>
		<div className={styles.groupSpacer} data-flx="channel.channel-members.group-dm-member-list-group.group-spacer" />
	</div>
));

interface LazyMemberListProps {
	guild: Guild;
	channel: Channel;
}

const LazyMemberList = observer(function LazyMemberList({guild, channel}: LazyMemberListProps) {
	const {i18n} = useLingui();
	const [renderWindowRanges, setRenderWindowRanges] =
		useState<NormalizedMemberListRanges>(initialMemberListRenderRanges);
	const subscriptionRangesRef = useRef<NormalizedMemberListRanges>(INITIAL_SUBSCRIPTION_RANGES);
	const renderRangesRef = useRef<NormalizedMemberListRanges>(renderWindowRanges);
	const scrollFrameRef = useRef<number | null>(null);
	const pendingScrollMetricsRef = useRef<{scrollTop: number; clientHeight: number} | null>(null);
	const scrollerRef = useRef<ScrollerHandle | null>(null);
	const restoredScrollKeyRef = useRef<string | null>(null);
	const viewportHeightRef = useRef<number | null>(null);
	const rowLayoutRef = useRef<RenderedRowLayout>(EMPTY_ROW_LAYOUT);
	const rowAnchorsRef = useRef<Array<RowAnchor>>([]);
	const anchoredMotionSeqRef = useRef(0);
	const anchorScrollTopRef = useRef<number | null>(null);
	const enteredRowsRef = useRef(new Map<string, number>());
	const [settledMotionSeq, setSettledMotionSeq] = useState(-1);
	const pendingRowLayoutRef = useRef<{layout: RenderedRowLayout; motionSeq: number; shift: number} | null>(null);
	const memberListIdentityKey = MemberSidebar.getListIdentityKey(guild.id, channel.id);
	const memberListUpdatesDisabled = (guild.disabledOperations & GuildOperations.MEMBER_LIST_UPDATES) !== 0;
	const currentUserId = Authentication.currentUserId;
	const lacksMemberViewPermission =
		currentUserId != null && !PermissionUtils.can(Permissions.VIEW_CHANNEL_MEMBERS, currentUserId, channel.toJSON());
	const {subscribe} = useMemberListSubscription({
		guildId: guild.id,
		channelId: channel.id,
		enabled: !memberListUpdatesDisabled && !lacksMemberViewPermission,
	});
	const memberListState = MemberSidebar.getList(guild.id, channel.id);
	const memberCount = memberListState?.memberCount ?? 0;
	const groups = memberListState?.groups ?? EMPTY_MEMBER_GROUPS;
	const populatedGroups = useMemo(() => groups.filter((group) => group.count > 0), [groups]);
	const memberGroupCountsKey = populatedGroups.map((group) => `${group.id}:${group.count}`).join(',');
	const {groupHeadingWidths, registerGroupHeading, captureGroupHeadingWidths} = useGroupHeadingWidthTracking();
	const memberSurfaceKind = isGuildVoiceLikeChannelType(channel.type)
		? SkeletonMemberSurfaceKind.GUILD_VOICE
		: SkeletonMemberSurfaceKind.GUILD;
	const rememberedMemberGroups = getRememberedSkeletonMemberGroups(channel.id, memberSurfaceKind);
	const zoomLevel = Accessibility.zoomLevel;
	const layouts = useMemo(() => buildMemberListLayout(groups), [groups]);
	const groupById = useMemo(() => new Map(groups.map((group) => [group.id, group])), [groups]);
	const totalRows = useMemo(() => {
		if (layouts.length > 0) {
			return getTotalRowsFromLayout(layouts);
		}
		return memberCount;
	}, [layouts, memberCount]);
	const remScale = getAppRemScale();
	const scaledMemberItemHeight = MEMBER_LIST_ITEM_HEIGHT_PX * remScale;
	const scaledGroupHeaderHeight = MEMBER_LIST_GROUP_HEADER_HEIGHT_PX * remScale;
	const scaledScrollChunk = MEMBER_LIST_SCROLL_CHUNK_PX * remScale;
	const rowOffsets = useMemo(
		() =>
			layouts.length > 0
				? buildMemberListRowOffsets(layouts, totalRows, {
						memberHeight: scaledMemberItemHeight,
						headerHeight: scaledGroupHeaderHeight,
					})
				: null,
		[layouts, totalRows, scaledMemberItemHeight, scaledGroupHeaderHeight, zoomLevel],
	);
	const contentHeight = useMemo(
		() => (rowOffsets != null ? rowOffsets[rowOffsets.length - 1]! : Math.max(0, totalRows * scaledMemberItemHeight)),
		[rowOffsets, totalRows, scaledMemberItemHeight],
	);
	const subscribedRanges = memberListState?.subscribedRanges ?? EMPTY_MEMBER_LIST_RANGES;
	const viewportModel = useMemo(
		() =>
			resolveMemberListViewportModel({
				hasReceivedInitialPayload: Boolean(memberListState?.hasReceivedInitialPayload),
				requestedRanges: renderWindowRanges,
				subscribedRanges,
				totalRows,
			}),
		[memberListState?.hasReceivedInitialPayload, renderWindowRanges, subscribedRanges, totalRows],
	);
	const {isInitialLoading, renderRanges} = viewportModel;
	const renderRangesKey = renderRanges.map(([start, end]) => `${start}-${end}`).join(',');
	const motion = memberListState?.motion;
	const motionSeq = motion?.seq ?? 0;
	const rowsAnimating = motion?.animate === true && motionSeq !== settledMotionSeq;
	useEffect(() => MemberSidebar.attachMemberListView(guild.id, channel.id), [guild.id, channel.id]);
	useEffect(() => {
		if (!rowsAnimating) {
			return;
		}
		const timeoutId = window.setTimeout(() => setSettledMotionSeq(motionSeq), ROW_MOTION_SETTLE_MS);
		return () => window.clearTimeout(timeoutId);
	}, [rowsAnimating, motionSeq]);
	useSkeletonLayoutReport(
		() => {
			if (memberListUpdatesDisabled || lacksMemberViewPermission || !memberListState?.hasReceivedInitialPayload) {
				return;
			}
			captureGroupHeadingWidths();
			reportSkeletonMemberLayout(
				channel.id,
				memberSurfaceKind,
				populatedGroups.map((group) => ({
					rowCount: group.count,
					headingWidthPx: groupHeadingWidths.get(group.id) ?? SKELETON_UNMEASURED_WIDTH_PX,
				})),
			);
		},
		`${channel.id}|${memberSurfaceKind}|${memberGroupCountsKey}|${renderRangesKey}|${memberListState?.hasReceivedInitialPayload ?? false}|${lacksMemberViewPermission}|${memberListUpdatesDisabled}`,
	);
	const getGroupName = useCallback(
		(groupId: string) => {
			if (groupId === 'online') {
				return i18n._(ONLINE_DESCRIPTOR);
			}
			if (groupId === 'offline') {
				return i18n._(OFFLINE_DESCRIPTOR);
			}
			return guild.getRole(groupId)?.name ?? groupId;
		},
		[guild, i18n],
	);
	const commitRangeUpdate = useCallback(
		(scrollTop: number, clientHeight: number) => {
			const subscriptionBufferRows = Math.max(
				MIN_SUBSCRIPTION_BUFFER_ROWS,
				Math.ceil((clientHeight * MEMBER_LIST_SUBSCRIPTION_VIEWPORT_RATIO) / scaledMemberItemHeight),
			);
			const nextSubscriptionRanges = normalizeMemberListRanges([
				RESIDENT_SUBSCRIPTION_RANGE,
				...buildMemberListRangeWindow({
					scrollTop,
					clientHeight,
					rowHeight: scaledMemberItemHeight,
					rowOffsets,
					bufferRows: subscriptionBufferRows,
					overscanPages: SUBSCRIPTION_OVERSCAN_PAGES,
					totalRows: totalRows > 0 ? totalRows : undefined,
				}),
			]);
			const renderSpan = quantizeMemberListScrollSpan(scrollTop, clientHeight, scaledScrollChunk);
			const nextRenderRanges = buildMemberListRenderWindow({
				scrollTop: renderSpan.top,
				clientHeight: renderSpan.height,
				rowHeight: scaledMemberItemHeight,
				rowOffsets,
				bufferRows: 0,
				totalRows: totalRows > 0 ? totalRows : undefined,
			});
			if (!areNormalizedMemberListRangesEqual(nextRenderRanges, renderRangesRef.current)) {
				renderRangesRef.current = nextRenderRanges;
				setRenderWindowRanges(nextRenderRanges);
			}
			if (!areNormalizedMemberListRangesEqual(nextSubscriptionRanges, subscriptionRangesRef.current)) {
				subscriptionRangesRef.current = nextSubscriptionRanges;
				subscribe(nextSubscriptionRanges);
			}
		},
		[subscribe, totalRows, rowOffsets, scaledMemberItemHeight, scaledScrollChunk, zoomLevel],
	);
	const flushScrollRangeUpdate = useCallback(() => {
		scrollFrameRef.current = null;
		const metrics = pendingScrollMetricsRef.current;
		pendingScrollMetricsRef.current = null;
		if (!metrics) {
			return;
		}
		commitRangeUpdate(metrics.scrollTop, metrics.clientHeight);
	}, [commitRangeUpdate]);
	const scheduleRangeUpdate = useCallback(
		(scrollTop: number, clientHeight: number) => {
			pendingScrollMetricsRef.current = {scrollTop, clientHeight};
			if (scrollFrameRef.current != null) {
				return;
			}
			scrollFrameRef.current = window.requestAnimationFrame(flushScrollRangeUpdate);
		},
		[flushScrollRangeUpdate],
	);
	const scheduleRangeUpdateFromScroller = useCallback(() => {
		const scrollerState = scrollerRef.current?.readViewportMetrics();
		if (!scrollerState) {
			return;
		}
		scheduleRangeUpdate(scrollerState.scrollTop, scrollerState.offsetHeight);
	}, [scheduleRangeUpdate]);
	const handleScroll = useCallback(
		(event: UIEvent<HTMLDivElement>) => {
			const target = event.currentTarget;
			if (anchorScrollTopRef.current != null && Math.abs(anchorScrollTopRef.current - target.scrollTop) < 1) {
				anchorScrollTopRef.current = null;
			} else {
				anchorScrollTopRef.current = null;
				MemberSidebar.noteMemberListScroll(guild.id, channel.id);
			}
			rowAnchorsRef.current = pickRowAnchors(rowLayoutRef.current.rowTops, target.scrollTop);
			let viewportHeight = viewportHeightRef.current;
			if (viewportHeight == null) {
				viewportHeight = target.clientHeight;
				viewportHeightRef.current = viewportHeight;
			}
			scheduleRangeUpdate(target.scrollTop, viewportHeight);
			if (restoredScrollKeyRef.current === memberListIdentityKey) {
				rememberMemberListScroll(memberListIdentityKey, target.scrollTop);
			}
		},
		[scheduleRangeUpdate, memberListIdentityKey, guild.id, channel.id],
	);
	useLayoutEffect(() => {
		if (restoredScrollKeyRef.current === memberListIdentityKey || isInitialLoading || totalRows <= 0) return;
		const viewport = scrollerRef.current?.getViewportElement();
		if (!viewport) return;
		restoredScrollKeyRef.current = memberListIdentityKey;
		const saved = recallMemberListScroll(memberListIdentityKey);
		if (saved <= 0) return;
		viewport.scrollTop = saved;
		scheduleRangeUpdate(viewport.scrollTop, viewport.clientHeight);
	}, [memberListIdentityKey, isInitialLoading, totalRows, scheduleRangeUpdate]);
	useEffect(() => () => forgetMemberListScroll(memberListIdentityKey), [memberListIdentityKey]);
	useLayoutEffect(() => {
		const pending = pendingRowLayoutRef.current;
		pendingRowLayoutRef.current = null;
		if (pending == null) {
			return;
		}
		const viewport = scrollerRef.current?.getViewportElement();
		anchoredMotionSeqRef.current = pending.motionSeq;
		if (viewport != null && pending.shift !== 0) {
			viewport.scrollTop += pending.shift;
			anchorScrollTopRef.current = viewport.scrollTop;
		}
		rowLayoutRef.current = pending.layout;
		rowAnchorsRef.current = pickRowAnchors(pending.layout.rowTops, viewport?.scrollTop ?? 0);
	});
	const handleResize = useCallback(() => {
		viewportHeightRef.current = null;
		scheduleRangeUpdateFromScroller();
	}, [scheduleRangeUpdateFromScroller]);
	useEffect(() => {
		const initialSubscriptionRanges = INITIAL_SUBSCRIPTION_RANGES;
		const initialRenderRanges = initialMemberListRenderRanges();
		subscriptionRangesRef.current = initialSubscriptionRanges;
		renderRangesRef.current = initialRenderRanges;
		viewportHeightRef.current = null;
		setRenderWindowRanges((ranges) =>
			areNormalizedMemberListRangesEqual(ranges, initialRenderRanges) ? ranges : initialRenderRanges,
		);
	}, [memberListIdentityKey, guild.id]);
	useEffect(() => {
		scheduleRangeUpdateFromScroller();
	}, [scheduleRangeUpdateFromScroller, totalRows]);
	useEffect(() => {
		return () => {
			if (scrollFrameRef.current != null) {
				window.cancelAnimationFrame(scrollFrameRef.current);
				scrollFrameRef.current = null;
			}
			pendingScrollMetricsRef.current = null;
		};
	}, [memberListIdentityKey, guild.id]);
	if (lacksMemberViewPermission) {
		return (
			<MemberListContainer
				channelId={channel.id}
				identityKey={memberListIdentityKey}
				data-flx="channel.channel-members.lazy-member-list.member-list-container"
			>
				<MemberListHiddenFallback
					channel={channel}
					data-flx="channel.channel-members.lazy-member-list.member-list-hidden-fallback"
				/>
			</MemberListContainer>
		);
	}
	if (memberListUpdatesDisabled) {
		return (
			<MemberListContainer
				channelId={channel.id}
				identityKey={memberListIdentityKey}
				data-flx="channel.channel-members.lazy-member-list.member-list-container--2"
			>
				<MemberListUnavailableFallback data-flx="channel.channel-members.lazy-member-list.member-list-unavailable-fallback--2" />
			</MemberListContainer>
		);
	}
	if (isInitialLoading || !memberListState) {
		return (
			<MemberListContainer
				channelId={channel.id}
				identityKey={memberListIdentityKey}
				data-flx="channel.channel-members.lazy-member-list.member-list-container--3"
			>
				<MemberListSkeleton
					variant={MemberListSkeletonVariant.GUILD}
					memberGroups={rememberedMemberGroups}
					data-flx="channel.channel-members.lazy-member-list.member-list-skeleton"
				/>
			</MemberListContainer>
		);
	}
	const renderedRows: Array<{key: string; node: ReactNode}> = [];
	const rowTops = new Map<string, number>();
	const renderedMemberIds = new Set<string>();
	const previousLayout =
		rowLayoutRef.current.identityKey === memberListIdentityKey ? rowLayoutRef.current : EMPTY_ROW_LAYOUT;
	const tracksEnteringRows = rowsAnimating && renderRangesKey === previousLayout.rangesKey;
	const now = tracksEnteringRows ? Date.now() : 0;
	const enterClassFor = (key: string): string | undefined => {
		if (!tracksEnteringRows) {
			return undefined;
		}
		if (!previousLayout.rowTops.has(key) && !enteredRowsRef.current.has(key)) {
			enteredRowsRef.current.set(key, now);
		}
		const enteredAt = enteredRowsRef.current.get(key);
		return enteredAt !== undefined && now - enteredAt < ROW_ENTER_MS ? styles.virtualRowEnter : undefined;
	};
	for (const [rangeStart, rangeEnd] of renderRanges) {
		const firstRow = Math.max(0, rangeStart);
		const lastRow = totalRows > 0 ? Math.min(rangeEnd, totalRows - 1) : -1;
		for (let rowIndex = firstRow; rowIndex <= lastRow; rowIndex += 1) {
			const rowTop = rowOffsets != null ? rowOffsets[rowIndex]! : rowIndex * scaledMemberItemHeight;
			const rowStyle = {transform: `translateY(${rowTop}px)`};

			if (layouts.length > 0) {
				const layout = getGroupLayoutForRow(layouts, rowIndex);
				if (!layout) {
					continue;
				}
				if (rowIndex === layout.headerRowIndex) {
					const group = groupById.get(layout.id) ?? {id: layout.id, count: layout.count};
					const role = group.id === 'online' || group.id === 'offline' ? null : (guild.getRole(group.id) ?? null);
					const groupKey = `group-${group.id}`;
					rowTops.set(groupKey, rowTop);
					renderedRows.push({
						key: groupKey,
						node: (
							<MemberListGroupHeader
								key={groupKey}
								ref={registerGroupHeading}
								groupId={group.id}
								guildRole={role}
								name={getGroupName(group.id)}
								count={group.count}
								className={clsx(styles.virtualRow, styles.virtualGroupRow, enterClassFor(groupKey))}
								style={rowStyle}
								data-flx="channel.channel-members.lazy-member-list.virtual-row"
							/>
						),
					});

					continue;
				}
			}
			const item = memberListState.items.get(rowIndex);
			if (!item) {
				renderedRows.push({
					key: `member-skeleton-${rowIndex}`,
					node: (
						<div
							key={`member-skeleton-${rowIndex}`}
							className={clsx(styles.virtualRow, styles.virtualMemberRow)}
							style={rowStyle}
							data-flx="channel.channel-members.lazy-member-list.virtual-row.skeleton--2"
						>
							<MemberListSkeletonRow
								index={rowIndex}
								variant={MemberListSkeletonVariant.GUILD}
								data-flx="channel.channel-members.lazy-member-list.member-list-skeleton-row--2"
							/>
						</div>
					),
				});
				continue;
			}
			const member = MemberSidebar.materializeItemMember(guild.id, item);
			if (!member) {
				continue;
			}
			const user = member.user;
			if (renderedMemberIds.has(user.id)) {
				continue;
			}
			renderedMemberIds.add(user.id);
			const displayName = member.nick
				? NicknameUtils.formatNicknameForStreamerMode(member.nick)
				: NicknameUtils.getNickname(user, guild.id);
			const roleColor = member.getColorString?.() ?? undefined;
			const memberKey = `member-${user.id}`;
			rowTops.set(memberKey, rowTop);
			renderedRows.push({
				key: memberKey,
				node: (
					<div
						key={memberKey}
						className={clsx(styles.virtualRow, styles.virtualMemberRow, enterClassFor(memberKey))}
						style={rowStyle}
						data-flx="channel.channel-members.lazy-member-list.virtual-row.member--2"
					>
						<MemberListItem
							user={user}
							channelId={channel.id}
							guildId={guild.id}
							guildMember={member}
							isOwner={guild.isOwner(user.id)}
							roleColor={roleColor}
							displayName={displayName}
							disableBackdrop={true}
							data-flx="channel.channel-members.lazy-member-list.virtual-row.member-list-item--2"
						/>
					</div>
				),
			});
		}
	}
	const anchorShift =
		motion?.anchor === true && motionSeq !== anchoredMotionSeqRef.current && previousLayout !== EMPTY_ROW_LAYOUT
			? resolveAnchorShift(rowAnchorsRef.current, rowTops, ANCHOR_MAX_ROW_SHIFT * scaledMemberItemHeight)
			: 0;
	const rowMotion = rowsAnimating && anchorShift === 0;
	if (rowsAnimating) {
		const previousOrder = new Map<string, number>();
		for (const key of previousLayout.order) {
			previousOrder.set(key, previousOrder.size);
		}
		renderedRows.sort(
			(left, right) =>
				(previousOrder.get(left.key) ?? Number.MAX_SAFE_INTEGER) -
				(previousOrder.get(right.key) ?? Number.MAX_SAFE_INTEGER),
		);
	} else if (enteredRowsRef.current.size > 0) {
		enteredRowsRef.current.clear();
	}
	pendingRowLayoutRef.current = {
		layout: {
			identityKey: memberListIdentityKey,
			rowTops,
			order: renderedRows.map((row) => row.key),
			rangesKey: renderRangesKey,
		},
		motionSeq,
		shift: anchorShift,
	};
	const virtualRows = renderedRows.map((row) => row.node);
	return (
		<MemberListContainer
			channelId={channel.id}
			identityKey={memberListIdentityKey}
			scrollerRef={scrollerRef}
			onScroll={handleScroll}
			onResize={handleResize}
			estimatedContentSize={contentHeight}
			data-flx="channel.channel-members.lazy-member-list.member-list-container--4"
		>
			<div
				className={clsx(styles.virtualListContent, rowMotion && styles.virtualListAnimating)}
				style={{...MEMBER_LIST_METRICS_STYLE, height: `${contentHeight}px`}}
				data-flx="channel.channel-members.lazy-member-list.virtual-list-content"
			>
				{virtualRows}
			</div>
		</MemberListContainer>
	);
});

interface ChannelMembersProps {
	guild?: Guild | null;
	channel: Channel;
}

const GroupDMChannelMembers = observer(function GroupDMChannelMembers({channel}: {channel: Channel}) {
	const currentUserId = Authentication.currentUserId;
	const allUserIds = currentUserId ? [currentUserId, ...channel.recipientIds] : channel.recipientIds;
	const users = allUserIds.map((id) => Users.getUser(id)).filter((user): user is User => user != null);
	const memberGroups = MemberListUtils.getGroupDMMemberGroups(users);
	const memberGroupContentKey = memberGroups
		.map((group) => `${group.id}:${group.displayName}:${group.count}`)
		.join(',');
	const {groupHeadingWidths, registerGroupHeading, captureGroupHeadingWidths} = useGroupHeadingWidthTracking();
	useSkeletonLayoutReport(() => {
		captureGroupHeadingWidths();
		reportSkeletonMemberLayout(
			channel.id,
			SkeletonMemberSurfaceKind.GROUP_DM,
			memberGroups.map((group) => ({
				rowCount: group.count,
				headingWidthPx: groupHeadingWidths.get(group.id) ?? SKELETON_UNMEASURED_WIDTH_PX,
				subtextFlags: group.users.map((user) => hasVisibleCompactMemberCustomStatus(Presence.getCustomStatus(user.id))),
			})),
		);
	}, `${channel.id}|${memberGroupContentKey}`);
	return (
		<OutlineFrame hideTopBorder data-flx="channel.channel-members.outline-frame">
			<MemberListContainer channelId={channel.id} data-flx="channel.channel-members.member-list-container">
				{memberGroups.map((group) => (
					<GroupDMMemberListGroup
						key={group.id}
						group={group}
						channelId={channel.id}
						ownerId={channel.ownerId}
						onHeadingRef={registerGroupHeading}
						data-flx="channel.channel-members.group-dm-member-list-group"
					/>
				))}
			</MemberListContainer>
		</OutlineFrame>
	);
});

export const ChannelMembers = observer(function ChannelMembers({guild = null, channel}: ChannelMembersProps) {
	useLinguiRuntime();
	if (channel.type === ChannelTypes.GROUP_DM) {
		return <GroupDMChannelMembers channel={channel} data-flx="channel.channel-members.group-dm-channel-members" />;
	}
	if (!guild) {
		return null;
	}
	const frameSides = guild ? {left: false} : undefined;
	return (
		<OutlineFrame hideTopBorder sides={frameSides} data-flx="channel.channel-members.outline-frame--2">
			{guild.visiting ? (
				<MemberListUnavailableFallback variant="visiting" data-flx="channel.channel-members.visiting-fallback" />
			) : (
				<LazyMemberList guild={guild} channel={channel} data-flx="channel.channel-members.lazy-member-list" />
			)}
		</OutlineFrame>
	);
});
