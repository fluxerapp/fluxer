// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {Typing} from '@app/features/channel/components/ChannelTyping';
import styles from '@app/features/channel/components/TypingUsers.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import messageStyles from '@app/features/theme/styles/Message.module.css';
import RollingTypingStore from '@app/features/typing/rolling/RollingTypingStore';
import {getRollingTypingAnnouncement, getRollingTypingText} from '@app/features/typing/rolling/RollingTypingText';
import {TYPING_ROLLING_OVERFLOW_SLACK_PX} from '@app/features/typing/rolling/TypingSendThrottle';
import {AvatarStack} from '@app/features/ui/avatars/AvatarStack';
import {resolveAvatarStackGeometry} from '@app/features/ui/avatars/AvatarStackGeometry';
import {appZoomPx} from '@app/features/ui/utils/AppZoomUtils';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import {splitGraphemes} from '@fluxer/constants/src/GraphemeUtils';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {type CSSProperties, type ReactNode, type RefObject, useLayoutEffect, useRef, useState} from 'react';

const TYPING_AVATAR_MAX_VISIBLE = 3;
const TYPING_AVATAR_SIZE_PX = 12;
const TYPING_AVATAR_OVERFLOW_CAP = 99;
const TYPING_AVATAR_GLIDE_MS = 150;
const typingAvatarGeometry = resolveAvatarStackGeometry(TYPING_AVATAR_SIZE_PX);
const avatarSlotStyle = {
	'--typing-avatar-size': typingAvatarGeometry.sizeRem,
	'--typing-avatar-overlap': typingAvatarGeometry.overlapRem,
	'--typing-avatar-outline': typingAvatarGeometry.outlineRem,
	'--typing-avatar-step': typingAvatarGeometry.stepRem,
} as CSSProperties;
const TYPING_NAME_MIN_WIDTH_PX = 64;
const TYPING_SINGLE_NAME_MIN_WIDTH_PX = 24;
const TYPING_NAME_ELLIPSIS = '\u2026';
const EMPTY_TYPING_USER_RECORDS: ReadonlyArray<User> = Object.freeze([]);

export const getTypingText = (i18n: I18n, typingUsers: ReadonlyArray<User>, channel: Channel): ReactNode =>
	getRollingTypingText(i18n, typingUsers, channel, false);

export const usePresentableTypingUsers = (channel: Channel): ReadonlyArray<User> => {
	const typingUserIds = RollingTypingStore.getTypingUserIds(channel.id);
	if (typingUserIds.length === 0) {
		return EMPTY_TYPING_USER_RECORDS;
	}
	const typingUsers: Array<User> = [];
	for (const userId of typingUserIds) {
		const user = Users.getUser(userId);
		if (user) {
			typingUsers.push(user);
		}
	}
	return typingUsers;
};

function getNameWidthCap(nameWidths: ReadonlyArray<number>, budget: number): number | null {
	const sorted = [...nameWidths].sort((left, right) => left - right);
	let remaining = budget;
	for (let index = 0; index < sorted.length; index++) {
		const share = remaining / (sorted.length - index);
		if (sorted[index] > share) {
			return Math.floor(share);
		}
		remaining -= sorted[index];
	}
	return null;
}

type TypingTextFit = {overflowing: boolean; displayNames: ReadonlyArray<string> | null};

const FITS_WITHOUT_CAP: TypingTextFit = {overflowing: false, displayNames: null};

function measureProbeWidth(probe: HTMLElement, text: string): number {
	probe.textContent = text;
	return probe.getBoundingClientRect().width;
}

function truncateNameToWidth(probe: HTMLElement, name: string, maxWidth: number): string {
	if (measureProbeWidth(probe, name) <= maxWidth) {
		return name;
	}
	const graphemes = splitGraphemes(name);
	let low = 1;
	let high = graphemes.length - 1;
	let best = `${graphemes[0] ?? ''}${TYPING_NAME_ELLIPSIS}`;
	while (low <= high) {
		const middle = Math.floor((low + high) / 2);
		const candidate = `${graphemes.slice(0, middle).join('').trimEnd()}${TYPING_NAME_ELLIPSIS}`;
		if (measureProbeWidth(probe, candidate) <= maxWidth) {
			best = candidate;
			low = middle + 1;
		} else {
			high = middle - 1;
		}
	}
	return best;
}

function fitNameWidthCap(
	nameWidths: ReadonlyArray<number>,
	fixedWidth: number,
	availableWidth: number,
	minWidth: number,
): {nameWidthCap: number | null} | null {
	if (nameWidths.length === 0) {
		return fixedWidth > availableWidth ? null : {nameWidthCap: null};
	}
	const nameWidthCap = getNameWidthCap(nameWidths, availableWidth - fixedWidth);
	if (nameWidthCap === null) {
		return {nameWidthCap: null};
	}
	return nameWidthCap < minWidth ? null : {nameWidthCap};
}

function getDisplayNames(
	names: ReadonlyArray<HTMLElement>,
	probe: HTMLElement,
	nameWidthCap: number | null,
): ReadonlyArray<string> | null {
	if (names.length === 0) {
		return null;
	}
	const defaultCap = Number.parseFloat(getComputedStyle(names[0]).maxWidth);
	const cap = Number.isFinite(defaultCap) ? Math.min(defaultCap, nameWidthCap ?? defaultCap) : nameWidthCap;
	if (cap === null) {
		return null;
	}
	const displayNames = names.map((name) => truncateNameToWidth(probe, name.textContent ?? '', cap));
	probe.textContent = '';
	return displayNames.every((name, index) => name === names[index].textContent) ? null : displayNames;
}

function measureTypingTextFit(
	container: HTMLElement,
	row: HTMLElement,
	text: HTMLElement,
	measure: HTMLElement,
	probe: HTMLElement,
	typingUserCount: number,
): TypingTextFit {
	const chromeWidth = row.getBoundingClientRect().width - text.getBoundingClientRect().width;
	const availableWidth = container.clientWidth - chromeWidth - TYPING_ROLLING_OVERFLOW_SLACK_PX;
	const names = Array.from(measure.querySelectorAll<HTMLElement>(`.${CSS.escape(styles.username)}`));
	const nameWidths = names.map((name) => name.getBoundingClientRect().width);
	const fixedWidth = measure.getBoundingClientRect().width - nameWidths.reduce((total, width) => total + width, 0);
	const singleNameMinWidth = appZoomPx(TYPING_SINGLE_NAME_MIN_WIDTH_PX, container.ownerDocument);
	const minWidth =
		typingUserCount === 1 ? singleNameMinWidth : appZoomPx(TYPING_NAME_MIN_WIDTH_PX, container.ownerDocument);
	const fit = fitNameWidthCap(nameWidths, fixedWidth, availableWidth, minWidth);
	if (fit !== null) {
		return {overflowing: false, displayNames: getDisplayNames(names, probe, fit.nameWidthCap)};
	}
	if (typingUserCount === 1) {
		return {overflowing: false, displayNames: getDisplayNames(names, probe, singleNameMinWidth)};
	}
	return {overflowing: true, displayNames: null};
}

type AvatarSlotLayout = {width: number; visibleCount: number; showsOverflow: boolean};

type AvatarSlotSnapshot = AvatarSlotLayout & {clone: HTMLElement};

function getAvatarEnterKeyframes(startX: number): Array<Keyframe> {
	return [
		{opacity: 0, transform: `translateX(${startX}px) scale(0.8)`},
		{opacity: 0, transform: `translateX(${startX * 0.8}px) scale(0.8)`, offset: 0.2},
		{opacity: 1, transform: 'translateX(0) scale(1)'},
	];
}

function getAvatarLeaveKeyframes(endX: number): Array<Keyframe> {
	return [
		{opacity: 1, transform: 'translateX(0) scale(1)'},
		{opacity: 0, transform: `translateX(${endX}px) scale(0.8)`},
	];
}

function getLogicalLead(element: Element, slotRect: DOMRect, direction: number): number {
	const rect = element.getBoundingClientRect();
	return direction === 1 ? rect.left - slotRect.left : slotRect.right - rect.right;
}

const AVATAR_SLOT_TIMING: KeyframeAnimationOptions = {duration: TYPING_AVATAR_GLIDE_MS, easing: 'ease-out'};

function getAvatarSlotParts(slot: Element): {avatars: Array<Element>; overflow: Element | null} {
	const overflow = slot.querySelector(`:scope > .${CSS.escape(styles.avatarOverflow)}`);
	const stack = slot.firstElementChild === overflow ? null : slot.firstElementChild;
	return {avatars: stack === null ? [] : Array.from(stack.children), overflow};
}

function snapshotAvatarSlot(slot: HTMLElement, layout: AvatarSlotLayout): AvatarSlotSnapshot {
	const clone = slot.cloneNode(true) as HTMLElement;
	for (const leaving of clone.querySelectorAll(`.${CSS.escape(styles.avatarSlotLeaving)}`)) {
		leaving.remove();
	}
	return {...layout, clone};
}

function animateAvatarSlotChange(
	slot: HTMLElement,
	text: HTMLElement,
	previous: AvatarSlotSnapshot,
	next: AvatarSlotLayout,
): void {
	const direction = getComputedStyle(text).direction === 'rtl' ? -1 : 1;
	const offset = (previous.width - next.width) * direction;
	if (offset !== 0) {
		text.animate([{transform: `translateX(${offset}px)`}, {transform: 'translateX(0)'}], {
			...AVATAR_SLOT_TIMING,
			composite: 'add',
		});
	}
	const slotRect = slot.getBoundingClientRect();
	const growth = Math.max(0, next.width - previous.width);
	const shrink = Math.max(0, previous.width - next.width);
	const current = getAvatarSlotParts(slot);
	const entering = current.avatars.slice(previous.visibleCount, next.visibleCount);
	if (next.showsOverflow && !previous.showsOverflow && current.overflow !== null) {
		entering.push(current.overflow);
	}
	for (const item of entering) {
		const startX = -Math.min(growth, getLogicalLead(item, slotRect, direction)) * direction;
		item.animate(getAvatarEnterKeyframes(startX), AVATAR_SLOT_TIMING);
	}
	const leaving = previous.clone;
	const leavingParts = getAvatarSlotParts(leaving);
	const leavingItems: Array<Element> = [];
	for (const [index, avatar] of leavingParts.avatars.entries()) {
		if (index < next.visibleCount) {
			(avatar as HTMLElement).style.visibility = 'hidden';
		} else {
			leavingItems.push(avatar);
		}
	}
	if (leavingParts.overflow !== null) {
		if (next.showsOverflow) {
			(leavingParts.overflow as HTMLElement).style.visibility = 'hidden';
		} else {
			leavingItems.push(leavingParts.overflow);
		}
	}
	if (leavingItems.length === 0) {
		return;
	}
	leaving.classList.add(styles.avatarSlotLeaving);
	leaving.setAttribute('aria-hidden', 'true');
	leaving.setAttribute('inert', '');
	leaving.dataset.flx = 'channel.typing-users.avatar-slot-leaving';
	slot.append(leaving);
	const animations = leavingItems.map((item) => {
		const endX = -Math.min(shrink, getLogicalLead(item, slotRect, direction)) * direction;
		return item.animate(getAvatarLeaveKeyframes(endX), {...AVATAR_SLOT_TIMING, fill: 'forwards'});
	});
	void Promise.allSettled(animations.map((animation) => animation.finished)).then(() => leaving.remove());
}

function isSameFit(left: TypingTextFit, right: TypingTextFit): boolean {
	return (
		left.overflowing === right.overflowing && left.displayNames?.join('\u0000') === right.displayNames?.join('\u0000')
	);
}

interface TypingUsersProps {
	channel: Channel;
	withText?: boolean;
	showAvatars?: boolean;
	overflowContainerRef?: RefObject<HTMLElement | null>;
}

export const TypingUsers = observer(
	({channel, withText = true, showAvatars = true, overflowContainerRef}: TypingUsersProps) => {
		const {i18n} = useLingui();
		const typingUsers = usePresentableTypingUsers(channel);
		const rowRef = useRef<HTMLDivElement>(null);
		const textRef = useRef<HTMLSpanElement>(null);
		const measureRef = useRef<HTMLSpanElement>(null);
		const probeRef = useRef<HTMLSpanElement>(null);
		const avatarSlotRef = useRef<HTMLDivElement>(null);
		const avatarSlotSnapshotRef = useRef<AvatarSlotSnapshot | null>(null);
		const [fit, setFit] = useState<TypingTextFit>(FITS_WITHOUT_CAP);
		const measuresOverflow = withText && typingUsers.length > 0;
		const typingUserCount = typingUsers.length;
		const typingUsersKey = typingUsers.map((user) => user.id).join(',');
		useLayoutEffect(() => {
			const container = overflowContainerRef?.current ?? null;
			const row = rowRef.current;
			const text = textRef.current;
			const measure = measureRef.current;
			const probe = probeRef.current;
			if (
				!measuresOverflow ||
				container === null ||
				row === null ||
				text === null ||
				measure === null ||
				probe === null
			) {
				setFit(FITS_WITHOUT_CAP);
				return;
			}
			const evaluate = () => {
				const next = measureTypingTextFit(container, row, text, measure, probe, typingUserCount);
				setFit((previous) => (isSameFit(previous, next) ? previous : next));
			};
			evaluate();
			const resizeObserver = new ResizeObserver(evaluate);
			resizeObserver.observe(container);
			resizeObserver.observe(measure);
			return () => resizeObserver.disconnect();
		}, [measuresOverflow, overflowContainerRef, typingUserCount, typingUsersKey]);
		const visibleAvatarCount =
			typingUsers.length > TYPING_AVATAR_MAX_VISIBLE ? TYPING_AVATAR_MAX_VISIBLE - 1 : typingUsers.length;
		const hiddenAvatarCount = typingUsers.length - visibleAvatarCount;
		const showsAvatarOverflow = hiddenAvatarCount > 0;
		const reducedMotion = Accessibility.useReducedMotion;
		useLayoutEffect(() => {
			const slot = avatarSlotRef.current;
			const text = textRef.current;
			const previous = avatarSlotSnapshotRef.current;
			if (slot === null || text === null) {
				avatarSlotSnapshotRef.current = null;
				return;
			}
			const layout: AvatarSlotLayout = {
				width: slot.getBoundingClientRect().width,
				visibleCount: visibleAvatarCount,
				showsOverflow: showsAvatarOverflow,
			};
			if (
				previous !== null &&
				!reducedMotion &&
				(previous.visibleCount !== layout.visibleCount || previous.showsOverflow !== layout.showsOverflow)
			) {
				animateAvatarSlotChange(slot, text, previous, layout);
			}
			avatarSlotSnapshotRef.current = snapshotAvatarSlot(slot, layout);
		});
		if (typingUsers.length === 0) {
			return null;
		}
		return (
			<div
				className={`${messageStyles.typingContainer} ${messageStyles.typingCluster} ${messageStyles.typingClusterComposerStatus}`}
				data-flx="channel.typing-users.div"
			>
				<div ref={rowRef} className={styles.composerStatus} data-flx="channel.typing-users.div--2">
					<div className={messageStyles.typingIndicator} data-flx="channel.typing-users.div--3">
						<Typing
							className={styles.typing}
							size={20}
							style={{
								height: 'var(--typing-indicator-animation-size)',
								width: 'var(--typing-indicator-animation-size)',
							}}
							data-flx="channel.typing-users.typing"
						/>
					</div>
					{withText && (
						<>
							{showAvatars && (
								<div
									ref={avatarSlotRef}
									className={`${messageStyles.typingAvatarContainer} ${styles.avatarSlot}`}
									style={avatarSlotStyle}
									data-flx="channel.typing-users.avatar-slot"
								>
									<AvatarStack
										size={TYPING_AVATAR_SIZE_PX}
										maxVisible={visibleAvatarCount}
										users={typingUsers.slice(0, visibleAvatarCount)}
										guildId={channel.guildId}
										channelId={channel.id}
										data-flx="channel.typing-users.avatar-stack"
									/>
									{hiddenAvatarCount > 0 && (
										<span
											aria-hidden={true}
											className={styles.avatarOverflow}
											data-flx="channel.typing-users.avatar-overflow"
										>
											{getCachedNumberFormat(i18n.locale, {signDisplay: 'always'}).format(
												Math.min(hiddenAvatarCount, TYPING_AVATAR_OVERFLOW_CAP),
											)}
										</span>
									)}
								</div>
							)}
							<span
								ref={textRef}
								aria-hidden={true}
								className={messageStyles.typingText}
								data-flx="channel.typing-users.span"
							>
								{getRollingTypingText(
									i18n,
									typingUsers,
									channel,
									measuresOverflow && fit.overflowing,
									measuresOverflow ? fit.displayNames : null,
								)}
							</span>
							{measuresOverflow && (
								<span aria-hidden={true} className={styles.measureClip} data-flx="channel.typing-users.measure-clip">
									<span
										ref={measureRef}
										className={`${messageStyles.typingText} ${styles.measure}`}
										data-flx="channel.typing-users.measure"
									>
										{getRollingTypingText(i18n, typingUsers, channel, false)}
									</span>
									<span
										className={`${messageStyles.typingText} ${styles.measure}`}
										data-flx="channel.typing-users.name-probe"
									>
										<span
											ref={probeRef}
											className={`${styles.username} ${styles.probe}`}
											data-flx="channel.typing-users.username"
										/>
									</span>
								</span>
							)}
						</>
					)}
				</div>
			</div>
		);
	},
);

export const TypingAnnouncer = observer(({channel}: {channel: Channel}) => {
	const {i18n} = useLingui();
	const typingUsers = usePresentableTypingUsers(channel);
	return (
		<span className={styles.srOnly} aria-live="polite" aria-atomic={true} data-flx="channel.typing-users.announcer">
			{getRollingTypingAnnouncement(i18n, typingUsers, channel)}
		</span>
	);
});
