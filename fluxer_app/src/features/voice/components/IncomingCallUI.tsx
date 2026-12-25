// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import ScreenReaderAnnouncements from '@app/features/accessibility/state/ScreenReaderAnnouncements';
import {GroupDMAvatar} from '@app/features/app/components/shared/GroupDMAvatar';
import type {Channel} from '@app/features/channel/models/Channel';
import * as ChannelUtils from '@app/features/channel/utils/ChannelUtils';
import {INCOMING_CALL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import type {KeyCombo} from '@app/features/input/state/InputKeybind';
import Keybind from '@app/features/input/state/InputKeybind';
import {formatAriaKeyShortcut} from '@app/features/input/utils/KeybindUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Avatar as UserAvatar} from '@app/features/ui/components/Avatar';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {KeybindHint} from '@app/features/ui/keybind_hint/KeybindHint';
import {getReducedMotionProps, type MotionAnimation} from '@app/features/ui/utils/ReducedMotionAnimation';
import type {User} from '@app/features/user/models/User';
import type {IncomingCallMode} from '@app/features/voice/components/IncomingCallPlacement';
import styles from '@app/features/voice/components/IncomingCallUI.module.css';
import {useIncomingCallDrag} from '@app/features/voice/components/useIncomingCallDrag';
import type {VoiceJoinInputEvent} from '@app/features/voice/engine/VoiceJoinGuards';
import {
	INCOMING_CALL_ACCEPT_ACTION_DESCRIPTOR,
	INCOMING_CALL_DECLINE_ACTION_DESCRIPTOR,
	INCOMING_CALL_FROM_DESCRIPTOR,
	INCOMING_VIDEO_CALL_DESCRIPTOR,
	INCOMING_VIDEO_CALL_FROM_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {PhoneDisconnectIcon, PhoneIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {motion, useDragControls} from 'framer-motion';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useId, useRef} from 'react';

const EASE: [number, number, number, number] = [0.32, 0.72, 0, 1];

const FLOATING_MOTION: MotionAnimation = {
	initial: {opacity: 0, scale: 0.97},
	animate: {opacity: 1, scale: 1},
	exit: {opacity: 0, scale: 0.98},
	transition: {duration: 0.18, ease: EASE},
};

const BANNER_MOTION: MotionAnimation = {
	initial: {opacity: 0, y: remFromPx(-12)},
	animate: {opacity: 1, y: remFromPx(0)},
	exit: {opacity: 0, y: remFromPx(-12)},
	transition: {duration: 0.2, ease: EASE},
};

const SWIPE_DISTANCE = 32;
const SWIPE_VELOCITY = 400;

function startsOnControl(target: EventTarget | null): boolean {
	return target instanceof Element && target.closest('button, a') !== null;
}

function hasKey(combo: KeyCombo): boolean {
	return Boolean(combo.key || combo.code);
}

interface CallActionProps {
	kind: 'accept' | 'decline';
	label: string;
	combo: KeyCombo;
	onClick: (event: VoiceJoinInputEvent) => void;
}

const CallAction: React.FC<CallActionProps> = ({kind, label, combo, onClick}) => {
	const Icon = kind === 'accept' ? PhoneIcon : PhoneDisconnectIcon;
	return (
		<FocusRing offset={-2} data-flx="voice.incoming-call-ui.call-action.focus-ring">
			<button
				type="button"
				className={clsx(styles.action, kind === 'accept' ? styles.accept : styles.decline)}
				aria-label={label}
				aria-keyshortcuts={hasKey(combo) ? formatAriaKeyShortcut(combo) : undefined}
				onClick={onClick}
				data-flx="voice.incoming-call-ui.call-action.action.click.button"
			>
				<Icon size={remFromPx(20)} weight="fill" aria-hidden data-flx="voice.incoming-call-ui.call-action.icon" />
			</button>
		</FocusRing>
	);
};

interface ShortcutProps {
	label: string;
	combo: KeyCombo;
}

const Shortcut: React.FC<ShortcutProps> = ({label, combo}) => {
	if (!hasKey(combo)) return null;
	return (
		<span className={styles.shortcut} data-flx="voice.incoming-call-ui.shortcut.shortcut">
			{label}
			<span className={styles.keys} data-flx="voice.incoming-call-ui.shortcut.keys">
				<KeybindHint combo={combo} data-flx="voice.incoming-call-ui.shortcut.keybind-hint" />
			</span>
		</span>
	);
};

export interface IncomingCallUIProps {
	channel: Channel;
	initiator: User | null;
	video: boolean;
	mode: IncomingCallMode;
	onAccept: (event: VoiceJoinInputEvent) => void;
	onDecline: () => void;
	onIgnore: () => void;
}

export const IncomingCallUI: React.FC<IncomingCallUIProps> = observer(
	({channel, initiator, video, mode, onAccept, onDecline, onIgnore}) => {
		const {i18n} = useLingui();
		const statusId = useId();
		const banner = mode === 'banner';
		const cardRef = useRef<HTMLDivElement>(null);
		const drag = useIncomingCallDrag(mode, cardRef);
		const dragControls = useDragControls();
		const name = ChannelUtils.getDMDisplayName(channel);
		const status = i18n._(video ? INCOMING_VIDEO_CALL_DESCRIPTOR : INCOMING_CALL_DESCRIPTOR);
		const announcement = i18n._(video ? INCOMING_VIDEO_CALL_FROM_DESCRIPTOR : INCOMING_CALL_FROM_DESCRIPTOR, {name});
		const acceptLabel = i18n._(INCOMING_CALL_ACCEPT_ACTION_DESCRIPTOR);
		const declineLabel = i18n._(INCOMING_CALL_DECLINE_ACTION_DESCRIPTOR);
		const acceptCombo = Keybind.getByAction('voice_answer_call').combo;
		const declineCombo = Keybind.getByAction('voice_decline_call').combo;
		const showShortcuts = !banner && !Accessibility.hideKeyboardHints && (hasKey(acceptCombo) || hasKey(declineCombo));
		useEffect(() => {
			ScreenReaderAnnouncements.announce(announcement);
		}, [channel.id]);
		let avatar: React.ReactNode = null;
		if (channel.type === ChannelTypes.GROUP_DM) {
			avatar = (
				<GroupDMAvatar
					channel={channel}
					size={40}
					disableStatusIndicator
					data-flx="voice.incoming-call-ui.group-dm-avatar"
				/>
			);
		} else if (initiator) {
			avatar = <UserAvatar user={initiator} size={40} data-flx="voice.incoming-call-ui.user-avatar" />;
		}
		const dialogProps = {
			role: 'dialog',
			'aria-modal': false,
			'aria-label': announcement,
			'aria-describedby': statusId,
			'data-incoming-call': mode,
		} as const;
		const content = (
			<>
				<div className={styles.row} data-flx="voice.incoming-call-ui.row">
					<div className={styles.avatar} data-flx="voice.incoming-call-ui.avatar">
						{avatar}
					</div>
					<div className={styles.text} data-flx="voice.incoming-call-ui.text">
						<div className={styles.name} data-flx="voice.incoming-call-ui.name">
							<bdi data-flx="voice.incoming-call-ui.bdi">{name}</bdi>
						</div>
						<div id={statusId} className={styles.status} data-flx="voice.incoming-call-ui.status">
							{status}
						</div>
					</div>
					<div className={styles.actions} data-flx="voice.incoming-call-ui.actions">
						<CallAction
							kind="decline"
							label={declineLabel}
							combo={declineCombo}
							onClick={onDecline}
							data-flx="voice.incoming-call-ui.call-action.decline"
						/>
						<CallAction
							kind="accept"
							label={acceptLabel}
							combo={acceptCombo}
							onClick={onAccept}
							data-flx="voice.incoming-call-ui.call-action.accept"
						/>
					</div>
				</div>
				{showShortcuts && (
					<div className={styles.shortcuts} aria-hidden data-flx="voice.incoming-call-ui.shortcuts">
						<Shortcut label={declineLabel} combo={declineCombo} data-flx="voice.incoming-call-ui.shortcut" />
						<Shortcut label={acceptLabel} combo={acceptCombo} data-flx="voice.incoming-call-ui.shortcut--2" />
					</div>
				)}
			</>
		);
		if (banner) {
			return (
				<div className={styles.bannerSlot} data-flx="voice.incoming-call-ui.banner-slot">
					<motion.div
						ref={cardRef}
						data-flx="voice.incoming-call-ui.card"
						{...dialogProps}
						className={clsx(styles.card, styles.banner)}
						drag="y"
						dragControls={dragControls}
						dragListener={false}
						dragConstraints={{top: 0, bottom: 0}}
						dragElastic={{top: 0.6, bottom: 0.05}}
						onPointerDown={(event) => {
							if (!startsOnControl(event.target)) dragControls.start(event);
						}}
						onDragEnd={(_, info) => {
							if (info.offset.y < -SWIPE_DISTANCE || info.velocity.y < -SWIPE_VELOCITY) onIgnore();
						}}
						{...getReducedMotionProps(BANNER_MOTION, Accessibility.useReducedMotion)}
					>
						{content}
					</motion.div>
				</div>
			);
		}
		return (
			<motion.div
				className={styles.floating}
				style={{x: drag.x, y: drag.y, visibility: drag.placed ? 'visible' : 'hidden'}}
				data-flx="voice.incoming-call-ui.floating"
			>
				<motion.div
					ref={cardRef}
					data-flx="voice.incoming-call-ui.card.pointer-down"
					{...dialogProps}
					className={clsx(styles.card, drag.dragging && styles.dragging)}
					onPointerDown={drag.onPointerDown}
					{...getReducedMotionProps(FLOATING_MOTION, Accessibility.useReducedMotion)}
				>
					{content}
				</motion.div>
			</motion.div>
		);
	},
);
