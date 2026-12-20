// SPDX-License-Identifier: AGPL-3.0-or-later

import {useMergeRefs} from '@app/features/app/hooks/useMergeRefs';
import * as ReactionCommands from '@app/features/messaging/commands/ReactionCommands';
import {MessageReactionsModal} from '@app/features/messaging/components/modals/MessageReactionsModal';
import {useReactionUsers} from '@app/features/messaging/hooks/useMessageReactionStore';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import {getReactionTooltip, useEmojiURL} from '@app/features/messaging/utils/ReactionUtils';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {EmojiTooltipContent} from '@app/features/ui/emoji_tooltip_content/EmojiTooltipContent';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import {HoverFloatingTooltipSurface} from '@app/features/ui/tooltip/HoverFloatingTooltipSurface';
import {useHoverFloatingTooltip} from '@app/features/ui/tooltip/useHoverFloatingTooltip';
import type {MessageReaction} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import React, {useEffect, useLayoutEffect, useRef, useState} from 'react';

const CLICK_TO_VIEW_ALL_REACTIONS_DESCRIPTOR = msg({
	message: 'Click to view all reactions',
	comment: 'Label in the reaction tooltip popout.',
});
interface ReactionTooltipProps {
	message: Message;
	reaction: MessageReaction;
	children: React.ReactElement<
		Record<string, unknown> & {
			ref?: React.Ref<HTMLElement>;
			onPointerEnter?: React.PointerEventHandler<HTMLElement>;
			onFocus?: React.FocusEventHandler<HTMLElement>;
		}
	>;
	hoveredEmojiUrl?: string | null;
	onTooltipHoverChange?: (hovering: boolean) => void;
}

export function ReactionTooltip({children, ...props}: ReactionTooltipProps) {
	const [armed, setArmed] = useState<{focusTarget: HTMLElement | null} | null>(null);
	const [referenceProps, setReferenceProps] = useState<Record<string, unknown> | null>(null);
	const targetRef = useRef<HTMLElement | null>(null);
	const child = React.Children.only(children);
	const mergedRef = useMergeRefs([targetRef, child.props.ref]);
	const triggerProps = referenceProps ?? {
		onPointerEnter: (event: React.PointerEvent<HTMLElement>) => {
			child.props.onPointerEnter?.(event);
			setArmed({focusTarget: null});
		},
		onFocus: (event: React.FocusEvent<HTMLElement>) => {
			child.props.onFocus?.(event);
			setArmed({focusTarget: event.currentTarget});
		},
	};
	return (
		<>
			{React.cloneElement(child, {ref: mergedRef, ...triggerProps})}
			{armed !== null && (
				<ArmedReactionTooltip
					data-flx="messaging.reaction-tooltip.armed-reaction-tooltip"
					{...props}
					focusTarget={armed.focusTarget}
					targetRef={targetRef}
					onReferenceProps={setReferenceProps}
				/>
			)}
		</>
	);
}

const ArmedReactionTooltip = observer(
	({
		message,
		reaction,
		hoveredEmojiUrl,
		onTooltipHoverChange,
		focusTarget,
		targetRef,
		onReferenceProps,
	}: Omit<ReactionTooltipProps, 'children'> & {
		focusTarget: HTMLElement | null;
		targetRef: React.RefObject<HTMLElement | null>;
		onReferenceProps: (referenceProps: Record<string, unknown>) => void;
	}) => {
		const {i18n} = useLingui();
		const tooltip = useHoverFloatingTooltip(500);
		const {show, targetRef: setTooltipTarget, referenceProps} = tooltip;
		useLayoutEffect(() => {
			setTooltipTarget(targetRef.current);
		}, [setTooltipTarget, targetRef]);
		useLayoutEffect(() => {
			onReferenceProps(referenceProps);
		}, [onReferenceProps, referenceProps]);
		useLayoutEffect(() => {
			if (focusTarget?.matches(':focus-within') && KeyboardMode.keyboardModeEnabled) show();
		}, [focusTarget, show]);
		useEffect(() => {
			onTooltipHoverChange?.(tooltip.state.isOpen);
		}, [tooltip.state.isOpen, onTooltipHoverChange]);
		const {fetchStatus} = useReactionUsers(message.id, reaction.emoji);
		const isLoading = fetchStatus === 'pending';
		const tooltipText = getReactionTooltip(message, reaction.emoji);
		const tooltipEmojiKey = reaction.emoji.id ?? reaction.emoji.name;
		const fallbackEmojiUrl = useEmojiURL({emoji: reaction.emoji});
		const emojiUrl = hoveredEmojiUrl ?? fallbackEmojiUrl;
		const errorRetryRef = useRef(false);
		useEffect(() => {
			if (!tooltip.state.isOpen) {
				errorRetryRef.current = false;
				return;
			}
			if (fetchStatus === 'pending') {
				return;
			}
			if (fetchStatus === 'success') {
				errorRetryRef.current = false;
				return;
			}
			if (fetchStatus === 'error' && errorRetryRef.current) {
				return;
			}
			if (fetchStatus === 'error') {
				errorRetryRef.current = true;
			}
			ReactionCommands.getReactions(message.channelId, message.id, reaction.emoji, {
				limit: 3,
				totalCount: reaction.count,
			}).catch((_error) => {});
		}, [tooltip.state.isOpen, message.channelId, message.id, reaction.emoji, reaction.count, fetchStatus]);
		const handleClick = () => {
			tooltip.hide();
			ModalCommands.push(
				modal(() => (
					<MessageReactionsModal
						channelId={message.channelId}
						messageId={message.id}
						openToReaction={reaction}
						data-flx="messaging.reaction-tooltip.handle-click.message-reactions-modal"
					/>
				)),
			);
		};
		return (
			<HoverFloatingTooltipSurface
				tooltip={tooltip}
				portalDataFlx="messaging.reaction-tooltip.floating-portal"
				presenceDataFlx="messaging.reaction-tooltip.animate-presence"
				data-flx="messaging.reaction-tooltip.div"
			>
				<EmojiTooltipContent
					emojiUrl={emojiUrl}
					emojiAlt={reaction.emoji.name}
					emojiKey={tooltipEmojiKey}
					primaryContent={tooltipText}
					subtext={i18n._(CLICK_TO_VIEW_ALL_REACTIONS_DESCRIPTOR)}
					isLoading={isLoading}
					interactive
					onClick={handleClick}
					data-flx="messaging.reaction-tooltip.emoji-tooltip-content.click"
				/>
			</HoverFloatingTooltipSurface>
		);
	},
);
