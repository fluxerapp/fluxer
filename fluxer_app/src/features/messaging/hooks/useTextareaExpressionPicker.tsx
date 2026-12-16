// SPDX-License-Identifier: AGPL-3.0-or-later

import ExpressionPicker from '@app/features/emoji/state/ExpressionPicker';
import type {FlatEmoji} from '@app/features/emoji/types/EmojiTypes';
import type {ExpressionPickerTabType} from '@app/features/expressions/components/popouts/ExpressionPickerPopout';
import {ExpressionPickerPopout} from '@app/features/expressions/components/popouts/ExpressionPickerPopout';
import FavoritesRollout from '@app/features/favorites/state/FavoritesRollout';
import {useLatestRef} from '@app/features/messaging/components/modals/media_modal/pan_zoom/useLatestRef';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import {openPopout} from '@app/features/ui/popover/PopoverPopout';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import Popout from '@app/features/ui/state/Popout';
import {reaction} from 'mobx';
import type React from 'react';
import {useCallback, useEffect, useState} from 'react';

interface UseTextareaExpressionPickerOptions {
	channelId: string;
	onEmojiSelect: (emoji: FlatEmoji, shiftKey?: boolean) => void;
	expressionPickerTriggerRef: React.RefObject<HTMLButtonElement | null>;
	invisibleExpressionPickerTriggerRef: React.RefObject<HTMLDivElement | null>;
	textareaRef: React.RefObject<HTMLElement | null>;
	enabled?: boolean;
}

function isExpressionPickerTabClick(event?: Event): boolean {
	if (event === undefined || !(event.target instanceof Element)) return false;
	return event.target.closest('[data-expression-picker-tab]') !== null;
}

export const useTextareaExpressionPicker = ({
	channelId,
	onEmojiSelect,
	expressionPickerTriggerRef,
	invisibleExpressionPickerTriggerRef,
	textareaRef,
	enabled = true,
}: UseTextareaExpressionPickerOptions) => {
	const [sheetOpen, setSheetOpen] = useState(false);
	const onEmojiSelectRef = useLatestRef(onEmojiSelect);
	const mobileLayoutEnabled = MobileLayout.enabled;
	const favoritesEnabled = FavoritesRollout.enabled;
	const toggleExpressionPicker = useCallback(
		(tab: ExpressionPickerTabType) => {
			if (!enabled) return;
			if (mobileLayoutEnabled) {
				ExpressionPicker.open(channelId, tab);
				setSheetOpen(true);
				return;
			}
			ExpressionPicker.toggle(channelId, tab);
		},
		[channelId, enabled, mobileLayoutEnabled],
	);
	useEffect(() => {
		if (!enabled) {
			ExpressionPicker.closeFor(channelId);
			setSheetOpen(false);
			return;
		}
		if (mobileLayoutEnabled) {
			if (!favoritesEnabled) return;
			return reaction(() => ExpressionPicker.isOpenFor(channelId), setSheetOpen, {fireImmediately: true});
		}
		const popoutKey = `expression-picker-${channelId}`;
		const disposeStore = reaction(
			() => ExpressionPicker.isOpenFor(channelId),
			(open) => {
				if (!open) {
					PopoutCommands.close(popoutKey);
					return;
				}
				let triggerElement: HTMLElement | null = expressionPickerTriggerRef.current;
				if (triggerElement === null) triggerElement = invisibleExpressionPickerTriggerRef.current;
				if (triggerElement === null) {
					ExpressionPicker.closeFor(channelId);
					return;
				}
				openPopout(
					triggerElement,
					{
						render: ({onClose}) => (
							<ExpressionPickerPopout
								channelId={channelId}
								onEmojiSelect={(emoji, shiftKey) => onEmojiSelectRef.current(emoji, shiftKey)}
								onClose={onClose}
								data-flx="messaging.use-textarea-expression-picker.open-expression-picker.expression-picker-popout"
							/>
						),
						position: 'top-end',
						offsetCrossAxis: 16,
						onCloseRequest: (event) => !isExpressionPickerTabClick(event),
						returnFocusRef: textareaRef,
						disableBackdrop: true,
					},
					popoutKey,
				);
			},
			{fireImmediately: true},
		);
		const disposePopout = reaction(
			() => Popout.isOpen(popoutKey),
			(popoutOpen) => {
				if (!popoutOpen) ExpressionPicker.closeFor(channelId);
			},
		);
		return () => {
			ExpressionPicker.closeFor(channelId);
			disposeStore();
			disposePopout();
		};
	}, [
		channelId,
		enabled,
		mobileLayoutEnabled,
		favoritesEnabled,
		onEmojiSelectRef,
		expressionPickerTriggerRef,
		invisibleExpressionPickerTriggerRef,
		textareaRef,
	]);
	useEffect(() => {
		return ComponentBus.subscribe('EXPRESSION_PICKER_TAB_TOGGLE', (payload?: unknown) => {
			const data = payload as {channelId?: string; tab?: ExpressionPickerTabType} | undefined;
			if (!data || data.channelId !== channelId || !data.tab) return;
			toggleExpressionPicker(data.tab);
		});
	}, [channelId, toggleExpressionPicker]);
	const closeExpressionPickerSheet = useCallback(() => {
		if (favoritesEnabled) ExpressionPicker.closeFor(channelId);
		setSheetOpen(false);
	}, [favoritesEnabled, channelId]);
	return {
		expressionPickerOpen: mobileLayoutEnabled ? sheetOpen : ExpressionPicker.isOpenFor(channelId),
		closeExpressionPicker: closeExpressionPickerSheet,
		toggleExpressionPicker,
		selectedTab: ExpressionPicker.selectedTab,
	};
};
