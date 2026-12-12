// SPDX-License-Identifier: AGPL-3.0-or-later

import {isElementHoverable, subscribeHoverResync} from '@app/features/app/hooks/useHover';
import {useShouldAnimate} from '@app/features/app/hooks/useShouldAnimate';
import type React from 'react';
import {useCallback, useEffect, useRef, useState} from 'react';

interface UseStickerAnimationOptions {
	respectUserSettings?: boolean;
	isInteracting?: boolean;
	isAnimated?: boolean;
}

interface UseStickerAnimationResult {
	shouldAnimate: boolean;
	interactionHandlers: {
		onMouseEnter: (event: React.MouseEvent<HTMLElement>) => void;
		onMouseLeave: () => void;
		onFocus: () => void;
		onBlur: () => void;
	};
}

export function useStickerAnimation(options: UseStickerAnimationOptions = {}): UseStickerAnimationResult {
	const {respectUserSettings = true, isInteracting: isInteractingOverride, isAnimated = true} = options;
	const [isHovering, setIsHovering] = useState(false);
	const [isFocused, setIsFocused] = useState(false);
	const hoverTargetRef = useRef<HTMLElement | null>(null);
	const effectiveInteraction = isInteractingOverride ?? (isHovering || isFocused);
	const shouldAnimate = useShouldAnimate({
		kind: 'sticker',
		isAnimated,
		isHovering: respectUserSettings ? effectiveInteraction : true,
		isFocused: respectUserSettings ? effectiveInteraction : true,
	});
	useEffect(
		() =>
			subscribeHoverResync(() => {
				const target = hoverTargetRef.current;
				if (target == null) return;
				setIsHovering(isElementHoverable(target));
			}),
		[],
	);
	const onMouseEnter = useCallback((event: React.MouseEvent<HTMLElement>) => {
		hoverTargetRef.current = event.currentTarget;
		setIsHovering(true);
	}, []);
	const onMouseLeave = useCallback(() => {
		hoverTargetRef.current = null;
		setIsHovering(false);
	}, []);
	const onFocus = useCallback(() => setIsFocused(true), []);
	const onBlur = useCallback(() => setIsFocused(false), []);
	return {shouldAnimate, interactionHandlers: {onMouseEnter, onMouseLeave, onFocus, onBlur}};
}
