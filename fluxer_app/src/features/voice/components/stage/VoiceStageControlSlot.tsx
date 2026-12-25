// SPDX-License-Identifier: AGPL-3.0-or-later

import Navigation from '@app/features/navigation/state/Navigation';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import stageStyles from '@app/features/voice/components/stage/VoiceStage.module.css';
import barStyles from '@app/features/voice/components/VoiceControlBar.module.css';
import {SWAP_GUARD_MS} from '@app/features/voice/presentation/VoicePresentationTimings';
import {consumeVoiceStageFocus, requestVoiceStageFocus} from '@app/features/voice/presentation/VoiceStageFocusHandoff';
import type {VoiceStageMode} from '@app/features/voice/presentation/VoiceStagePhase';
import {VOICE_DISCONNECT_DESCRIPTOR} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {PhoneXIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {useCallback, useEffect, useLayoutEffect, useRef} from 'react';

export const VOICE_STAGE_SLOT_PRIMARY_ATTRIBUTE = 'data-voice-stage-slot-primary';
const PRIMARY_SELECTOR = `[${VOICE_STAGE_SLOT_PRIMARY_ATTRIBUTE}]`;
const RESERVED_BUTTON_GROUPS = 4;

type VoiceStageSlotVariant = 'join' | 'joining' | 'live';

export interface VoiceStageSwapGuardState {
	swappedAt: number;
	keyFresh: boolean;
	keyRepeating: boolean;
}

export function shouldIgnoreVoiceStageActivation(
	guard: VoiceStageSwapGuardState,
	now: number,
	clickCount: number,
): boolean {
	const insideWindow = now - guard.swappedAt < SWAP_GUARD_MS;
	if (clickCount > 0) return clickCount > 1 && insideWindow;
	if (guard.keyFresh) return false;
	return guard.keyRepeating || insideWindow;
}

export function voiceStageSlotVariant(mode: VoiceStageMode, hasLiveBar: boolean): VoiceStageSlotVariant {
	if (mode === 'lobby') return 'join';
	if (mode === 'live' && hasLiveBar) return 'live';
	return 'joining';
}

interface VoiceStageJoiningBarProps {
	onDisconnect: () => void;
}

export function VoiceStageJoiningBar({onDisconnect}: VoiceStageJoiningBarProps) {
	const {i18n} = useLingui();
	const disconnectLabel = i18n._(VOICE_DISCONNECT_DESCRIPTOR);
	const reserved = Array.from({length: RESERVED_BUTTON_GROUPS}, (_, index) => (
		<div
			key={index}
			className={clsx(barStyles.buttonContainer, stageStyles.reservedControl)}
			aria-hidden="true"
			data-flx="voice.stage.voice-stage-joining-bar.reserved-button-container"
		>
			<span className={barStyles.button} data-flx="voice.stage.voice-stage-joining-bar.reserved-button" />
		</div>
	));
	return (
		<div
			className={barStyles.container}
			data-voice-call-control-bar
			data-voice-stage-joining-bar
			data-flx="voice.stage.voice-stage-joining-bar.container"
		>
			{reserved}
			<span
				className={clsx(barStyles.button, barStyles.buttonMoreOptions, stageStyles.reservedControl)}
				aria-hidden="true"
				data-flx="voice.stage.voice-stage-joining-bar.reserved-more-options"
			/>
			<span
				className={clsx(barStyles.buttonSeparator, stageStyles.reservedControl)}
				aria-hidden="true"
				data-flx="voice.stage.voice-stage-joining-bar.reserved-separator"
			/>
			<Tooltip text={disconnectLabel} data-flx="voice.stage.voice-stage-joining-bar.tooltip">
				<FocusRing offset={-2} data-flx="voice.stage.voice-stage-joining-bar.focus-ring">
					<button
						type="button"
						className={clsx(barStyles.button, barStyles.buttonDisconnect)}
						onClick={onDisconnect}
						aria-label={disconnectLabel}
						{...{[VOICE_STAGE_SLOT_PRIMARY_ATTRIBUTE]: ''}}
						data-flx="voice.stage.voice-stage-joining-bar.button.disconnect"
					>
						<PhoneXIcon weight="fill" className={barStyles.icon} data-flx="voice.stage.voice-stage-joining-bar.icon" />
					</button>
				</FocusRing>
			</Tooltip>
		</div>
	);
}

interface VoiceStageControlSlotProps {
	channelId: string;
	mode: VoiceStageMode;
	join: React.ReactNode;
	live: React.ReactNode;
	onDisconnect: () => void;
	now?: () => number;
}

export function VoiceStageControlSlot({
	channelId,
	mode,
	join,
	live,
	onDisconnect,
	now = () => performance.now(),
}: VoiceStageControlSlotProps) {
	const slotRef = useRef<HTMLDivElement | null>(null);
	const variant = voiceStageSlotVariant(mode, live != null);
	const renderedVariantRef = useRef<VoiceStageSlotVariant>(variant);
	const focusPendingRef = useRef(false);
	const guardRef = useRef<VoiceStageSwapGuardState>({
		swappedAt: Number.NEGATIVE_INFINITY,
		keyFresh: true,
		keyRepeating: false,
	});
	if (renderedVariantRef.current !== variant) {
		const slot = slotRef.current;
		const active = slot?.ownerDocument.activeElement ?? null;
		focusPendingRef.current = slot !== null && active !== null && slot.contains(active);
	}
	useLayoutEffect(() => {
		if (renderedVariantRef.current === variant) return;
		renderedVariantRef.current = variant;
		guardRef.current = {...guardRef.current, swappedAt: now(), keyFresh: false};
		const slot = slotRef.current;
		if (!focusPendingRef.current || slot === null) return;
		focusPendingRef.current = false;
		const active = slot.ownerDocument.activeElement;
		if (active !== null && slot.contains(active)) return;
		slot.querySelector<HTMLElement>(PRIMARY_SELECTOR)?.focus();
	}, [variant, now]);
	useLayoutEffect(() => {
		if (variant !== 'join' && consumeVoiceStageFocus(channelId)) {
			slotRef.current?.querySelector<HTMLElement>(PRIMARY_SELECTOR)?.focus();
		}
	}, [channelId, variant]);
	useLayoutEffect(() => {
		const slot = slotRef.current;
		return () => {
			const active = slot?.ownerDocument.activeElement ?? null;
			if (slot === null || active === null || !slot.contains(active)) return;
			if (Navigation.channelId === channelId) requestVoiceStageFocus(channelId);
		};
	}, [channelId]);
	useEffect(() => {
		const slot = slotRef.current;
		if (slot === null) return;
		const doc = slot.ownerDocument;
		const view = doc.defaultView;
		const endRepeat = () => {
			if (guardRef.current.keyRepeating) guardRef.current = {...guardRef.current, keyRepeating: false};
		};
		doc.addEventListener('keyup', endRepeat, true);
		view?.addEventListener('blur', endRepeat);
		return () => {
			doc.removeEventListener('keyup', endRepeat, true);
			view?.removeEventListener('blur', endRepeat);
		};
	}, []);
	const handleKeyDownCapture = useCallback((event: React.KeyboardEvent<HTMLDivElement>) => {
		guardRef.current = event.repeat
			? {...guardRef.current, keyRepeating: true}
			: {...guardRef.current, keyFresh: true, keyRepeating: false};
	}, []);
	const handleClickCapture = useCallback(
		(event: React.MouseEvent<HTMLDivElement>) => {
			if (!shouldIgnoreVoiceStageActivation(guardRef.current, now(), event.detail)) return;
			event.preventDefault();
			event.stopPropagation();
		},
		[now],
	);
	let content: React.ReactNode;
	if (variant === 'join') content = join;
	else if (variant === 'live') content = live;
	else
		content = (
			<VoiceStageJoiningBar onDisconnect={onDisconnect} data-flx="voice.stage.voice-stage-control-slot.joining-bar" />
		);
	return (
		<div
			ref={slotRef}
			className={stageStyles.controlSlot}
			data-voice-stage-slot={variant}
			onKeyDownCapture={handleKeyDownCapture}
			onClickCapture={handleClickCapture}
			data-flx="voice.stage.voice-stage-control-slot"
		>
			{content}
		</div>
	);
}
