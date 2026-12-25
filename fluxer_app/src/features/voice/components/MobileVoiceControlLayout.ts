// SPDX-License-Identifier: AGPL-3.0-or-later

export type MobileVoiceBarControl = 'mute' | 'deafen' | 'camera';
export type MobileVoiceControl = MobileVoiceBarControl | 'screenShare' | 'stopWatching';

const BAR_CONTROLS: ReadonlyArray<MobileVoiceBarControl> = ['mute', 'deafen', 'camera'];

function isBarControl(control: MobileVoiceControl): control is MobileVoiceBarControl {
	return (BAR_CONTROLS as ReadonlyArray<MobileVoiceControl>).includes(control);
}
const BASE_BUTTON_PX = 40;
const MIN_BUTTON_PX = 36;
const MAX_BUTTON_PX = 48;
const GAP_PX = 4;
const PADDING_PX = 5;
const BORDER_PX = 1;
const OUTER_MARGIN_PX = 8;
const FIXED_SLOTS = 2;

interface MobileVoiceControlLayoutInput {
	controls: ReadonlyArray<MobileVoiceControl>;
	availableWidthPx: number;
	textScale: number;
}

interface MobileVoiceControlLayout {
	bar: Array<MobileVoiceBarControl>;
	more: Array<MobileVoiceControl>;
	buttonSizePx: number;
	gapPx: number;
	paddingPx: number;
}

function slotsFor(innerWidthPx: number, buttonSizePx: number): number {
	return Math.floor((innerWidthPx + GAP_PX) / (buttonSizePx + GAP_PX));
}

export function layoutMobileVoiceControls({
	controls,
	availableWidthPx,
	textScale,
}: MobileVoiceControlLayoutInput): MobileVoiceControlLayout {
	const bar = controls.filter(isBarControl);
	const more: Array<MobileVoiceControl> = controls.filter((control) => !isBarControl(control));
	const innerWidthPx = availableWidthPx - 2 * (OUTER_MARGIN_PX + PADDING_PX + BORDER_PX);
	const preferredPx = Math.round(Math.min(MAX_BUTTON_PX, Math.max(MIN_BUTTON_PX, BASE_BUTTON_PX * textScale)));
	let buttonSizePx = preferredPx;
	while (buttonSizePx > MIN_BUTTON_PX && slotsFor(innerWidthPx, buttonSizePx) < bar.length + FIXED_SLOTS) {
		buttonSizePx -= 2;
	}
	buttonSizePx = Math.max(MIN_BUTTON_PX, buttonSizePx);
	while (bar.length > 0 && slotsFor(innerWidthPx, buttonSizePx) < bar.length + FIXED_SLOTS) {
		const dropped = bar.pop();
		if (dropped) more.unshift(dropped);
	}
	return {bar, more, buttonSizePx, gapPx: GAP_PX, paddingPx: PADDING_PX};
}

const STAGE_BUTTON_PX = 48;
const STAGE_MIN_BUTTON_PX = 28;
const STAGE_GAP_PX = 10;

interface MobileStageControlLayoutInput {
	slots: number;
	availableWidthPx: number;
	textScale: number;
}

interface MobileStageControlLayout {
	buttonSizePx: number;
	gapPx: number;
}

export function layoutMobileStageControls({
	slots,
	availableWidthPx,
	textScale,
}: MobileStageControlLayoutInput): MobileStageControlLayout {
	const innerWidthPx = availableWidthPx - 2 * OUTER_MARGIN_PX;
	const preferredPx = Math.round(Math.min(STAGE_BUTTON_PX, Math.max(MIN_BUTTON_PX, STAGE_BUTTON_PX * textScale)));
	const gapPx = slots * preferredPx + (slots - 1) * STAGE_GAP_PX <= innerWidthPx ? STAGE_GAP_PX : GAP_PX;
	const fitPx = Math.floor((innerWidthPx - (slots - 1) * gapPx) / slots);
	return {buttonSizePx: Math.max(STAGE_MIN_BUTTON_PX, Math.min(preferredPx, fitPx)), gapPx};
}

export interface MobileBarMetrics {
	widthPx: number;
	textScale: number;
}

export function measureMobileBar(parent: HTMLElement, view: Window): MobileBarMetrics {
	const rootFontPx = Number.parseFloat(view.getComputedStyle(parent.ownerDocument.documentElement).fontSize);
	const parentStyle = view.getComputedStyle(parent);
	const paddingPx =
		(Number.parseFloat(parentStyle.paddingLeft) || 0) + (Number.parseFloat(parentStyle.paddingRight) || 0);
	return {
		widthPx: Math.min(parent.clientWidth - paddingPx, view.innerWidth),
		textScale: rootFontPx > 0 ? rootFontPx / 16 : 1,
	};
}
