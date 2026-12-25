// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GlobalShortcutCombo} from '@fluxer/desktop_ipc/src/DesktopBridgeTypes';

export interface PortalLocalDispatchInput {
	backend: string | null;
	holdAction: boolean;
	allowGlobal: boolean;
	combo: GlobalShortcutCombo | null;
	portalAssigned: boolean;
	portalTrigger: string | null;
}

type Modifier = 'ctrl' | 'alt' | 'shift' | 'meta';

interface ParsedTrigger {
	modifiers: ReadonlySet<Modifier>;
	key: string;
}

const MODIFIER_ALIASES: Readonly<Record<string, Modifier>> = {
	ctrl: 'ctrl',
	control: 'ctrl',
	primary: 'ctrl',
	alt: 'alt',
	mod1: 'alt',
	shift: 'shift',
	super: 'meta',
	meta: 'meta',
	logo: 'meta',
	win: 'meta',
	mod4: 'meta',
};

const KEY_ALIASES: Readonly<Record<string, string>> = {
	return: 'enter',
	esc: 'escape',
	del: 'delete',
	ins: 'insert',
	prior: 'pageup',
	page_up: 'pageup',
	pgup: 'pageup',
	next: 'pagedown',
	page_down: 'pagedown',
	pgdown: 'pagedown',
	arrowup: 'up',
	arrowdown: 'down',
	arrowleft: 'left',
	arrowright: 'right',
};

const normalizeKeyName = (name: string): string => {
	const lower = name.trim().toLowerCase();
	return KEY_ALIASES[lower] ?? lower;
};

function parsePortalTrigger(description: string): ParsedTrigger | null {
	const text = description.trim();
	const modifiers = new Set<Modifier>();
	let keyText: string;
	if (text.startsWith('<')) {
		const pattern = /^<([^>]+)>/;
		let rest = text;
		let match = pattern.exec(rest);
		while (match !== null) {
			const modifier = MODIFIER_ALIASES[match[1].toLowerCase()];
			if (modifier === undefined) return null;
			modifiers.add(modifier);
			rest = rest.slice(match[0].length);
			match = pattern.exec(rest);
		}
		keyText = rest;
	} else {
		const parts = text.split('+');
		keyText = parts.pop() ?? '';
		for (const part of parts) {
			const modifier = MODIFIER_ALIASES[part.trim().toLowerCase()];
			if (modifier === undefined) return null;
			modifiers.add(modifier);
		}
	}
	const key = normalizeKeyName(keyText);
	if (key.length === 0 || MODIFIER_ALIASES[key] !== undefined) return null;
	return {modifiers, key};
}

const comboKeyName = (combo: GlobalShortcutCombo): string => {
	const code = combo.code ?? '';
	const letter = /^Key([A-Z])$/.exec(code);
	if (letter) return letter[1].toLowerCase();
	const digit = /^Digit([0-9])$/.exec(code);
	if (digit) return digit[1];
	if (/^F[0-9]{1,2}$/.test(code)) return code.toLowerCase();
	return normalizeKeyName(code.length > 0 ? code : combo.key);
};

const portalTriggerMatchesCombo = (trigger: string, combo: GlobalShortcutCombo): boolean => {
	if (combo.mouseButton !== undefined || combo.modifierOnly || combo.bothSides) return false;
	if ((combo.chord?.length ?? 0) > 0) return false;
	const parsed = parsePortalTrigger(trigger);
	if (parsed === null) return false;
	return (
		parsed.key === comboKeyName(combo) &&
		parsed.modifiers.has('ctrl') === combo.ctrl &&
		parsed.modifiers.has('alt') === combo.alt &&
		parsed.modifiers.has('shift') === combo.shift &&
		parsed.modifiers.has('meta') === combo.meta
	);
};

export function isLocalPressServedByPortal(input: PortalLocalDispatchInput): boolean {
	if (input.backend !== 'portal' || input.holdAction || !input.allowGlobal || !input.portalAssigned) return false;
	if (input.combo === null || input.portalTrigger === null) return false;
	return portalTriggerMatchesCombo(input.portalTrigger, input.combo);
}
