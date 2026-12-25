// SPDX-License-Identifier: AGPL-3.0-or-later

import type {KeyCombo} from '@app/features/input/state/InputKeybind';

const MAX_CHORD_KEYS = 3;

type ModifierFlags = Pick<KeyCombo, 'ctrlOrMeta' | 'ctrl' | 'alt' | 'shift' | 'meta'>;

const keyIdentity = (combo: KeyCombo): string => combo.code || combo.key;

const mergeFlags = (a: ModifierFlags, b: ModifierFlags): ModifierFlags => ({
	ctrlOrMeta: a.ctrlOrMeta || b.ctrlOrMeta || undefined,
	ctrl: a.ctrl || b.ctrl || undefined,
	alt: a.alt || b.alt || undefined,
	shift: a.shift || b.shift || undefined,
	meta: a.meta || b.meta || undefined,
});

export class KeybindChordCapture {
	private readonly keys: Array<KeyCombo> = [];
	private readonly pressed = new Set<string>();
	private readonly heldBeforeRecording = new Set<string>();
	private modifiers: ModifierFlags = {};

	get hasKeys(): boolean {
		return this.keys.length > 0;
	}

	markHeld(combo: KeyCombo): void {
		const identity = keyIdentity(combo);
		if (!this.pressed.has(identity)) this.heldBeforeRecording.add(identity);
	}

	press(combo: KeyCombo): KeyCombo | null {
		const identity = keyIdentity(combo);
		if (this.heldBeforeRecording.has(identity)) return null;
		this.pressed.add(identity);
		const existing = this.keys.findIndex((entry) => keyIdentity(entry) === identity);
		if (existing !== -1) this.keys.splice(existing, 1);
		this.keys.push(combo);
		if (this.keys.length > MAX_CHORD_KEYS + 1) this.keys.shift();
		this.modifiers = mergeFlags(this.modifiers, combo);
		return this.combo();
	}

	release(released: KeyCombo, releasedIsModifier: boolean): KeyCombo | null {
		const identity = keyIdentity(released);
		if (this.heldBeforeRecording.delete(identity)) return null;
		if (!this.hasKeys) return null;
		if (!releasedIsModifier && !this.pressed.has(identity)) return null;
		return this.combo();
	}

	combo(): KeyCombo {
		const trigger = this.keys[this.keys.length - 1];
		if (trigger === undefined) return {key: ''};
		const chord = this.keys.slice(0, -1).map(keyIdentity);
		return {
			key: trigger.key,
			...(trigger.code ? {code: trigger.code} : {}),
			...(chord.length > 0 ? {chord} : {}),
			...mergeFlags(this.modifiers, trigger),
		};
	}
}
