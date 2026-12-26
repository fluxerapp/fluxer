// SPDX-License-Identifier: AGPL-3.0-or-later

import {bumpActivity} from '@app/features/mods/engine/ActivityLevel';
import {
	type ClickKind,
	type InterfaceSoundKind,
	type InterfaceSoundPreset,
	type KeyKind,
	renderInterfaceSound,
} from '@app/features/mods/engine/InterfaceSoundPresets';
import type {InterfaceSoundSet} from '@app/features/mods/ModTypes';
import Mods from '@app/features/mods/state/Mods';
import {Logger} from '@app/features/platform/utils/AppLogger';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {reaction} from 'mobx';

const logger = new Logger('InterfaceSounds');
const VARIANTS = 8;
const MAX_PITCH_SEMITONES = 8;
const CLICK_PITCH_SEMITONES = 0.7;
// Glass keys ring like notes, so they move along a scale instead of landing out of tune.
const SCALE_STEPS = [-12, -9, -7, -5, -2, 0, 3, 5, 7, 10, 12];
const IDLE_SUSPEND_MS = 60_000;
const HOVER_INTERVAL_MS = 45;
const MAX_UPLOADED_SECONDS = 4;
const SELECTABLE =
	'button, a[href], select, summary, input[type="checkbox"], input[type="radio"], [role="button"], [role="tab"], [role="link"], [role="option"], [role="switch"], [role="checkbox"], [role="radio"], [role^="menuitem"], [role="treeitem"], [data-flx$=".click"]';
const NON_TEXT_INPUTS: ReadonlySet<string> = new Set([
	'button',
	'checkbox',
	'color',
	'file',
	'image',
	'radio',
	'range',
	'reset',
	'submit',
]);

function isTextField(target: EventTarget | null): boolean {
	if (target instanceof HTMLInputElement) return !NON_TEXT_INPUTS.has(target.type) && !target.readOnly;
	if (target instanceof HTMLTextAreaElement) return !target.readOnly;
	return target instanceof HTMLElement && target.isContentEditable;
}

function keyKind(event: KeyboardEvent): KeyKind | null {
	if (event.key === 'Enter') return 'enter';
	if (event.key === 'Backspace' || event.key === 'Delete') return 'backspace';
	if (event.key === ' ') return 'space';
	return event.key.length === 1 || event.key === 'Process' || event.key === 'Dead' ? 'key' : null;
}

function findSelectable(target: EventTarget | null): Element | null {
	const element = target instanceof Element ? target.closest(SELECTABLE) : null;
	if (!element || element.matches(':disabled, [aria-disabled="true"]')) return null;
	return element;
}

function clickKind(element: Element): ClickKind {
	const isToggle = element.matches('[role="switch"], [role="checkbox"], input[type="checkbox"]');
	if (!isToggle) return 'select';
	const wasOn =
		element instanceof HTMLInputElement ? !element.checked : element.getAttribute('aria-checked') === 'true';
	return wasOn ? 'off' : 'on';
}

function isTypingKind(kind: InterfaceSoundKind): boolean {
	return kind === 'key' || kind === 'space' || kind === 'enter' || kind === 'backspace';
}

function randomSemitones(set: InterfaceSoundSet, kind: InterfaceSoundKind, amount: number): number {
	if (!isTypingKind(kind)) return (Math.random() * 2 - 1) * CLICK_PITCH_SEMITONES;
	const range = amount * MAX_PITCH_SEMITONES * (kind === 'key' ? 1 : 0.5);
	if (set.kind === 'preset' && set.preset === 'glass') {
		const steps = SCALE_STEPS.filter((step) => Math.abs(step) <= range * 1.5);
		return steps[Math.floor(Math.random() * steps.length)] ?? 0;
	}
	return (Math.random() * 2 - 1) * range;
}

class InterfaceSounds {
	private context: AudioContext | null = null;
	private buffers = new Map<string, Promise<Array<AudioBuffer>>>();
	private idleTimer: ReturnType<typeof setTimeout> | null = null;
	private hovered: Element | null = null;
	private hoveredAt = 0;
	private lastVariant = new Map<string, number>();
	private started = false;

	start(): void {
		if (this.started) return;
		this.started = true;
		window.addEventListener('keydown', this.handleKeyDown, true);
		window.addEventListener('click', this.handleClick, true);
		window.addEventListener('pointerover', this.handlePointerOver, {capture: true, passive: true});
		reaction(
			() => [Mods.typingSet, Mods.clickSet],
			() => {
				this.buffers.clear();
				this.lastVariant.clear();
			},
		);
	}

	preview(set: InterfaceSoundSet | null, volume: number, kinds: ReadonlyArray<InterfaceSoundKind>): void {
		kinds.forEach((kind, index) => {
			setTimeout(() => void this.play(set, kind, volume), index * 130);
		});
	}

	private handleKeyDown = (event: KeyboardEvent): void => {
		if (event.repeat || event.ctrlKey || event.metaKey || (event.altKey && event.key.length > 1)) return;
		const kind = keyKind(event);
		if (!kind) return;
		if (isTextField(event.target)) {
			this.playKey(kind);
			return;
		}
		// Typing with nothing focused makes Fluxer focus the message box while it handles this same key press.
		setTimeout(() => {
			if (kind === 'key' && isTextField(document.activeElement)) this.playKey(kind);
		});
	};

	private playKey(kind: KeyKind): void {
		bumpActivity();
		if (this.isQuiet()) return;
		void this.play(Mods.typingSet, kind, Mods.settings.typingVolume);
	}

	private handleClick = (event: MouseEvent): void => {
		const element = findSelectable(event.target);
		if (!element) return;
		bumpActivity();
		if (this.isQuiet()) return;
		void this.play(Mods.clickSet, clickKind(element), Mods.settings.clickVolume);
	};

	private handlePointerOver = (event: PointerEvent): void => {
		if (!Mods.settings.hoverSounds || event.pointerType !== 'mouse') return;
		const element = findSelectable(event.target);
		if (element === this.hovered) return;
		this.hovered = element;
		const now = performance.now();
		if (!element || now - this.hoveredAt < HOVER_INTERVAL_MS || this.isQuiet()) return;
		if (navigator.userActivation && !navigator.userActivation.hasBeenActive) return;
		this.hoveredAt = now;
		void this.play(Mods.clickSet, 'hover', Mods.settings.clickVolume);
	};

	private isQuiet(): boolean {
		return Mods.settings.quietInCalls && VoiceRuntime.inCall;
	}

	private async play(set: InterfaceSoundSet | null, kind: InterfaceSoundKind, volume: number): Promise<void> {
		if (!set || volume <= 0) return;
		try {
			const context = this.open();
			const variants = await this.load(context, set, kind);
			const {varySounds, varyAmount} = Mods.settings;
			const buffer = varySounds ? this.pickVariant(set, kind, variants) : variants[0];
			if (!buffer) return;
			const amount = varyAmount / 100;
			const source = context.createBufferSource();
			const gain = context.createGain();
			source.buffer = buffer;
			gain.gain.value = (volume / 100) ** 2;
			if (varySounds) {
				source.playbackRate.value = 2 ** (randomSemitones(set, kind, amount) / 12);
				gain.gain.value *= 1 - Math.random() * 0.35 * amount;
			}
			if (varySounds && isTypingKind(kind)) {
				const tone = context.createBiquadFilter();
				tone.type = 'highshelf';
				tone.frequency.value = 1800;
				tone.gain.value = (Math.random() * 2 - 1) * 14 * amount;
				source.connect(tone).connect(gain);
			} else {
				source.connect(gain);
			}
			gain.connect(context.destination);
			source.start();
		} catch (error) {
			logger.warn('Failed to play an interface sound', error);
		}
	}

	/** Never plays the same recording twice in a row when there is more than one. */
	private pickVariant(
		set: InterfaceSoundSet,
		kind: InterfaceSoundKind,
		variants: ReadonlyArray<AudioBuffer>,
	): AudioBuffer | undefined {
		if (variants.length < 2) return variants[0];
		const key = this.keyFor(set, kind);
		const last = this.lastVariant.get(key);
		let index = Math.floor(Math.random() * (last === undefined ? variants.length : variants.length - 1));
		if (last !== undefined && index >= last) index += 1;
		this.lastVariant.set(key, index);
		return variants[index];
	}

	private keyFor(set: InterfaceSoundSet, kind: InterfaceSoundKind): string {
		return set.kind === 'preset' ? `${set.preset}:${kind}` : `${set.id}:${kind}`;
	}

	private open(): AudioContext {
		this.context ??= new AudioContext({latencyHint: 'interactive'});
		const context = this.context;
		if (context.state === 'suspended') void context.resume();
		if (this.idleTimer !== null) clearTimeout(this.idleTimer);
		this.idleTimer = setTimeout(() => void context.suspend(), IDLE_SUSPEND_MS);
		return context;
	}

	private load(context: AudioContext, set: InterfaceSoundSet, kind: InterfaceSoundKind): Promise<Array<AudioBuffer>> {
		const key = this.keyFor(set, kind);
		const cached = this.buffers.get(key);
		if (cached) return cached;
		const loading =
			set.kind === 'preset'
				? Promise.resolve(this.renderVariants(context, set.preset, kind))
				: this.decode(context, set.files[kind] ?? this.fallbackFiles(set.files, kind));
		this.buffers.set(key, loading);
		return loading;
	}

	private fallbackFiles(
		files: Partial<Record<InterfaceSoundKind, Array<Blob>>>,
		kind: InterfaceSoundKind,
	): Array<Blob> {
		if (kind === 'hover') return [];
		return (kind === 'on' || kind === 'off' ? files.select : files.key) ?? [];
	}

	private renderVariants(
		context: AudioContext,
		preset: InterfaceSoundPreset,
		kind: InterfaceSoundKind,
	): Array<AudioBuffer> {
		return Array.from({length: VARIANTS}, (_, index) => renderInterfaceSound(context, preset, kind, index > 0));
	}

	private async decode(context: AudioContext, blobs: ReadonlyArray<Blob>): Promise<Array<AudioBuffer>> {
		const decoded: Array<AudioBuffer> = [];
		for (const blob of blobs) {
			try {
				const buffer = await context.decodeAudioData(await blob.arrayBuffer());
				if (buffer.duration <= MAX_UPLOADED_SECONDS) decoded.push(buffer);
			} catch (error) {
				logger.warn('Skipped an interface sound that could not be decoded', error);
			}
		}
		return decoded;
	}
}

export default new InterfaceSounds();
