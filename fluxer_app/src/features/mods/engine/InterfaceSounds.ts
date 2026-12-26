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
const VARIANTS = 4;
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

class InterfaceSounds {
	private context: AudioContext | null = null;
	private buffers = new Map<string, Promise<Array<AudioBuffer>>>();
	private idleTimer: ReturnType<typeof setTimeout> | null = null;
	private hovered: Element | null = null;
	private hoveredAt = 0;
	private started = false;

	start(): void {
		if (this.started) return;
		this.started = true;
		window.addEventListener('keydown', this.handleKeyDown, true);
		window.addEventListener('click', this.handleClick, true);
		window.addEventListener('pointerover', this.handlePointerOver, {capture: true, passive: true});
		reaction(
			() => [Mods.typingSet, Mods.clickSet],
			() => this.buffers.clear(),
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
			const buffer = variants[Math.floor(Math.random() * variants.length)];
			if (!buffer) return;
			const source = context.createBufferSource();
			const gain = context.createGain();
			source.buffer = buffer;
			source.playbackRate.value = 0.96 + Math.random() * 0.08;
			gain.gain.value = (volume / 100) ** 2;
			source.connect(gain).connect(context.destination);
			source.start();
		} catch (error) {
			logger.warn('Failed to play an interface sound', error);
		}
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
		const key = set.kind === 'preset' ? `${set.preset}:${kind}` : `${set.id}:${kind}`;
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
		return Array.from({length: VARIANTS}, () => renderInterfaceSound(context, preset, kind));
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
