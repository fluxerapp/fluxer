// SPDX-License-Identifier: AGPL-3.0-or-later

import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import Navigation from '@app/features/navigation/state/Navigation';
import type {VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import {isEditableTarget} from '@app/features/voice/presentation/EditableFocus';
import {JOIN_QUIET_MS} from '@app/features/voice/presentation/VoicePresentationTimings';
import {
	markVoiceUiTimelineAfterPaint,
	VoiceUiTimelineMark,
} from '@app/features/voice/presentation/VoiceUiTimelineMarks';
import {ME} from '@fluxer/constants/src/AppConstants';

export const MAIN_PANE_ELEMENT_ID = 'main-content';

export interface VoiceJoinNavigationHost {
	now(): number;
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
	listen(target: EventTarget, type: string, listener: (event: Event) => void): () => void;
	readonly events: EventTarget | null;
	isShowing(target: VoiceCallTarget): boolean;
	navigate(target: VoiceCallTarget, mode: 'push' | 'replace'): void;
	isMainPane(node: EventTarget | null): boolean;
}

interface HeldNavigation {
	readonly target: VoiceCallTarget;
	readonly attemptStartedAt: number;
	readonly timer: unknown;
	readonly stopListening: () => void;
}

const MAIN_PANE_INTENT_EVENTS: ReadonlyArray<string> = ['wheel', 'touchmove', 'pointerdown'];

function routeGuildId(target: VoiceCallTarget): string {
	return target.guildId ?? ME;
}

export const browserVoiceJoinNavigationHost: VoiceJoinNavigationHost = {
	now: () => performance.now(),
	setTimeout: (callback, delayMs) => window.setTimeout(callback, delayMs),
	clearTimeout: (handle) => window.clearTimeout(handle as number),
	listen: (target, type, listener) => {
		target.addEventListener(type, listener, {capture: true, passive: true});
		return () => target.removeEventListener(type, listener, {capture: true});
	},
	get events() {
		return typeof document === 'undefined' ? null : document;
	},
	isShowing: (target) => {
		if (Navigation.channelId !== target.channelId) return false;
		const guildId = Navigation.guildId;
		return target.guildId === null ? guildId === null || guildId === ME : guildId === target.guildId;
	},
	navigate: (target, mode) => NavigationCommands.selectChannel(routeGuildId(target), target.channelId, undefined, mode),
	isMainPane: (node) => {
		if (typeof Node === 'undefined' || !(node instanceof Node)) return false;
		const pane = document.getElementById(MAIN_PANE_ELEMENT_ID);
		return pane?.contains(node) === true;
	},
};

export class VoiceJoinNavigation {
	private held: HeldNavigation | null = null;

	constructor(private readonly host: VoiceJoinNavigationHost = browserVoiceJoinNavigationHost) {}

	get pendingTarget(): VoiceCallTarget | null {
		return this.held?.target ?? null;
	}

	hold(target: VoiceCallTarget, attemptStartedAt: number): void {
		this.cancel();
		if (this.host.isShowing(target)) return;
		const delayMs = Math.max(0, attemptStartedAt + JOIN_QUIET_MS - this.host.now());
		const timer = this.host.setTimeout(() => this.release(attemptStartedAt), delayMs);
		this.held = {target, attemptStartedAt, timer, stopListening: this.listenForIntent()};
	}

	noteAudible(attemptStartedAt: number): void {
		this.release(attemptStartedAt);
	}

	releaseNow(target: VoiceCallTarget): void {
		const held = this.held;
		if (held === null || held.target.channelId !== target.channelId || held.target.guildId !== target.guildId) return;
		this.release(held.attemptStartedAt);
	}

	cancelUnless(target: VoiceCallTarget | null): void {
		const held = this.held;
		if (held === null) return;
		if (target !== null && target.channelId === held.target.channelId && target.guildId === held.target.guildId) return;
		this.cancel();
	}

	cancel(): void {
		const held = this.held;
		if (held === null) return;
		this.held = null;
		this.host.clearTimeout(held.timer);
		held.stopListening();
	}

	replaceIfShowing(from: VoiceCallTarget, to: VoiceCallTarget): boolean {
		if (!this.host.isShowing(from)) return false;
		this.cancel();
		this.host.navigate(to, 'replace');
		markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.NAVIGATED);
		return true;
	}

	isShowing(target: VoiceCallTarget): boolean {
		return this.host.isShowing(target);
	}

	private release(attemptStartedAt: number): void {
		const held = this.held;
		if (held === null || held.attemptStartedAt !== attemptStartedAt) return;
		this.cancel();
		if (this.host.isShowing(held.target)) return;
		this.host.navigate(held.target, 'push');
		markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.NAVIGATED);
	}

	private listenForIntent(): () => void {
		const events = this.host.events;
		if (events === null) return () => {};
		const disposers = [
			this.host.listen(events, 'keydown', (event) => {
				if (!(event as KeyboardEvent).repeat) this.cancel();
			}),
			this.host.listen(events, 'focusin', (event) => {
				if (isEditableTarget(event.target)) this.cancel();
			}),
			...MAIN_PANE_INTENT_EVENTS.map((type) =>
				this.host.listen(events, type, (event) => {
					if (this.host.isMainPane(event.target)) this.cancel();
				}),
			),
		];
		return () => {
			for (const dispose of disposers) dispose();
		};
	}
}
