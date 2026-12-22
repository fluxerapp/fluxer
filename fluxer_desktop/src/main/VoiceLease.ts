// SPDX-License-Identifier: AGPL-3.0-or-later

import {singleLineText} from '@electron/common/BidiIsolation';

const VOICE_LEASE_HANDOVER_TIMEOUT_MS = 5000;
const VOICE_LEASE_HANDOVER_RESET_TIMEOUT_MS = 10_000;
const VOICE_LEASE_CHANNEL_LABEL_MAX_LENGTH = 200;
const VOICE_LEASE_RECONNECT_WINDOW_MS = 30_000;

interface VoiceLeaseGrant {
	readonly gen: number;
	readonly since: number;
}

interface VoiceLeaseHolder {
	readonly viewId: string;
	readonly channel: string;
	readonly since: number;
}

interface ReconnectGrace {
	readonly viewId: string;
	readonly releasedAt: number;
}

interface PendingConfirm {
	readonly viewId: string;
	readonly channel: string;
	readonly resolve: (granted: VoiceLeaseGrant | null) => void;
}

type VoiceLeaseState =
	| {readonly kind: 'idle'}
	| {readonly kind: 'held'; readonly holder: VoiceLeaseHolder; readonly gen: number}
	| {
			readonly kind: 'handingOver';
			readonly from: VoiceLeaseHolder;
			readonly to: PendingConfirm | null;
			readonly gen: number;
			readonly timer: unknown;
	  };

export interface VoiceLeaseDependencies {
	readonly revoke: (viewId: string, gen: number) => void;
	readonly expire: (viewId: string) => boolean;
	readonly destroy: (viewId: string) => void;
	readonly setHolderActive: (viewId: string, active: boolean) => void;
	readonly changed: () => void;
	readonly now: () => number;
	readonly setTimeout: (callback: () => void, delayMs: number) => unknown;
	readonly clearTimeout: (timer: unknown) => void;
	readonly log: (message: string, detail?: Record<string, unknown>) => void;
}

function readChannelLabel(value: unknown): string {
	if (typeof value !== 'string') return '';
	return singleLineText(value).slice(0, VOICE_LEASE_CHANNEL_LABEL_MAX_LENGTH);
}

export class VoiceLease {
	private state: VoiceLeaseState = {kind: 'idle'};
	private generation = 0;
	private reconnectGrace: ReconnectGrace | null = null;

	public constructor(private readonly deps: VoiceLeaseDependencies) {}

	public holderViewId(): string | null {
		if (this.state.kind === 'held') return this.state.holder.viewId;
		return null;
	}

	public holderSince(viewId: string): number | null {
		if (this.state.kind === 'held' && this.state.holder.viewId === viewId) return this.state.holder.since;
		if (this.state.kind === 'handingOver' && this.state.from.viewId === viewId) return this.state.from.since;
		return null;
	}

	public holderChannel(viewId: string): string | null {
		if (this.state.kind === 'held' && this.state.holder.viewId === viewId) return this.state.holder.channel;
		return null;
	}

	public stateKind(): VoiceLeaseState['kind'] {
		return this.state.kind;
	}

	public otherHolder(viewId: string): VoiceLeaseHolder | null {
		const state = this.state;
		if (state.kind === 'idle') return null;
		const holder = state.kind === 'held' ? state.holder : state.from;
		return holder.viewId === viewId ? null : holder;
	}

	public acquire(viewId: string, channelValue: unknown, onScreen: boolean): VoiceLeaseGrant | null {
		const channel = readChannelLabel(channelValue);
		const state = this.state;
		if (state.kind === 'idle') {
			return onScreen || this.mayReconnect(viewId) ? this.grant(viewId, channel) : null;
		}
		if (state.kind === 'held' && state.holder.viewId === viewId) {
			this.state = {kind: 'held', holder: {...state.holder, channel}, gen: state.gen};
			this.deps.changed();
			return {gen: state.gen, since: state.holder.since};
		}
		return null;
	}

	public takeOver(viewId: string, channelValue: unknown): Promise<VoiceLeaseGrant | null> {
		const channel = readChannelLabel(channelValue);
		const state = this.state;
		if (state.kind === 'idle') {
			return Promise.resolve(this.grant(viewId, channel));
		}
		if (state.kind === 'held' && state.holder.viewId === viewId) {
			return Promise.resolve({gen: state.gen, since: state.holder.since});
		}
		if (state.kind === 'handingOver' && state.from.viewId === viewId) {
			return Promise.resolve(null);
		}
		return new Promise((resolve) => {
			const to: PendingConfirm = {viewId, channel, resolve};
			if (state.kind === 'handingOver') {
				state.to?.resolve(null);
				this.deps.clearTimeout(state.timer);
				this.startHandover(state.from, to);
				return;
			}
			if (state.kind === 'held') {
				this.startHandover(state.holder, to);
			}
		});
	}

	public ack(viewId: string, gen: unknown): void {
		const state = this.state;
		if (state.kind !== 'handingOver' || state.from.viewId !== viewId || state.gen !== gen) {
			this.deps.log('Ignored a stale voice lease acknowledgement', {viewId, gen});
			return;
		}
		this.completeHandover(state);
	}

	public release(viewId: string, gen: unknown): boolean {
		const state = this.state;
		if (state.kind !== 'held' || state.holder.viewId !== viewId || state.gen !== gen) {
			this.deps.log('Refused a stale voice lease release', {viewId, gen});
			return false;
		}
		this.toIdle(viewId);
		this.reconnectGrace = {viewId, releasedAt: this.deps.now()};
		return true;
	}

	public releaseView(viewId: string): void {
		if (this.reconnectGrace?.viewId === viewId) this.reconnectGrace = null;
		const state = this.state;
		if (state.kind === 'held' && state.holder.viewId === viewId) {
			this.toIdle(viewId);
			return;
		}
		if (state.kind !== 'handingOver') return;
		if (state.from.viewId === viewId) {
			this.completeHandover(state);
			return;
		}
		if (state.to?.viewId === viewId) {
			state.to.resolve(null);
			this.state = {kind: 'handingOver', from: state.from, to: null, gen: state.gen, timer: state.timer};
		}
	}

	private mayReconnect(viewId: string): boolean {
		const grace = this.reconnectGrace;
		return (
			grace !== null && grace.viewId === viewId && this.deps.now() - grace.releasedAt <= VOICE_LEASE_RECONNECT_WINDOW_MS
		);
	}

	private startHandover(from: VoiceLeaseHolder, to: PendingConfirm): void {
		this.reconnectGrace = null;
		this.generation += 1;
		const gen = this.generation;
		const timer = this.deps.setTimeout(() => this.expireHandover(gen), VOICE_LEASE_HANDOVER_TIMEOUT_MS);
		this.state = {kind: 'handingOver', from, to, gen, timer};
		this.deps.revoke(from.viewId, gen);
		this.deps.changed();
	}

	private expireHandover(gen: number): void {
		const state = this.state;
		if (state.kind !== 'handingOver' || state.gen !== gen) return;
		this.deps.log('The call holder did not leave in time, ending its call', {viewId: state.from.viewId});
		const documentRemains = this.deps.expire(state.from.viewId);
		const current = this.state;
		if (current.kind !== 'handingOver' || current.gen !== gen) return;
		if (!documentRemains) {
			this.completeHandover(current);
			return;
		}
		const timer = this.deps.setTimeout(() => this.abandonHandover(gen), VOICE_LEASE_HANDOVER_RESET_TIMEOUT_MS);
		this.state = {...current, timer};
	}

	private abandonHandover(gen: number): void {
		const state = this.state;
		if (state.kind !== 'handingOver' || state.gen !== gen) return;
		this.deps.log('The call holder did not restart in time, closing its view', {viewId: state.from.viewId});
		this.deps.destroy(state.from.viewId);
		const current = this.state;
		if (current.kind === 'handingOver' && current.gen === gen) this.completeHandover(current);
	}

	private completeHandover(state: Extract<VoiceLeaseState, {kind: 'handingOver'}>): void {
		this.deps.clearTimeout(state.timer);
		this.deps.setHolderActive(state.from.viewId, false);
		const to = state.to;
		if (to === null) {
			this.state = {kind: 'idle'};
			this.deps.changed();
			return;
		}
		to.resolve(this.grant(to.viewId, to.channel));
	}

	private grant(viewId: string, channel: string): VoiceLeaseGrant {
		this.reconnectGrace = null;
		this.generation += 1;
		const since = this.deps.now();
		this.state = {kind: 'held', holder: {viewId, channel, since}, gen: this.generation};
		this.deps.setHolderActive(viewId, true);
		this.deps.changed();
		return {gen: this.generation, since};
	}

	private toIdle(viewId: string): void {
		this.state = {kind: 'idle'};
		this.deps.setHolderActive(viewId, false);
		this.deps.changed();
	}
}
