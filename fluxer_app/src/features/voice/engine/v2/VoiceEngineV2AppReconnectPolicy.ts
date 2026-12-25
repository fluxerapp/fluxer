// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {Store} from '@app/features/voice/engine/Store';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import type {Subscription} from 'rxjs';

const logger = new Logger('VoiceEngineV2AppReconnectPolicy');
export const RECONNECT_WINDOW_MS = 90_000;
export const LIVEKIT_RECONNECT_WINDOW_MS = 30_000;
export const MAX_RECONNECT_ATTEMPTS = 5;
export const RECONNECT_BASE_DELAY_MS = 1500;
const RECONNECT_MAX_DELAY_MS = 12_000;
const RECONNECT_JITTER_RATIO = 0.25;

function reconnectDelayAfter(attempts: number): number {
	const nominal = Math.min(RECONNECT_BASE_DELAY_MS * 2 ** attempts, RECONNECT_MAX_DELAY_MS);
	return Math.round(nominal * (1 + RECONNECT_JITTER_RATIO * Math.random()));
}

export interface VoiceEngineV2AppReconnectState {
	lastConnectedGuildId: string | null;
	lastConnectedChannelId: string | null;
	shouldReconnect: boolean;
	disconnectReason: 'user' | 'error' | 'server' | null;
	lastDisconnectTime: number | null;
	reconnectAttempts: number;
	nextReconnectDelay: number;
}

const initialReconnectState: VoiceEngineV2AppReconnectState = {
	lastConnectedGuildId: null,
	lastConnectedChannelId: null,
	shouldReconnect: false,
	disconnectReason: null,
	lastDisconnectTime: null,
	reconnectAttempts: 0,
	nextReconnectDelay: RECONNECT_BASE_DELAY_MS,
};

export class VoiceEngineV2AppReconnectPolicy extends Store {
	reconnectState: VoiceEngineV2AppReconnectState = initialReconnectState;
	private reconnectTimerSub: Subscription | null = null;

	get shouldAutoReconnect(): boolean {
		const r = this.reconnectState;
		if (r.disconnectReason === 'user') return false;
		if (!r.shouldReconnect) return false;
		if (!r.lastConnectedGuildId || !r.lastConnectedChannelId) return false;
		const windowMs = isFluxerVoiceSwitchOn() ? RECONNECT_WINDOW_MS : LIVEKIT_RECONNECT_WINDOW_MS;
		if (r.lastDisconnectTime !== null && Date.now() - r.lastDisconnectTime > windowMs) return false;
		if (r.reconnectAttempts >= MAX_RECONNECT_ATTEMPTS) return false;
		return true;
	}

	canRetry(guildId: string | null, channelId: string | null): boolean {
		if (!isFluxerVoiceSwitchOn()) return false;
		const r = this.reconnectState;
		if (r.disconnectReason !== 'error' || r.reconnectAttempts === 0) return false;
		if (r.reconnectAttempts >= MAX_RECONNECT_ATTEMPTS) return false;
		if (channelId === null || r.lastConnectedChannelId !== channelId) return false;
		if (r.lastConnectedGuildId !== guildId) return false;
		return r.lastDisconnectTime === null || Date.now() - r.lastDisconnectTime <= RECONNECT_WINDOW_MS;
	}

	get lastConnectedChannel(): {
		guildId: string;
		channelId: string;
	} | null {
		const r = this.reconnectState;
		if (r.lastConnectedGuildId && r.lastConnectedChannelId) {
			return {
				guildId: r.lastConnectedGuildId,
				channelId: r.lastConnectedChannelId,
			};
		}
		return null;
	}

	setLastConnectedChannel(guildId: string | null, channelId: string): void {
		this.update(() => {
			this.reconnectState = {
				...this.reconnectState,
				lastConnectedGuildId: guildId,
				lastConnectedChannelId: channelId,
			};
		});
	}

	get reconnectDelay(): number {
		return this.reconnectState.nextReconnectDelay;
	}

	setReconnectState(reason: 'user' | 'error' | 'server'): void {
		if (!isFluxerVoiceSwitchOn()) {
			this.setLiveKitReconnectState(reason);
			return;
		}
		if (reason !== 'error') {
			this.endEpisode(reason);
			return;
		}
		this.update(() => {
			const r = this.reconnectState;
			this.reconnectState = {
				...r,
				shouldReconnect: true,
				disconnectReason: reason,
				lastDisconnectTime: r.lastDisconnectTime ?? Date.now(),
			};
		});
		logger.debug('Reconnect state updated', {reason, shouldReconnect: true});
	}

	private setLiveKitReconnectState(reason: 'user' | 'error' | 'server'): void {
		const shouldReconnect = reason === 'error';
		this.update(() => {
			this.reconnectState = {
				...this.reconnectState,
				shouldReconnect,
				disconnectReason: reason,
				lastDisconnectTime: Date.now(),
			};
		});
		logger.debug('Reconnect state updated', {reason, shouldReconnect});
	}

	endEpisode(reason: 'user' | 'error' | 'server'): void {
		this.update(() => {
			this.reconnectState = {
				...this.reconnectState,
				shouldReconnect: false,
				disconnectReason: reason,
				lastDisconnectTime: null,
				reconnectAttempts: 0,
				nextReconnectDelay: RECONNECT_BASE_DELAY_MS,
			};
		});
		logger.debug('Reconnect episode ended', {reason});
	}

	resetOnConnection(): void {
		this.update(() => {
			this.reconnectState = {
				...this.reconnectState,
				reconnectAttempts: 0,
				nextReconnectDelay: RECONNECT_BASE_DELAY_MS,
				shouldReconnect: false,
				lastDisconnectTime: isFluxerVoiceSwitchOn() ? null : this.reconnectState.lastDisconnectTime,
			};
		});
		this.clearReconnectTimer();
	}

	markAttempted(): void {
		if (!isFluxerVoiceSwitchOn()) {
			this.update(() => {
				this.reconnectState = {...this.reconnectState, shouldReconnect: false};
			});
			return;
		}
		this.update(() => {
			const reconnectAttempts = this.reconnectState.reconnectAttempts + 1;
			this.reconnectState = {
				...this.reconnectState,
				shouldReconnect: false,
				reconnectAttempts,
				nextReconnectDelay: reconnectDelayAfter(reconnectAttempts),
			};
		});
	}

	forgetChannel(channelId: string): void {
		if (this.reconnectState.lastConnectedChannelId !== channelId) {
			return;
		}
		this.clearReconnectTimer();
		this.update(() => {
			this.reconnectState = initialReconnectState;
		});
	}

	private clearReconnectTimer(): void {
		this.reconnectTimerSub?.unsubscribe();
		this.reconnectTimerSub = null;
	}

	cleanup(): void {
		this.clearReconnectTimer();
	}
}
