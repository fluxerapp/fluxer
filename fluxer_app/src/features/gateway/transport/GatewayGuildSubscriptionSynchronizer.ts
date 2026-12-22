// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewaySocket} from '@app/features/gateway/transport/GatewaySocket';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {FAVORITES_GUILD_ID} from '@fluxer/constants/src/AppConstants';

const logger = new Logger('GatewayGuildSubscriptionSynchronizer');

const GUILD_SYNC_TIMEOUT_MS = 10_000;
const GUILD_SYNC_MAX_TIMEOUT_MS = 60_000;

interface GatewayGuildSubscriptionHost {
	getSocket(): GatewaySocket | null;
	isReady(): boolean;
	getSessionId(): string | null;
	getSelectedGuildId(): string | null;
}

interface GuildSubscriptionSyncRequest {
	readonly force: boolean;
	readonly reason: string | null;
}

interface GuildSyncRequest {
	readonly nonce: number;
	readonly attempts: number;
	readonly sent: boolean;
	readonly timeoutId: ReturnType<typeof setTimeout> | null;
}

function createSyncNonce(): number {
	return crypto.getRandomValues(new Uint32Array(1))[0] + 1;
}

function guildSyncTimeout(attempts: number): number {
	return Math.min(GUILD_SYNC_TIMEOUT_MS * 2 ** (attempts - 1), GUILD_SYNC_MAX_TIMEOUT_MS);
}

export class GatewayGuildSubscriptionSynchronizer {
	private readonly requests = new Map<string, GuildSyncRequest>();
	private readonly completedSessionByGuild = new Map<string, string>();
	private initialGuildIdAtIdentify: string | null = null;

	constructor(private readonly host: GatewayGuildSubscriptionHost) {}

	sync(guildId: string, request: GuildSubscriptionSyncRequest): void {
		if (!guildId || guildId === FAVORITES_GUILD_ID) {
			return;
		}
		const current = this.requests.get(guildId);
		if (!request.force && (this.hasCompleted(guildId) || current?.sent === true)) {
			return;
		}
		const nonce = request.force || current === undefined ? createSyncNonce() : current.nonce;
		this.send(guildId, nonce, request.reason, 1);
	}

	private send(guildId: string, nonce: number, reason: string | null, attempts: number): void {
		this.forget(guildId);
		const socket = this.host.getSocket();
		const sent =
			socket !== null &&
			this.host.isReady() &&
			socket.updateGuildSubscriptions({
				subscriptions: {
					[guildId]: {
						active: true,
						sync: true,
						sync_nonce: nonce,
					},
				},
			});
		if (!sent) {
			logger.debug('Guild sync request was not sent, will retry', {guildId, reason, attempts});
		}
		const request: GuildSyncRequest = {
			nonce,
			attempts,
			sent,
			timeoutId: setTimeout(() => this.retry(guildId, request), guildSyncTimeout(attempts)),
		};
		this.requests.set(guildId, request);
	}

	private retry(guildId: string, request: GuildSyncRequest): void {
		if (this.requests.get(guildId) !== request) {
			return;
		}
		if (this.host.getSelectedGuildId() !== guildId) {
			this.requests.set(guildId, {...request, sent: false, timeoutId: null});
			return;
		}
		if (request.sent) {
			logger.warn('GUILD_SYNC did not arrive in time, asking again', {guildId, attempts: request.attempts});
		}
		this.send(guildId, request.nonce, 'sync-retry', request.attempts + 1);
	}

	hasCompleted(guildId: string): boolean {
		const sessionId = this.host.getSessionId();
		return sessionId !== null && this.completedSessionByGuild.get(guildId) === sessionId;
	}

	markCompleted(guildId: string): void {
		const sessionId = this.host.getSessionId();
		if (!guildId || !sessionId) {
			return;
		}
		this.completedSessionByGuild.set(guildId, sessionId);
		this.forget(guildId);
	}

	clearPending(): void {
		for (const [guildId, request] of Array.from(this.requests)) {
			if (!request.sent) {
				this.forget(guildId);
			}
		}
	}

	flush(): void {
		const guildIds = new Set<string>();
		for (const [guildId, request] of this.requests) {
			if (!request.sent) {
				guildIds.add(guildId);
			}
		}
		const selectedGuildId = this.host.getSelectedGuildId();
		if (selectedGuildId) {
			guildIds.add(selectedGuildId);
		}
		for (const guildId of guildIds) {
			this.sync(guildId, {force: false, reason: 'flush'});
		}
	}

	recordInitialGuild(guildId: string | null): void {
		this.initialGuildIdAtIdentify = guildId;
	}

	markInitialGuildCompleted(sessionId: string | null): void {
		const guildId = this.initialGuildIdAtIdentify;
		if (!guildId || !sessionId) {
			return;
		}
		this.completedSessionByGuild.set(guildId, sessionId);
	}

	private forget(guildId: string): void {
		const request = this.requests.get(guildId);
		if (request === undefined) {
			return;
		}
		if (request.timeoutId !== null) {
			clearTimeout(request.timeoutId);
		}
		this.requests.delete(guildId);
	}

	resetSocketTracking(): void {
		for (const [guildId, request] of Array.from(this.requests)) {
			this.forget(guildId);
			this.requests.set(guildId, {...request, sent: false, timeoutId: null});
		}
	}

	resetConnectionTracking(): void {
		for (const guildId of Array.from(this.requests.keys())) {
			this.forget(guildId);
		}
		this.completedSessionByGuild.clear();
	}

	clearInitialGuild(): void {
		this.initialGuildIdAtIdentify = null;
	}
}
