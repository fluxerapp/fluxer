// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';

const VOICE_OPS_SERVER_MOVED_FEATURE = 'server_moved';
const VOICE_OPS_SERVER_MOVED_FEATURES_TTL_MS = 60_000;
const VOICE_OPS_SERVER_MOVED_PARALLEL = 8;
const VOICE_OPS_SERVER_MOVED_ATTEMPTS = 6;
const VOICE_OPS_SERVER_MOVED_RETRY_FIRST_MS = 250;
const VOICE_OPS_SERVER_MOVED_RETRY_MAX_MS = 4_000;

export interface VoiceOpsServerMove {
	room: string;
	userId: string;
	conn: string;
	serverId: string;
	regionId: string;
	epoch: number;
}

type Delivery = 'applied' | 'refused' | 'unsupported' | 'failed';

export type VoiceOpsServerMovedGateway = Pick<IGatewayService, 'voiceServerMoved' | 'voiceGatewayFeatures'>;

export interface VoiceOpsServerMovedTimers {
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
}

const realTimers: VoiceOpsServerMovedTimers = {
	setTimeout: (callback, delayMs) => setTimeout(callback, delayMs),
	clearTimeout: (handle) => clearTimeout(handle as ReturnType<typeof setTimeout>),
};

interface Queued {
	readonly move: VoiceOpsServerMove;
	readonly attempts: number;
	readonly dueAt: number;
}

function moveKey(move: VoiceOpsServerMove): string {
	return `${move.room}\u0000${move.conn}`;
}

export class VoiceOpsServerMoved {
	private features: {ready: boolean; checkedAt: number} | null = null;
	private readonly queued = new Map<string, Queued>();
	private readonly sending = new Set<string>();
	private wake: {handle: unknown; at: number} | null = null;
	private asking: Promise<boolean | null> | null = null;

	constructor(
		private readonly gateway: () => VoiceOpsServerMovedGateway | null,
		private readonly now: () => number,
		private readonly timers: VoiceOpsServerMovedTimers = realTimers,
	) {}

	notify(move: VoiceOpsServerMove): void {
		const key = moveKey(move);
		const current = this.queued.get(key);
		if (current !== undefined && current.move.epoch > move.epoch) return;
		this.queued.set(key, {move, attempts: 0, dueAt: this.now()});
		this.pump();
	}

	private pump(): void {
		const now = this.now();
		let next: number | null = null;
		for (const [key, entry] of this.queued) {
			if (this.sending.size >= VOICE_OPS_SERVER_MOVED_PARALLEL) break;
			if (this.sending.has(key)) continue;
			if (entry.dueAt > now) {
				next = next === null ? entry.dueAt : Math.min(next, entry.dueAt);
				continue;
			}
			this.sending.add(key);
			void this.send(key, entry);
		}
		this.arm(next);
	}

	private arm(at: number | null): void {
		if (this.wake !== null && at !== null && this.wake.at <= at) return;
		if (this.wake !== null) this.timers.clearTimeout(this.wake.handle);
		this.wake = null;
		if (at === null) return;
		const handle = this.timers.setTimeout(
			() => {
				if (this.wake?.handle !== handle) return;
				this.wake = null;
				this.pump();
			},
			Math.max(0, at - this.now()),
		);
		this.wake = {handle, at};
	}

	private async send(key: string, entry: Queued): Promise<void> {
		const outcome = await this.deliver(entry.move);
		this.sending.delete(key);
		if (this.queued.get(key) === entry) {
			const attempts = entry.attempts + 1;
			if (outcome === 'failed' && attempts < VOICE_OPS_SERVER_MOVED_ATTEMPTS) {
				const delayMs = Math.min(
					VOICE_OPS_SERVER_MOVED_RETRY_FIRST_MS * 2 ** entry.attempts,
					VOICE_OPS_SERVER_MOVED_RETRY_MAX_MS,
				);
				this.queued.set(key, {move: entry.move, attempts, dueAt: this.now() + delayMs});
			} else {
				if (outcome === 'failed') {
					Logger.warn(
						{conn: entry.move.conn, attempts},
						'Gave up reporting the destination of a voice move to the gateway',
					);
				}
				this.queued.delete(key);
			}
		}
		this.pump();
	}

	private async deliver(move: VoiceOpsServerMove): Promise<Delivery> {
		const gateway = this.gateway();
		const context = parseRoomName(move.room);
		if (gateway === null || context === null) return 'unsupported';
		const capable = await this.capable(gateway);
		if (capable !== true) return capable === null ? 'failed' : 'unsupported';
		try {
			const reply = await gateway.voiceServerMoved({
				...(isDMRoom(context) ? {} : {guildId: context.guildId}),
				channelId: context.channelId,
				userId: createUserID(BigInt(move.userId)),
				connectionId: move.conn,
				regionId: move.regionId,
				serverId: move.serverId,
				moveEpoch: move.epoch,
			});
			if (reply.accepted) return 'applied';
			Logger.debug({conn: move.conn, reason: reply.reason}, 'Gateway kept its voice server after a seamless move');
			return 'refused';
		} catch (error) {
			Logger.debug({error, conn: move.conn}, 'Gateway voice server move notice failed, retrying');
			return 'failed';
		}
	}

	private capable(gateway: VoiceOpsServerMovedGateway): Promise<boolean | null> {
		const cached = this.features;
		if (cached !== null && this.now() - cached.checkedAt < VOICE_OPS_SERVER_MOVED_FEATURES_TTL_MS) {
			return Promise.resolve(cached.ready);
		}
		if (this.asking === null) {
			this.asking = this.askFeatures(gateway).finally(() => {
				this.asking = null;
			});
		}
		return this.asking;
	}

	private async askFeatures(gateway: VoiceOpsServerMovedGateway): Promise<boolean | null> {
		try {
			const ready = (await gateway.voiceGatewayFeatures()).includes(VOICE_OPS_SERVER_MOVED_FEATURE);
			this.features = {ready, checkedAt: this.now()};
			return ready;
		} catch (error) {
			Logger.debug({error}, 'Gateway voice features unavailable, retrying the move notice');
			return null;
		}
	}
}
