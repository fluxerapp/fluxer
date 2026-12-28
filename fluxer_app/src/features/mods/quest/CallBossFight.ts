// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	BOSS_XP,
	type BossMessage,
	bossIn,
	type CallBoss,
	covers,
	type Damage,
	encodeBossMessage,
	HIT_COOLDOWN_MS,
	healthLeft,
	mergeDamage,
	parseBossMessage,
} from '@app/features/mods/quest/BossRules';
import Progress from '@app/features/mods/quest/Progress';
import {heroStats, newHero} from '@app/features/mods/quest/QuestRules';
import SessionManager from '@app/features/platform/state/AuthSession';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isNonSfuRoom} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {type RemoteParticipant, type Room, RoomEvent} from 'livekit-client';
import {makeAutoObservable, observableRef, runInAction} from 'mobx';

const TOPIC = 'fluxer.mods.boss.v1';
const MINUTE_MS = 60_000;
const ANSWER_WITHIN_MS = 1500;
const CRIT_DAMAGE = 1.8;
const logger = new Logger('CallBossFight');

/** One boss that everyone in a call fights together. It also counts your minutes in calls. */
class CallBossFight {
	boss: CallBoss | null = null;
	damage: Damage = new Map();
	/** Whether this call can carry messages between its members, so that they all fight the same boss. */
	isShared = false;
	nextHitAt = 0;
	private channelId: string | null = null;
	private room: Room | null = null;
	private unbindRoom: (() => void) | null = null;
	private minuteTimer: ReturnType<typeof setInterval> | null = null;
	private answerTimer: ReturnType<typeof setTimeout> | null = null;

	constructor() {
		makeAutoObservable<this, 'channelId' | 'room' | 'unbindRoom' | 'minuteTimer' | 'answerTimer'>(
			this,
			{
				boss: observableRef,
				damage: observableRef,
				channelId: false,
				room: false,
				unbindRoom: false,
				minuteTimer: false,
				answerTimer: false,
			},
			{autoBind: true},
		);
	}

	get healthLeft(): number {
		return this.boss ? healthLeft(this.boss, this.damage) : 0;
	}

	start(): () => void {
		const unsubscribe = MediaEngine.subscribe(this.followCall);
		this.minuteTimer = setInterval(this.passMinute, MINUTE_MS);
		this.followCall();
		return () => {
			unsubscribe();
			if (this.minuteTimer !== null) clearInterval(this.minuteTimer);
			this.leave();
		};
	}

	/** Moves on to the next boss once the time of this one is up. */
	refresh(): void {
		if (this.channelId === null) return;
		const boss = bossIn(this.channelId, Date.now());
		if (boss.key === this.boss?.key) return;
		this.boss = boss;
		this.damage = new Map();
	}

	hit(): number {
		const now = Date.now();
		this.refresh();
		const {userId} = SessionManager;
		if (!this.boss || userId === null || now < this.nextHitAt || this.healthLeft === 0) return 0;
		this.nextHitAt = now + HIT_COOLDOWN_MS;
		const stats = heroStats(Progress.state.hero ?? newHero('knight'), Progress.strength);
		const isCrit = Math.random() < stats.critChance;
		const dealt = Math.max(1, Math.round(stats.power * (0.9 + Math.random() * 0.2) * (isCrit ? CRIT_DAMAGE : 1)));
		const mine = (this.damage.get(userId) ?? 0) + dealt;
		this.damage = mergeDamage(this.damage, new Map([[userId, mine]]));
		this.publish({asks: false, round: this.boss.round, damage: new Map([[userId, mine]])});
		Progress.noteDeed('bossHits');
		this.payOut();
		return dealt;
	}

	private payOut(): void {
		if (!this.boss || this.healthLeft > 0) return;
		if ((this.damage.get(SessionManager.userId ?? '') ?? 0) > 0) Progress.claimBoss(this.boss.key, BOSS_XP);
	}

	private passMinute(): void {
		this.refresh();
		if (this.channelId === null || !MediaEngine.connected) return;
		// Waiting alone in a channel is not a call.
		const people = Object.values(MediaEngine.participants);
		if (people.some(({userId}) => userId && userId !== SessionManager.userId)) Progress.noteCallMinute();
	}

	private followCall(): void {
		if (!MediaEngine.connected && MediaEngine.reconnecting) return;
		const channelId = MediaEngine.connected ? MediaEngine.channelId : null;
		if (channelId === null) {
			this.leave();
			return;
		}
		if (channelId !== this.channelId) {
			this.channelId = channelId;
			this.refresh();
		}
		if (this.room !== MediaEngine.room) this.bindRoom(MediaEngine.room);
	}

	private leave(): void {
		this.bindRoom(null);
		this.channelId = null;
		this.boss = null;
		this.damage = new Map();
	}

	private bindRoom(room: Room | null): void {
		this.unbindRoom?.();
		this.unbindRoom = null;
		this.cancelAnswer();
		this.room = room;
		this.isShared = room !== null && !isNonSfuRoom(room);
		if (!room || !this.isShared) return;
		const receive = (payload: Uint8Array, _sender?: RemoteParticipant, _kind?: unknown, topic?: string): void => {
			if (topic !== TOPIC) return;
			const message = parseBossMessage(new TextDecoder().decode(payload));
			if (message) runInAction(() => this.receive(message));
		};
		room.on(RoomEvent.DataReceived, receive);
		room.on(RoomEvent.Reconnected, this.ask);
		this.unbindRoom = () => {
			room.off(RoomEvent.DataReceived, receive);
			room.off(RoomEvent.Reconnected, this.ask);
		};
		this.ask();
	}

	private ask(): void {
		if (this.boss) this.publish({asks: true, round: this.boss.round, damage: this.damage});
	}

	private receive({asks, round, damage}: BossMessage): void {
		this.refresh();
		if (this.boss?.round !== round) return;
		// Someone else already told the newcomer everything there is to tell.
		if (!asks && covers(damage, this.damage)) this.cancelAnswer();
		if (asks && !covers(damage, this.damage)) this.scheduleAnswer();
		this.damage = mergeDamage(this.damage, damage);
		this.payOut();
	}

	private scheduleAnswer(): void {
		this.answerTimer ??= setTimeout(() => {
			this.answerTimer = null;
			if (this.boss) this.publish({asks: false, round: this.boss.round, damage: this.damage});
		}, Math.random() * ANSWER_WITHIN_MS);
	}

	private cancelAnswer(): void {
		if (this.answerTimer !== null) clearTimeout(this.answerTimer);
		this.answerTimer = null;
	}

	private publish(message: BossMessage): void {
		const {room} = this;
		if (!room || !this.isShared) return;
		const payload = new TextEncoder().encode(encodeBossMessage(message));
		room.localParticipant.publishData(payload, {reliable: true, topic: TOPIC}).catch((error: unknown) => {
			logger.debug('Failed to send a boss message', error);
		});
	}
}

export default new CallBossFight();
