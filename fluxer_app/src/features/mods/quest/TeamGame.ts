// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomSeed} from '@app/features/mods/garden/GardenGenes';
import {CallLink, peopleInCall} from '@app/features/mods/quest/CallLink';
import Clan from '@app/features/mods/quest/Clan';
import Progress from '@app/features/mods/quest/Progress';
import {isCount, isRunId, type PlayerCard, parsePlayerCard, parseRun} from '@app/features/mods/quest/TeamMessages';
import {
	choose,
	type Difficulty,
	type FighterCard,
	MODE_INFO,
	newFighter,
	newRun,
	playRound,
	prizeFor,
	startRun,
	TEAM_ACTIONS,
	type TeamAction,
	type TeamMode,
	type TeamPrize,
	type TeamRun,
} from '@app/features/mods/quest/TeamRules';
import SessionManager from '@app/features/platform/state/AuthSession';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, observableRef, runInAction} from 'mobx';

export const ROUND_MS = 15_000;
const TOPIC = 'fluxer.mods.team.v1';
const TICK_MS = 500;
const HEARTBEAT_MS = 3000;
const LOBBY_TIMEOUT_MS = 10_000;
const HOST_GONE_MS = 4000;
const LONGEST_NAME = 20;

interface OpenLobby {
	run: TeamRun;
	heardAt: number;
}

export function playerName(userId: string): string {
	const user = Users.getUser(userId);
	const name = user ? NicknameUtils.getNickname(user) : 'Someone';
	const letters = Array.from(name);
	return letters.length > LONGEST_NAME ? `${letters.slice(0, LONGEST_NAME - 1).join('')}…` : name;
}

/**
 * Parties and raids between the people in a call. One of them, the host, plays the enemy and tells the others what
 * happened. Everyone has the whole fight, so if the host leaves, the next one in line carries on.
 */
class TeamGame {
	run: TeamRun | null = null;
	prize: TeamPrize | null = null;
	/** Whether this call can carry messages between its members at all. */
	isShared = false;
	deadline = 0;
	lobbies: ReadonlyMap<string, OpenLobby> = new Map();
	players: ReadonlyMap<string, PlayerCard> = new Map();
	private readonly link: CallLink;
	private timer: ReturnType<typeof setInterval> | null = null;
	private lastSentAt = 0;
	private hostGoneSince: number | null = null;
	private lastCard = '';
	private paidRunId = '';
	/** Fights you walked out of, so that news still on its way does not pull you back in. */
	private readonly leftRunIds = new Set<string>();

	constructor() {
		makeAutoObservable<
			this,
			'link' | 'timer' | 'lastSentAt' | 'hostGoneSince' | 'lastCard' | 'paidRunId' | 'leftRunIds'
		>(
			this,
			{
				run: observableRef,
				prize: observableRef,
				lobbies: observableRef,
				players: observableRef,
				link: false,
				timer: false,
				lastSentAt: false,
				hostGoneSince: false,
				lastCard: false,
				paidRunId: false,
				leftRunIds: false,
			},
			{autoBind: true},
		);
		this.link = new CallLink(TOPIC, {onOpen: this.open, onClose: this.close, onMessage: this.receive});
	}

	get isHost(): boolean {
		return this.run !== null && this.run.hostId === SessionManager.userId;
	}

	get openLobbies(): Array<TeamRun> {
		return [...this.lobbies.values()].map(({run}) => run).filter(({id}) => id !== this.run?.id);
	}

	start(): () => void {
		const stop = this.link.start();
		this.timer = setInterval(this.tick, TICK_MS);
		return () => {
			if (this.timer !== null) clearInterval(this.timer);
			stop();
		};
	}

	create(mode: TeamMode, difficulty: Difficulty): void {
		const card = this.myCard();
		if (!this.isShared || !card || this.isBusy()) return;
		const id = `${Date.now().toString(36)}${randomSeed().toString(36)}`;
		this.follow(newRun(id, mode, difficulty, card, randomSeed()));
		this.sendRun();
	}

	join(runId: string): void {
		const lobby = this.lobbies.get(runId);
		const card = this.myCard();
		if (!lobby || !card || this.isBusy()) return;
		if (Progress.state.energy < MODE_INFO[lobby.run.mode].energy) return;
		this.leftRunIds.delete(runId);
		this.link.send({t: 'join', id: runId, card});
	}

	/** Leaves the lobby or the fight. A host hands over to the next in line first. */
	leave(): void {
		const {run} = this;
		const {userId} = SessionManager;
		if (!run || userId === null) return;
		this.leftRunIds.add(run.id);
		if (!this.isOver(run)) {
			const fighters = run.fighters.filter(({id}) => id !== userId);
			const [next] = fighters;
			if (!this.isHost) this.link.send({t: 'leave', id: run.id});
			else if (next) this.link.send({t: 'run', run: {...run, fighters, hostId: next.id, term: run.term + 1}, left: 0});
			else this.link.send({t: 'end', id: run.id});
		}
		this.forgetRun();
	}

	begin(): void {
		const {run} = this;
		if (!run || !this.isHost || run.phase !== 'lobby') return;
		if (run.fighters.length < MODE_INFO[run.mode].least) return;
		this.update(startRun(run));
	}

	act(action: TeamAction): void {
		const {run} = this;
		const {userId} = SessionManager;
		if (run?.phase !== 'fighting' || userId === null) return;
		if (!this.isHost) this.link.send({t: 'act', id: run.id, s: run.stage, r: run.round, a: action});
		// Shown at once, and confirmed by what the host sends next.
		const chosen = choose(run, userId, action);
		if (this.isHost) this.update(chosen);
		else this.run = chosen;
	}

	private isBusy(): boolean {
		return this.run !== null && !this.isOver(this.run);
	}

	private isOver(run: TeamRun): boolean {
		return run.phase === 'won' || run.phase === 'lost';
	}

	/** Nothing until you picked a hero, because without one there is nobody to fight beside. */
	private myCard(): PlayerCard | null {
		const {userId} = SessionManager;
		const {hero, prestige} = Progress.state;
		if (userId === null || !hero) return null;
		const {kind, gear, floor} = hero;
		const {level, strength} = Progress;
		return {id: userId, kind, gear, floor, level, prestige, strength, clanId: Clan.mine?.id ?? ''};
	}

	private open(): void {
		this.isShared = true;
		this.lastCard = '';
		this.link.send({t: 'ask'});
		this.shareCard();
		if (this.isHost) this.sendRun();
	}

	private close(): void {
		this.isShared = false;
		this.lobbies = new Map();
		this.players = new Map();
		this.forgetRun();
	}

	private forgetRun(): void {
		this.run = null;
		this.prize = null;
		this.hostGoneSince = null;
	}

	private shareCard(): void {
		if (!Progress.isShown) return;
		const card = this.myCard();
		const text = JSON.stringify(card);
		if (!card || text === this.lastCard) return;
		this.lastCard = text;
		this.link.send({t: 'card', card});
	}

	private sendRun(): void {
		if (!this.run) return;
		this.lastSentAt = Date.now();
		this.link.send({t: 'run', run: this.run, left: Math.max(0, this.deadline - Date.now())});
	}

	/** Only for the host: takes the next state of the fight and tells everyone. */
	private update(run: TeamRun): void {
		const isReady = run.phase === 'fighting' && run.fighters.every(({health, choice}) => health === 0 || choice);
		this.follow(isReady ? playRound(run, playerName) : run);
		this.sendRun();
	}

	private follow(run: TeamRun): void {
		const before = this.run?.id === run.id ? this.run : null;
		if (before?.round !== run.round || before.stage !== run.stage || before.phase !== run.phase) {
			this.deadline = Date.now() + ROUND_MS;
		}
		if (run.phase === 'fighting' && this.paidRunId !== run.id) {
			this.paidRunId = run.id;
			Progress.spendEnergy(MODE_INFO[run.mode].energy);
		}
		this.run = run;
		if (!this.isOver(run) || (before && this.isOver(before))) return;
		const prize = prizeFor(run, SessionManager.userId ?? '');
		if (Progress.claimTeamFight(`team:${run.id}`, prize.xp, prize.loot)) this.prize = prize;
	}

	private tick(): void {
		if (!this.isShared) return;
		const now = Date.now();
		this.shareCard();
		const people = peopleInCall();
		const isStale = [...this.lobbies.values()].some(({heardAt}) => now - heardAt > LOBBY_TIMEOUT_MS);
		if (isStale) {
			this.lobbies = new Map([...this.lobbies].filter(([, {heardAt}]) => now - heardAt <= LOBBY_TIMEOUT_MS));
		}
		if ([...this.players.keys()].some((userId) => !people.has(userId))) {
			this.players = new Map([...this.players].filter(([userId]) => people.has(userId)));
		}
		if (!this.run || this.isOver(this.run)) return;
		if (this.isHost) this.hostTick(this.run, people, now);
		else this.watchHost(this.run, people, now);
	}

	private hostTick(run: TeamRun, people: ReadonlySet<string>, now: number): void {
		const isHere = ({id}: FighterCard): boolean => id === SessionManager.userId || people.has(id);
		if (run.phase === 'lobby') {
			if (!run.fighters.every(isHere)) this.update({...run, fighters: run.fighters.filter(isHere)});
			else if (now - this.lastSentAt > HEARTBEAT_MS) this.sendRun();
			return;
		}
		// Nobody waits for someone who lost their connection. They can pick up where they were once they are back.
		const isWaiting = run.fighters.some((fighter) => isHere(fighter) && fighter.health > 0 && !fighter.choice);
		if (now >= this.deadline || !isWaiting) {
			this.follow(playRound(run, playerName));
			this.sendRun();
		} else if (now - this.lastSentAt > HEARTBEAT_MS) {
			this.sendRun();
		}
	}

	/** If the host is gone for good, the first one still here takes over. */
	private watchHost(run: TeamRun, people: ReadonlySet<string>, now: number): void {
		if (people.has(run.hostId)) {
			this.hostGoneSince = null;
			return;
		}
		this.hostGoneSince ??= now;
		if (now - this.hostGoneSince < HOST_GONE_MS) return;
		const {userId} = SessionManager;
		const next = run.fighters.find(({id}) => id === userId || people.has(id));
		if (!next || next.id !== userId) return;
		this.hostGoneSince = null;
		this.deadline = now + ROUND_MS;
		const fighters = run.phase === 'lobby' ? run.fighters.filter(({id}) => id !== run.hostId) : run.fighters;
		this.update({...run, fighters, hostId: next.id, term: run.term + 1});
	}

	private receive(message: unknown, senderId: string): void {
		if (!isRecord(message) || senderId === SessionManager.userId) return;
		runInAction(() => {
			switch (message.t) {
				case 'ask':
					this.lastCard = '';
					this.shareCard();
					if (this.isHost) this.sendRun();
					return;
				case 'card': {
					const card = parsePlayerCard(message.card);
					if (card?.id === senderId) this.players = new Map(this.players).set(senderId, card);
					return;
				}
				case 'run':
					this.receiveRun(message, senderId);
					return;
				case 'end':
					if (isRunId(message.id)) this.receiveEnd(message.id, senderId);
					return;
				default:
					if (this.run && this.isHost && message.id === this.run.id) this.receiveRequest(this.run, message, senderId);
			}
		});
	}

	private receiveRun(message: Record<string, unknown>, senderId: string): void {
		const run = parseRun(message.run);
		if (!run || !isCount(message.left, ROUND_MS)) return;
		const mine = this.run?.id === run.id ? this.run : null;
		const known = mine ?? this.lobbies.get(run.id)?.run ?? null;
		// The host speaks for the fight. Anyone else in it only does so when the hosting changes hands.
		const isFromHost = known === null ? run.hostId === senderId : known.hostId === senderId && run.term >= known.term;
		const isHandover = known !== null && run.term > known.term && known.fighters.some(({id}) => id === senderId);
		if (!isFromHost && !isHandover) return;
		const amIn = !this.leftRunIds.has(run.id) && run.fighters.some(({id}) => id === SessionManager.userId);
		if (amIn && (mine || (run.phase === 'lobby' && !this.isBusy()) || run.phase === 'fighting')) {
			if (!mine && this.isBusy()) return;
			if (mine && this.isOver(mine)) return;
			this.prize = null;
			this.follow(run);
			this.deadline = Date.now() + (this.isHost ? ROUND_MS : message.left);
			if (this.isHost) this.sendRun();
		} else if (mine) {
			this.forgetRun();
		}
		const lobbies = new Map(this.lobbies);
		if (run.phase === 'lobby') lobbies.set(run.id, {run, heardAt: Date.now()});
		else lobbies.delete(run.id);
		this.lobbies = lobbies;
	}

	private receiveEnd(runId: string, senderId: string): void {
		if (this.lobbies.get(runId)?.run.hostId !== senderId) return;
		this.lobbies = new Map([...this.lobbies].filter(([id]) => id !== runId));
	}

	private receiveRequest(run: TeamRun, message: Record<string, unknown>, senderId: string): void {
		const isIn = run.fighters.some(({id}) => id === senderId);
		if (message.t === 'join' && run.phase === 'lobby' && !isIn) {
			const card = parsePlayerCard(message.card);
			if (card?.id !== senderId || run.fighters.length >= MODE_INFO[run.mode].most) return;
			const {id, kind, strength, gear, clanId} = card;
			this.update({...run, fighters: [...run.fighters, newFighter({id, kind, strength, gear, clanId})]});
		} else if (message.t === 'leave' && isIn && !this.isOver(run)) {
			this.update({...run, fighters: run.fighters.filter(({id}) => id !== senderId)});
		} else if (message.t === 'act' && message.s === run.stage && message.r === run.round) {
			const action = TEAM_ACTIONS.find((candidate) => candidate === message.a);
			if (action && run.phase === 'fighting') this.update(choose(run, senderId, action));
		}
	}
}

export default new TeamGame();
