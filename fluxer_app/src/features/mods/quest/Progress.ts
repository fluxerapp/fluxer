// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomSeed} from '@app/features/mods/garden/GardenGenes';
import {
	CALL_MINUTE_XP,
	type Challenge,
	challengesFor,
	type Deed,
	dayOf,
	levelProgress,
	MESSAGE_COOLDOWN_MS,
	MESSAGE_XP,
	rankOf,
} from '@app/features/mods/quest/LevelRules';
import {MAX_ENERGY, newProgress, type ProgressState, parseProgress} from '@app/features/mods/quest/ProgressState';
import {
	type Action,
	canAct,
	type HeroKind,
	LOSS_XP,
	type Loot,
	lootFor,
	newHero,
	playTurn,
	startFight,
	takeLoot,
} from '@app/features/mods/quest/QuestRules';
import SessionManager from '@app/features/platform/state/AuthSession';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, observableRef, runInAction} from 'mobx';

const PROGRESS_KEY = 'fluxer:mods:progress';
const KEPT_BOSS_REWARDS = 20;
const MOST_CELEBRATIONS = 5;
const logger = new Logger('Progress');

export interface Celebration {
	id: number;
	kind: 'level' | 'challenge';
	title: string;
	detail: string;
}

export interface FightResult {
	won: boolean;
	floor: number;
	loot: Loot | null;
}

interface SavedProgress {
	shown: boolean;
	effects: boolean;
	people: Readonly<Record<string, ProgressState>>;
}

function readSaved(): SavedProgress {
	try {
		const saved: unknown = JSON.parse(AppStorage.getItem(PROGRESS_KEY) ?? 'null');
		if (!isRecord(saved)) return {shown: true, effects: true, people: {}};
		const people = isRecord(saved.people) ? Object.entries(saved.people) : [];
		return {
			shown: saved.shown !== false,
			effects: saved.effects !== false,
			people: Object.fromEntries(people.map(([userId, state]) => [userId, parseProgress(state)])),
		};
	} catch (error) {
		logger.debug('Failed to read your progress', error);
		return {shown: true, effects: true, people: {}};
	}
}

/** Your level, challenges and hero. Fluxer's servers know nothing of these, so they live on this device. */
class Progress {
	celebrations: ReadonlyArray<Celebration> = [];
	lastFight: FightResult | null = null;
	private saved = readSaved();
	private lastPaidMessageAt = 0;
	private nextCelebrationId = 1;

	constructor() {
		makeAutoObservable<this, 'saved' | 'lastPaidMessageAt' | 'nextCelebrationId'>(
			this,
			{
				saved: observableRef,
				celebrations: observableRef,
				lastFight: observableRef,
				lastPaidMessageAt: false,
				nextCelebrationId: false,
			},
			{autoBind: true},
		);
		AppStorage.subscribe(
			(event) => {
				if (event.key === null || event.key === PROGRESS_KEY) this.reload();
			},
			{source: 'external'},
		);
	}

	get isShown(): boolean {
		return this.saved.shown;
	}

	get hasEffects(): boolean {
		return this.saved.effects;
	}

	get state(): ProgressState {
		return this.saved.people[SessionManager.userId ?? ''] ?? newProgress();
	}

	get level(): number {
		return levelProgress(this.state.xp).level;
	}

	setShown(shown: boolean): void {
		this.save({...this.saved, shown});
	}

	setEffects(effects: boolean): void {
		this.save({...this.saved, effects});
	}

	challenges(now: number): Array<Challenge & {count: number; isDone: boolean}> {
		const day = dayOf(now);
		const {counts, day: countedDay} = this.state;
		return challengesFor(SessionManager.userId ?? '', day).map((challenge) => {
			const count = countedDay === day ? Math.min(counts[challenge.deed], challenge.goal) : 0;
			return {...challenge, count, isDone: count >= challenge.goal};
		});
	}

	/** A message of yours arrived. Every open window hears of it, so it is only counted if none has yet. */
	noteMessage(messageId: string): void {
		if (!this.isShown) return;
		const now = Date.now();
		if (now - this.lastPaidMessageAt < MESSAGE_COOLDOWN_MS) return;
		this.reload();
		const {state} = this;
		if (state.lastMessageId === messageId || now - state.lastMessageAt < MESSAGE_COOLDOWN_MS) return;
		this.lastPaidMessageAt = now;
		this.change({
			lastMessageId: messageId,
			lastMessageAt: now,
			energy: Math.min(MAX_ENERGY, state.energy + 1),
		});
		this.reward(MESSAGE_XP, 'messages');
	}

	noteCallMinute(): void {
		if (!this.isShown) return;
		const {energy, callMinutes} = this.state;
		const minutes = callMinutes + 1;
		this.change({callMinutes: minutes, energy: Math.min(MAX_ENERGY, energy + (minutes % 2 === 0 ? 1 : 0))});
		this.reward(CALL_MINUTE_XP, 'callMinutes');
	}

	noteDeed(deed: Deed): void {
		if (this.isShown) this.reward(0, deed);
	}

	claimBoss(key: string, xp: number): boolean {
		const {bosses} = this.state;
		if (!this.isShown || bosses.includes(key)) return false;
		this.change({bosses: [...bosses, key].slice(-KEPT_BOSS_REWARDS)});
		this.reward(xp, null);
		return true;
	}

	chooseHero(kind: HeroKind): void {
		const {hero} = this.state;
		this.lastFight = null;
		this.change({hero: hero ? {...hero, kind} : newHero(kind), fight: null});
	}

	startFight(): void {
		const {hero, energy, fight} = this.state;
		if (!hero || fight || energy < 1) return;
		this.lastFight = null;
		this.change({energy: energy - 1, fight: startFight(hero, this.level, randomSeed())});
	}

	act(action: Action): void {
		const {hero, fight} = this.state;
		if (!hero || !fight || !canAct(action, fight, hero)) return;
		const turn = playTurn(fight, action, hero, this.level);
		const tired = turn.potionUsed ? {...hero, potions: hero.potions - 1} : hero;
		if (turn.outcome === 'going') {
			this.change({hero: tired, fight: turn.fight});
			return;
		}
		const won = turn.outcome === 'won';
		const loot = won ? lootFor(tired, fight.floor, fight.seed) : null;
		this.lastFight = {won, floor: fight.floor, loot};
		this.change({hero: loot ? takeLoot(tired, loot) : tired, fight: null});
		this.reward(loot?.xp ?? LOSS_XP, won ? 'wins' : null);
	}

	dismiss(id: number): void {
		this.celebrations = this.celebrations.filter((celebration) => celebration.id !== id);
	}

	/** Adds what a deed is worth, and the prize of every challenge it finishes. */
	private reward(xp: number, deed: Deed | null): void {
		const now = Date.now();
		const day = dayOf(now);
		const before = this.state;
		const today = before.day === day ? before.counts : newProgress().counts;
		const counts = deed === null ? today : {...today, [deed]: today[deed] + 1};
		const finished = challengesFor(SessionManager.userId ?? '', day).filter(
			(challenge) => today[challenge.deed] < challenge.goal && counts[challenge.deed] >= challenge.goal,
		);
		const total = finished.reduce((sum, challenge) => sum + challenge.xp, before.xp + xp);
		this.change({day, counts, xp: total});
		for (const challenge of finished)
			this.celebrate('challenge', challenge.label, `Challenge done: +${challenge.xp} XP`);
		const {level} = levelProgress(total);
		if (level > levelProgress(before.xp).level) this.celebrate('level', `Level ${level}`, rankOf(level));
	}

	private celebrate(kind: Celebration['kind'], title: string, detail: string): void {
		if (!this.hasEffects) return;
		const celebration = {id: this.nextCelebrationId++, kind, title, detail};
		this.celebrations = [...this.celebrations, celebration].slice(-MOST_CELEBRATIONS);
	}

	private change(changes: Partial<ProgressState>): void {
		const {userId} = SessionManager;
		if (userId === null) return;
		this.save({...this.saved, people: {...this.saved.people, [userId]: {...this.state, ...changes}}});
	}

	private reload(): void {
		runInAction(() => {
			this.saved = readSaved();
		});
	}

	private save(saved: SavedProgress): void {
		this.saved = saved;
		try {
			AppStorage.setItem(PROGRESS_KEY, JSON.stringify(saved));
		} catch (error) {
			logger.warn('Failed to save your progress', error);
		}
	}
}

export default new Progress();
