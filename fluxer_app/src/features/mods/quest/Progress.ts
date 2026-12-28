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
import {canPrestige, prestigeBonus, prestigeName, strengthOf} from '@app/features/mods/quest/PrestigeRules';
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
	takeTeamLoot,
} from '@app/features/mods/quest/QuestRules';
import SessionManager from '@app/features/platform/state/AuthSession';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, observableRef, runInAction} from 'mobx';

const PROGRESS_KEY = 'fluxer:mods:progress';
const KEPT_REWARDS = 60;
const CLAN_REWARD = 'clan:';
const MOST_CELEBRATIONS = 5;
const logger = new Logger('Progress');

export interface Celebration {
	id: number;
	kind: 'level' | 'challenge' | 'prestige';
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
	/** Extra XP from your clan, as a share: 0.1 is 10% more. */
	clanBonus = 0;
	private readonly earners = new Set<(xp: number) => void>();
	private saved = readSaved();
	private lastPaidMessageAt = 0;
	private nextCelebrationId = 1;

	constructor() {
		makeAutoObservable<this, 'saved' | 'earners' | 'lastPaidMessageAt' | 'nextCelebrationId'>(
			this,
			{
				saved: observableRef,
				celebrations: observableRef,
				lastFight: observableRef,
				earners: false,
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

	/** Level and prestige together: what counts in a fight. */
	get strength(): number {
		return strengthOf(this.level, this.state.prestige);
	}

	get bonus(): number {
		return prestigeBonus(this.state.prestige) + this.clanBonus;
	}

	setClanBonus(bonus: number): void {
		this.clanBonus = bonus;
	}

	/** Calls back with all XP as it is earned. */
	onEarned(listener: (xp: number) => void): void {
		this.earners.add(listener);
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

	spendEnergy(amount: number): boolean {
		const {energy} = this.state;
		if (energy < amount) return false;
		this.change({energy: energy - amount});
		return true;
	}

	/** Starts over from level 1 and floor 1, but stronger. Gear, potions and clan stay. */
	goPrestige(): void {
		const {prestige, hero} = this.state;
		if (!canPrestige(this.level, prestige)) return;
		this.lastFight = null;
		this.change({prestige: prestige + 1, xp: 0, fight: null, hero: hero && {...hero, floor: 1}});
		this.celebrate('prestige', prestigeName(prestige + 1, 1), 'A new beginning, and you are stronger for it');
	}

	/** The prize for a fight you won or lost together. */
	claimTeamFight(key: string, xp: number, loot: 'gear' | 'potion' | null): boolean {
		if (!this.claimBoss(key, xp)) return false;
		const {hero} = this.state;
		if (hero && loot) this.change({hero: takeTeamLoot(hero, loot === 'gear')});
		if (loot) this.reward(0, 'teamWins');
		return true;
	}

	/** The prize for reaching the weekly goal of your clan. */
	claimClanGoal(goal: string, xp: number): void {
		if (this.claimBoss(`${CLAN_REWARD}${goal}`, xp))
			this.celebrate('challenge', 'Weekly clan goal reached', `+${xp} XP for everyone`);
	}

	claimBoss(key: string, xp: number): boolean {
		const {bosses} = this.state;
		if (!this.isShown || bosses.includes(key)) return false;
		// A clan goal lasts all week, so it can't be pushed out by the fights since.
		const goals = bosses.filter((other) => other.startsWith(CLAN_REWARD)).slice(-KEPT_REWARDS);
		const fights = bosses.filter((other) => !other.startsWith(CLAN_REWARD)).slice(-KEPT_REWARDS);
		this.change({bosses: [...goals, ...fights, key]});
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
		this.change({energy: energy - 1, fight: startFight(hero, this.strength, randomSeed())});
	}

	act(action: Action): void {
		const {hero, fight} = this.state;
		if (!hero || !fight || !canAct(action, fight, hero)) return;
		const turn = playTurn(fight, action, hero, this.strength);
		const tired = turn.potionUsed ? {...hero, potions: hero.potions - 1} : hero;
		if (turn.outcome === 'going') {
			this.change({hero: tired, fight: turn.fight});
			return;
		}
		const won = turn.outcome === 'won';
		const loot = won ? lootFor(tired, fight) : null;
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
		const base = finished.reduce((sum, challenge) => sum + challenge.xp, xp);
		const earned = Math.round(base * (1 + this.bonus));
		const total = before.xp + earned;
		this.change({day, counts, xp: total});
		for (const challenge of finished)
			this.celebrate('challenge', challenge.label, `Challenge done: +${challenge.xp} XP`);
		if (earned > 0) for (const listener of this.earners) listener(earned);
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
