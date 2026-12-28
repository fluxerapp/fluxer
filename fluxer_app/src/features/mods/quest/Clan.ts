// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomSeed} from '@app/features/mods/garden/GardenGenes';
import {CallLink} from '@app/features/mods/quest/CallLink';
import {
	type ClanBadge,
	type ClanState,
	clanLevel,
	clanSummary,
	cleanName,
	cleanTag,
	earn,
	isActive,
	mergeClan,
	newMember,
	parseBadge,
	parseClan,
	readInvite,
	toWire,
	WEEKLY_GOAL_XP,
	weeklyGoal,
	weekOf,
} from '@app/features/mods/quest/ClanRules';
import Progress from '@app/features/mods/quest/Progress';
import SessionManager from '@app/features/platform/state/AuthSession';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import Relationships from '@app/features/relationship/state/Relationships';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable, observableRef, reaction, runInAction} from 'mobx';

const CLANS_KEY = 'fluxer:mods:clans';
const TOPIC = 'fluxer.mods.clan.v1';
const SHARE_DELAY_MS = 1500;
const MOST_INVITES = 5;
const logger = new Logger('Clan');

export interface ClanInvite {
	badge: ClanBadge;
	fromId: string;
}

type SavedClans = Readonly<Record<string, ClanState>>;

function readSaved(): SavedClans {
	try {
		const saved: unknown = JSON.parse(AppStorage.getItem(CLANS_KEY) ?? 'null');
		if (!isRecord(saved)) return {};
		const clans = Object.entries(saved).map(([userId, value]) => [userId, parseClan(value, Date.now())] as const);
		return Object.fromEntries(clans.filter((entry): entry is [string, ClanState] => entry[1] !== null));
	} catch (error) {
		logger.debug('Failed to read your clan', error);
		return {};
	}
}

/**
 * Your clan. There is no server for it: every member keeps a copy, and copies are brought together whenever members
 * are in the same call.
 */
class Clan {
	invites: ReadonlyArray<ClanInvite> = [];
	private saved = readSaved();
	private readonly link: CallLink;
	private shareTimer: ReturnType<typeof setTimeout> | null = null;

	constructor() {
		makeAutoObservable<this, 'saved' | 'link' | 'shareTimer'>(
			this,
			{saved: observableRef, invites: observableRef, link: false, shareTimer: false},
			{autoBind: true},
		);
		this.link = new CallLink(TOPIC, {onOpen: this.scheduleShare, onClose: this.close, onMessage: this.receive});
		AppStorage.subscribe(
			(event) => {
				if (event.key === null || event.key === CLANS_KEY) this.reload();
			},
			{source: 'external'},
		);
		Progress.onEarned(this.contribute);
		reaction(() => (this.mine ? clanLevel(this.mine).bonus : 0), Progress.setClanBonus, {fireImmediately: true});
	}

	get mine(): ClanState | null {
		const {userId} = SessionManager;
		const clan = userId === null ? undefined : this.saved[userId];
		const me = clan?.members.get(userId ?? '');
		return clan && me && isActive(me) ? clan : null;
	}

	start(): () => void {
		return this.link.start();
	}

	found(name: string, tag: string, color: number): boolean {
		const {userId} = SessionManager;
		const id = `${Date.now().toString(36)}${randomSeed().toString(36)}`;
		const badge = parseBadge({id, name: cleanName(name), tag: cleanTag(tag), color, founderId: userId});
		if (!badge || this.mine) return false;
		this.join(badge);
		return true;
	}

	join(badge: ClanBadge): void {
		const {userId} = SessionManager;
		if (userId === null || this.mine) return;
		const now = Date.now();
		const known = this.saved[userId];
		const members = new Map(known?.id === badge.id ? known.members : []);
		const me = members.get(userId);
		// Coming back has to count as later than leaving, even if the clock was set back since.
		const joinedAt = Math.max(now, (me?.leftAt ?? 0) + 1);
		members.set(userId, {...(me ?? newMember(now)), joinedAt});
		this.keep({...badge, members});
		this.invites = [];
		this.scheduleShare();
	}

	leave(): void {
		const clan = this.mine;
		const {userId} = SessionManager;
		const me = clan?.members.get(userId ?? '');
		if (!clan || !me || userId === null) return;
		const left = {...me, leftAt: Math.max(Date.now(), me.joinedAt)};
		const next = {...clan, members: new Map(clan.members).set(userId, left)};
		this.keep(next);
		this.link.send({t: 'clan', clan: toWire(next)});
	}

	/** Asks everyone in the call who plays, and has no clan yet, to join yours. */
	inviteCall(): void {
		const clan = this.mine;
		if (!clan) return;
		const {id, name, tag, color, founderId} = clan;
		this.link.send({t: 'invite', badge: {id, name, tag, color, founderId}});
	}

	/** An invite can also come as a message, from someone in any chat. */
	noticeMessage(content: string, authorId: string): void {
		if (this.mine || !Progress.isShown || authorId === SessionManager.userId) return;
		const badge = readInvite(content);
		if (badge && !Relationships.isBlocked(authorId)) this.addInvite(badge, authorId);
	}

	dismissInvite(clanId: string): void {
		this.invites = this.invites.filter(({badge}) => badge.id !== clanId);
	}

	private addInvite(badge: ClanBadge, fromId: string): void {
		const others = this.invites.filter((invite) => invite.fromId !== fromId && invite.badge.id !== badge.id);
		this.invites = [...others, {badge, fromId}].slice(-MOST_INVITES);
	}

	private contribute(xp: number): void {
		this.reload();
		const clan = this.mine;
		const {userId} = SessionManager;
		const me = clan?.members.get(userId ?? '');
		if (!clan || !me || userId === null) return;
		this.keep({...clan, members: new Map(clan.members).set(userId, earn(me, xp, Date.now()))});
		this.scheduleShare();
		this.checkGoal();
	}

	private checkGoal(): void {
		const clan = this.mine;
		if (!clan) return;
		const now = Date.now();
		const {gained, goal} = weeklyGoal(clan, now);
		if (gained >= goal) Progress.claimClanGoal(`${clan.id}:${weekOf(now)}`, WEEKLY_GOAL_XP);
	}

	private close(): void {
		if (this.shareTimer !== null) clearTimeout(this.shareTimer);
		this.shareTimer = null;
	}

	/** Waits a moment, so that a lot happening at once is one message, and not everyone answers at the same time. */
	private scheduleShare(): void {
		if (!this.link.isOpen) return;
		this.shareTimer ??= setTimeout(
			() => {
				this.shareTimer = null;
				if (this.mine) this.link.send({t: 'clan', clan: toWire(this.mine)});
			},
			SHARE_DELAY_MS * (0.5 + Math.random()),
		);
	}

	private receive(message: unknown, senderId: string): void {
		if (!isRecord(message) || senderId === SessionManager.userId) return;
		runInAction(() => {
			if (message.t === 'invite') {
				const badge = parseBadge(message.badge);
				if (!badge || this.mine || !Progress.isShown || Relationships.isBlocked(senderId)) return;
				this.addInvite(badge, senderId);
				return;
			}
			const theirs = message.t === 'clan' ? parseClan(message.clan, Date.now()) : null;
			if (theirs) this.mergeWith(theirs);
		});
	}

	private mergeWith(theirs: ClanState): void {
		const clan = this.mine;
		if (!clan || clan.id !== theirs.id) return;
		const merged = mergeClan(clan, theirs);
		const summary = clanSummary(merged);
		if (summary !== clanSummary(clan)) this.keep(merged);
		if (summary !== clanSummary(theirs)) this.scheduleShare();
		this.checkGoal();
	}

	private reload(): void {
		runInAction(() => {
			this.saved = readSaved();
		});
	}

	private keep(clan: ClanState): void {
		const {userId} = SessionManager;
		if (userId === null) return;
		this.saved = {...this.saved, [userId]: clan};
		try {
			const wire = Object.entries(this.saved).map(([id, saved]) => [id, toWire(saved)]);
			AppStorage.setItem(CLANS_KEY, JSON.stringify(Object.fromEntries(wire)));
		} catch (error) {
			logger.warn('Failed to save your clan', error);
		}
	}
}

export default new Clan();
