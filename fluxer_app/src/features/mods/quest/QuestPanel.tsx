// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import * as MessageCommands from '@app/features/messaging/commands/MessageCommands';
import {formatElapsed} from '@app/features/mods/extras/ExtraRules';
import {Bar} from '@app/features/mods/quest/Bar';
import {BOSS_XP} from '@app/features/mods/quest/BossRules';
import CallBossFight from '@app/features/mods/quest/CallBossFight';
import {levelProgress, rankOf} from '@app/features/mods/quest/LevelRules';
import Progress from '@app/features/mods/quest/Progress';
import {MAX_ENERGY} from '@app/features/mods/quest/ProgressState';
import styles from '@app/features/mods/quest/Quest.module.css';
import {HeroArt, MonsterArt} from '@app/features/mods/quest/QuestArt';
import {
	type Action,
	bossName,
	canAct,
	type Fight,
	GEAR_SLOTS,
	gearEffect,
	gearName,
	HERO_INFO,
	HERO_KINDS,
	type Hero,
	heroStats,
	INTENT_INFO,
	MAX_FOCUS,
	monsterOn,
} from '@app/features/mods/quest/QuestRules';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import SessionManager from '@app/features/platform/state/AuthSession';
import {Button} from '@app/features/ui/button/Button';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import * as SnowflakeUtils from '@fluxer/snowflake/src/SnowflakeUtils';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useEffect, useState} from 'react';

const TOP_FIGHTERS = 5;

function useNow(everyMs: number): number {
	const [now, setNow] = useState(Date.now);
	useEffect(() => {
		const timer = setInterval(() => setNow(Date.now()), everyMs);
		return () => clearInterval(timer);
	}, [everyMs]);
	return now;
}

const LevelHeader = observer(function LevelHeader() {
	const {level, gained, needed} = levelProgress(Progress.state.xp);
	return (
		<div className={styles.header} data-flx="mods.quest.quest-panel.level-header">
			<span className={clsx(styles.levelBadge, styles.bigBadge)} data-flx="mods.quest.quest-panel.level-badge">
				{level}
			</span>
			<div className={styles.levelText} data-flx="mods.quest.quest-panel.level-text">
				<div className={styles.levelNames} data-flx="mods.quest.quest-panel.level-names">
					<strong data-flx="mods.quest.quest-panel.rank">{rankOf(level)}</strong>
					<span className={styles.muted} data-flx="mods.quest.quest-panel.xp">
						{gained} / {needed} XP to level {level + 1}
					</span>
				</div>
				<Bar label={`Level ${level}`} value={gained} max={needed} data-flx="mods.quest.quest-panel.level-bar" />
			</div>
		</div>
	);
});

const Challenges = observer(function Challenges() {
	const now = useNow(30_000);
	return (
		<section className={styles.card} data-flx="mods.quest.quest-panel.challenges">
			<h3 className={styles.cardTitle} data-flx="mods.quest.quest-panel.challenges-title">
				Today's challenges
			</h3>
			{Progress.challenges(now).map(({deed, label, goal, count, isDone, xp}) => (
				<div
					key={deed}
					className={clsx(styles.challenge, isDone && styles.done)}
					data-flx="mods.quest.quest-panel.challenge"
				>
					<div className={styles.levelNames} data-flx="mods.quest.quest-panel.challenge-names">
						<span data-flx="mods.quest.quest-panel.challenge-label">{label}</span>
						<span className={styles.muted} data-flx="mods.quest.quest-panel.challenge-count">
							{isDone ? `Done, +${xp} XP` : `${count} / ${goal}`}
						</span>
					</div>
					<Bar label={label} value={count} max={goal} data-flx="mods.quest.quest-panel.challenge-bar" />
				</div>
			))}
		</section>
	);
});

function HeroPicker({current}: {current: Hero | null}) {
	return (
		<div className={styles.heroes} data-flx="mods.quest.quest-panel.hero-picker">
			{HERO_KINDS.map((kind) => (
				<button
					key={kind}
					type="button"
					className={clsx(styles.heroChoice, current?.kind === kind && styles.chosen)}
					aria-pressed={current?.kind === kind}
					onClick={() => Progress.chooseHero(kind)}
					data-flx="mods.quest.quest-panel.hero-picker.button"
				>
					<HeroArt kind={kind} className={styles.smallArt} data-flx="mods.quest.quest-panel.hero-picker.art" />
					<strong data-flx="mods.quest.quest-panel.hero-picker.name">{HERO_INFO[kind].name}</strong>
					<span className={styles.muted} data-flx="mods.quest.quest-panel.hero-picker.hint">
						{HERO_INFO[kind].hint}
					</span>
				</button>
			))}
		</div>
	);
}

function actionLabel(action: Action, hero: Hero, fight: Fight): string {
	switch (action) {
		case 'strike':
			return 'Strike';
		case 'guard':
			return 'Guard';
		case 'special':
			return `${HERO_INFO[hero.kind].special} (${fight.focus}/${MAX_FOCUS})`;
		case 'potion':
			return `Potion (${hero.potions})`;
	}
}

const Arena = observer(function Arena({hero, fight}: {hero: Hero; fight: Fight}) {
	const monster = monsterOn(fight.floor);
	const {maxHealth} = heroStats(hero, Progress.level);
	const actions: ReadonlyArray<Action> = ['strike', 'guard', 'special', 'potion'];
	return (
		<>
			<p className={styles.intent} data-flx="mods.quest.quest-panel.arena.intent">
				{monster.name} {INTENT_INFO[fight.intent]}.
			</p>
			<div className={styles.arena} data-flx="mods.quest.quest-panel.arena.stage">
				<div className={styles.side} data-flx="mods.quest.quest-panel.arena.hero">
					<HeroArt kind={hero.kind} className={styles.art} data-flx="mods.quest.quest-panel.arena.hero-art" />
					<Bar
						label="Your health"
						value={fight.heroHealth}
						max={maxHealth}
						className={styles.health}
						data-flx="mods.quest.quest-panel.arena.hero-health"
					/>
					<span className={styles.muted} data-flx="mods.quest.quest-panel.arena.hero-numbers">
						You: {fight.heroHealth} / {maxHealth}
					</span>
				</div>
				<div className={styles.side} data-flx="mods.quest.quest-panel.arena.monster">
					<MonsterArt
						key={fight.turn}
						look={monster.look}
						isBoss={monster.isBoss}
						className={clsx(styles.art, fight.turn > 0 && styles.shake, fight.intent === 'heavy' && styles.angry)}
						data-flx="mods.quest.quest-panel.arena.monster-art"
					/>
					<Bar
						label={`Health of ${monster.name}`}
						value={fight.monsterHealth}
						max={monster.maxHealth}
						className={styles.enemyHealth}
						data-flx="mods.quest.quest-panel.arena.monster-health"
					/>
					<span className={styles.muted} data-flx="mods.quest.quest-panel.arena.monster-numbers">
						{fight.monsterHealth} / {monster.maxHealth}
					</span>
				</div>
			</div>
			<p className={styles.log} role="status" data-flx="mods.quest.quest-panel.arena.log">
				{fight.log}
			</p>
			<div className={styles.actions} data-flx="mods.quest.quest-panel.arena.actions">
				{actions.map((action) => (
					<Button
						key={action}
						variant={action === 'strike' ? 'primary' : 'secondary'}
						small
						disabled={!canAct(action, fight, hero)}
						onClick={() => Progress.act(action)}
						data-flx="mods.quest.quest-panel.arena.button.action"
					>
						{actionLabel(action, hero, fight)}
					</Button>
				))}
			</div>
		</>
	);
});

async function shareProgress(channelId: string, hero: Hero): Promise<void> {
	const {level} = Progress;
	const kind = HERO_INFO[hero.kind].name.toLowerCase();
	const content = `⚔️ I'm level ${level} (${rankOf(level)}) and my ${kind} made it to floor ${hero.floor}.`;
	try {
		await MessageCommands.send(channelId, {content, nonce: SnowflakeUtils.fromTimestamp(Date.now())});
	} catch {
		ToastCommands.error("Fluxer couldn't send your progress. Try again.");
	}
}

const ShareButton = observer(function ShareButton({hero}: {hero: Hero}) {
	const channelId = SelectedChannel.currentChannelId;
	const channel = channelId ? Channels.getChannel(channelId) : undefined;
	const [sharedIn, setSharedIn] = useState<string | null>(null);
	if (!channel) return null;
	const place = channel.name ? `#${channel.name}` : 'this chat';
	const isShared = sharedIn === `${channel.id}:${hero.floor}`;
	return (
		<Button
			variant="secondary"
			small
			disabled={isShared}
			onClick={() => {
				setSharedIn(`${channel.id}:${hero.floor}`);
				void shareProgress(channel.id, hero);
			}}
			data-flx="mods.quest.quest-panel.button.share"
		>
			{isShared ? 'Shared' : `Share in ${place}`}
		</Button>
	);
});

const Camp = observer(function Camp({hero}: {hero: Hero}) {
	const {energy} = Progress.state;
	const {lastFight} = Progress;
	const [isChoosing, setIsChoosing] = useState(false);
	const next = monsterOn(hero.floor);
	let news = `Floor ${hero.floor}: ${next.name}${next.isBoss ? ', a boss,' : ''} is waiting.`;
	if (lastFight?.won) {
		const {loot} = lastFight;
		const found = loot?.slot ? `a ${gearName(loot.slot, loot.tier).toLowerCase()}` : 'a potion';
		news = `You won, found ${found} and earned ${loot?.xp ?? 0} XP. Next, floor ${hero.floor}: ${next.name}.`;
	} else if (lastFight) {
		news = `${next.name} beat you this time. Guard when it winds up a heavy blow, or level up and come back.`;
	}
	return (
		<>
			<div className={styles.camp} data-flx="mods.quest.quest-panel.camp">
				<HeroArt kind={hero.kind} className={styles.art} data-flx="mods.quest.quest-panel.camp.art" />
				<ul className={styles.gear} data-flx="mods.quest.quest-panel.camp.gear">
					{GEAR_SLOTS.map((slot) => (
						<li key={slot} data-flx="mods.quest.quest-panel.camp.gear-item">
							<span data-flx="mods.quest.quest-panel.camp.gear-name">{`${gearName(slot, hero.gear[slot])} `}</span>
							<span className={styles.muted} data-flx="mods.quest.quest-panel.camp.gear-effect">
								{gearEffect(slot)}
							</span>
						</li>
					))}
					<li data-flx="mods.quest.quest-panel.camp.potions">Potions: {hero.potions}</li>
				</ul>
			</div>
			<p className={styles.log} role="status" data-flx="mods.quest.quest-panel.camp.news">
				{news}
			</p>
			<div className={styles.actions} data-flx="mods.quest.quest-panel.camp.actions">
				<Button
					variant="primary"
					small
					disabled={energy < 1}
					onClick={Progress.startFight}
					data-flx="mods.quest.quest-panel.camp.button.fight"
				>
					Fight
				</Button>
				<Button
					variant="secondary"
					small
					aria-expanded={isChoosing}
					onClick={() => setIsChoosing(!isChoosing)}
					data-flx="mods.quest.quest-panel.camp.button.change-hero"
				>
					{isChoosing ? 'Keep this hero' : 'Change hero'}
				</Button>
				<ShareButton hero={hero} data-flx="mods.quest.quest-panel.camp.share-button" />
			</div>
			<p className={styles.muted} data-flx="mods.quest.quest-panel.camp.energy">
				Energy: {energy} / {MAX_ENERGY}. A fight uses 1. Chatting and time in calls bring it back.
			</p>
			{isChoosing ? <HeroPicker current={hero} data-flx="mods.quest.quest-panel.camp.hero-picker" /> : null}
		</>
	);
});

const Quest = observer(function Quest() {
	const {hero, fight} = Progress.state;
	return (
		<section className={styles.card} data-flx="mods.quest.quest-panel.quest">
			<h3 className={styles.cardTitle} data-flx="mods.quest.quest-panel.quest-title">
				{fight ? `Quest, floor ${fight.floor}` : 'Quest'}
			</h3>
			{hero === null ? (
				<>
					<p data-flx="mods.quest.quest-panel.quest-intro">Pick a hero. You can change your mind later.</p>
					<HeroPicker current={null} data-flx="mods.quest.quest-panel.quest-hero-picker" />
				</>
			) : null}
			{hero && fight ? <Arena hero={hero} fight={fight} data-flx="mods.quest.quest-panel.quest-arena" /> : null}
			{hero && !fight ? <Camp hero={hero} data-flx="mods.quest.quest-panel.quest-camp" /> : null}
		</section>
	);
});

const CallBossCard = observer(function CallBossCard() {
	const now = useNow(250);
	const [lastHit, setLastHit] = useState({count: 0, dealt: 0});
	useEffect(() => CallBossFight.refresh(), [now]);
	const {boss, damage, healthLeft, isShared, nextHitAt} = CallBossFight;
	if (!boss) return null;
	const name = bossName(boss.look);
	const isBeaten = healthLeft === 0;
	const fighters = [...damage].sort(([, a], [, b]) => b - a).slice(0, TOP_FIGHTERS);
	const hit = () => {
		const dealt = CallBossFight.hit();
		if (dealt > 0) setLastHit({count: lastHit.count + 1, dealt});
	};
	const lastDamage = lastHit.dealt > 0 ? `, you hit for ${lastHit.dealt}` : '';
	let status = isShared
		? `Everyone in the call fights ${name} together. Winning is worth ${BOSS_XP} XP each.`
		: `This call can't share the fight, so ${name} is all yours. Winning is worth ${BOSS_XP} XP.`;
	if (isBeaten) status = `${name} is beaten! The next boss shows up in ${formatElapsed(boss.endsAt - now)}.`;
	return (
		<section className={styles.card} data-flx="mods.quest.quest-panel.call-boss">
			<h3 className={styles.cardTitle} data-flx="mods.quest.quest-panel.call-boss.title">
				Call boss: {name}
			</h3>
			<div className={styles.camp} data-flx="mods.quest.quest-panel.call-boss.stage">
				<MonsterArt
					key={lastHit.count}
					look={boss.look}
					isBoss
					className={clsx(styles.art, lastHit.count > 0 && styles.shake, isBeaten && styles.beaten)}
					data-flx="mods.quest.quest-panel.call-boss.art"
				/>
				<div className={styles.levelText} data-flx="mods.quest.quest-panel.call-boss.numbers">
					<Bar
						label={`Health of ${name}`}
						value={healthLeft}
						max={boss.maxHealth}
						className={styles.enemyHealth}
						data-flx="mods.quest.quest-panel.call-boss.health"
					/>
					<span className={styles.muted} data-flx="mods.quest.quest-panel.call-boss.health-numbers">
						{`${healthLeft} / ${boss.maxHealth}${lastDamage}`}
					</span>
					<ol className={styles.gear} data-flx="mods.quest.quest-panel.call-boss.fighters">
						{fighters.map(([userId, dealt]) => (
							<li key={userId} data-flx="mods.quest.quest-panel.call-boss.fighter">
								{fighterName(userId)}: {dealt}
							</li>
						))}
					</ol>
				</div>
			</div>
			<p data-flx="mods.quest.quest-panel.call-boss.status">{status}</p>
			<div className={styles.actions} data-flx="mods.quest.quest-panel.call-boss.actions">
				<Button
					variant="primary"
					small
					disabled={isBeaten || now < nextHitAt}
					onClick={hit}
					data-flx="mods.quest.quest-panel.call-boss.button.hit"
				>
					Hit
				</Button>
			</div>
		</section>
	);
});

function fighterName(userId: string): string {
	if (userId === SessionManager.userId) return 'You';
	const user = Users.getUser(userId);
	return user ? NicknameUtils.getNickname(user) : 'Someone';
}

export const QuestPanel = observer(function QuestPanel() {
	return (
		<div className={styles.panel} data-flx="mods.quest.quest-panel.panel">
			<LevelHeader data-flx="mods.quest.quest-panel.header" />
			<CallBossCard data-flx="mods.quest.quest-panel.call-boss-card" />
			<Quest data-flx="mods.quest.quest-panel.quest-card" />
			<Challenges data-flx="mods.quest.quest-panel.challenges-card" />
			<p className={styles.muted} data-flx="mods.quest.quest-panel.note">
				You earn XP for messages (at most one every 20 seconds counts), minutes in a call with someone, fights and
				challenges. Your progress is kept on this device.
			</p>
		</div>
	);
});
