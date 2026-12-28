// SPDX-License-Identifier: AGPL-3.0-or-later

import {Bar} from '@app/features/mods/quest/Bar';
import Clan from '@app/features/mods/quest/Clan';
import {TRAIT_INFO} from '@app/features/mods/quest/EnemyTraits';
import {PrestigeBadge} from '@app/features/mods/quest/PrestigeBadge';
import {prestigeName} from '@app/features/mods/quest/PrestigeRules';
import Progress from '@app/features/mods/quest/Progress';
import styles from '@app/features/mods/quest/Quest.module.css';
import {HeroArt, MonsterArt} from '@app/features/mods/quest/QuestArt';
import {HERO_INFO, MAX_FOCUS} from '@app/features/mods/quest/QuestRules';
import TeamGame, {playerName} from '@app/features/mods/quest/TeamGame';
import {
	breakNeeded,
	canChoose,
	DIFFICULTIES,
	DIFFICULTY_INFO,
	type Difficulty,
	enemyName,
	type Fighter,
	MODE_INFO,
	maxHealthOf,
	TEAM_ACTIONS,
	TEAM_MODES,
	type TeamAction,
	type TeamEnemy,
	type TeamRun,
} from '@app/features/mods/quest/TeamRules';
import {useNow} from '@app/features/mods/quest/UseNow';
import SessionManager from '@app/features/platform/state/AuthSession';
import {Button} from '@app/features/ui/button/Button';
import {type SegmentedTab, SegmentedTabs} from '@app/features/ui/segmented_tabs/SegmentedTabs';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';

const DIFFICULTY_TABS: Array<SegmentedTab<Difficulty>> = DIFFICULTIES.map((id) => ({
	id,
	label: DIFFICULTY_INFO[id].name,
}));

function nameOf(userId: string): string {
	return userId === SessionManager.userId ? 'You' : playerName(userId);
}

function runTitle(run: TeamRun): string {
	return `${MODE_INFO[run.mode].name}, ${DIFFICULTY_INFO[run.difficulty].name.toLowerCase()}`;
}

const Players = observer(function Players() {
	const players = [...TeamGame.players.values()].sort((a, b) => b.strength - a.strength);
	if (players.length === 0) return null;
	return (
		<div className={styles.players} data-flx="mods.quest.team-card.players">
			<h4 className={styles.smallTitle} data-flx="mods.quest.team-card.players-title">
				Playing in this call
			</h4>
			{players.map(({id, level, prestige, kind, floor, clanId}) => {
				const isClanMate = clanId !== '' && clanId === Clan.mine?.id;
				const details = [
					prestigeName(prestige, level),
					HERO_INFO[kind].name,
					`floor ${floor}`,
					isClanMate && 'in your clan',
				];
				return (
					<div key={id} className={styles.player} data-flx="mods.quest.team-card.player">
						<PrestigeBadge level={level} prestige={prestige} data-flx="mods.quest.team-card.player-badge" />
						<strong data-flx="mods.quest.team-card.player-name">{playerName(id)}</strong>
						<span className={styles.muted} data-flx="mods.quest.team-card.player-details">
							{details.filter(Boolean).join(', ')}
						</span>
					</div>
				);
			})}
		</div>
	);
});

const Lobbies = observer(function Lobbies() {
	const {energy} = Progress.state;
	return TeamGame.openLobbies.map((run) => {
		const {most, energy: cost} = MODE_INFO[run.mode];
		const isFull = run.fighters.length >= most;
		return (
			<div key={run.id} className={styles.player} data-flx="mods.quest.team-card.lobby">
				<span className={styles.levelText} data-flx="mods.quest.team-card.lobby-text">
					<strong data-flx="mods.quest.team-card.lobby-title">{`${playerName(run.hostId)} is gathering a ${runTitle(run).toLowerCase()}`}</strong>
					<span className={styles.muted} data-flx="mods.quest.team-card.lobby-size">
						{`${run.fighters.length} of ${most} here`}
					</span>
				</span>
				<Button
					variant="primary"
					small
					disabled={isFull || energy < cost}
					onClick={() => TeamGame.join(run.id)}
					data-flx="mods.quest.team-card.button.join"
				>
					{isFull ? 'Full' : 'Join'}
				</Button>
			</div>
		);
	});
});

const Gathering = observer(function Gathering() {
	const [difficulty, setDifficulty] = useState<Difficulty>('normal');
	const {energy, hero} = Progress.state;
	if (!hero)
		return (
			<p data-flx="mods.quest.team-card.no-hero">Pick a hero in the Solo tab first. Then you can fight together.</p>
		);
	return (
		<>
			<Lobbies data-flx="mods.quest.team-card.lobbies" />
			<SegmentedTabs
				tabs={DIFFICULTY_TABS}
				selectedTab={difficulty}
				onTabChange={setDifficulty}
				ariaLabel="Difficulty"
				semantics="radio"
				data-flx="mods.quest.team-card.difficulty"
			/>
			<div className={styles.modes} data-flx="mods.quest.team-card.modes">
				{TEAM_MODES.map((mode) => {
					const {name, hint, least, most, xp, energy: cost} = MODE_INFO[mode];
					return (
						<div key={mode} className={styles.mode} data-flx="mods.quest.team-card.mode">
							<strong data-flx="mods.quest.team-card.mode-name">{name}</strong>
							<span className={styles.muted} data-flx="mods.quest.team-card.mode-hint">
								{`${hint} For ${least} to ${most} people. Winning is worth ${Math.round(xp * DIFFICULTY_INFO[difficulty].xp)} XP.`}
							</span>
							<Button
								variant="primary"
								small
								disabled={energy < cost}
								onClick={() => TeamGame.create(mode, difficulty)}
								data-flx="mods.quest.team-card.button.create"
							>
								{`Start a ${name.toLowerCase()} (${cost} energy)`}
							</Button>
						</div>
					);
				})}
			</div>
			<p className={styles.muted} data-flx="mods.quest.team-card.energy">
				{`You have ${energy} energy. Fighting beside someone from your clan is worth 25% more XP.`}
			</p>
			<Players data-flx="mods.quest.team-card.players-list" />
		</>
	);
});

const Lobby = observer(function Lobby({run}: {run: TeamRun}) {
	const {least, most} = MODE_INFO[run.mode];
	const missing = least - run.fighters.length;
	let status = `${run.fighters.length} of ${most} here. ${playerName(run.hostId)} starts the fight.`;
	if (TeamGame.isHost)
		status = `${run.fighters.length} of ${most} here. Others in the call can join from their Team tab.`;
	return (
		<>
			<div className={styles.team} data-flx="mods.quest.team-card.lobby-team">
				{run.fighters.map(({id, kind}) => (
					<div key={id} className={styles.fighter} data-flx="mods.quest.team-card.lobby-fighter">
						<HeroArt kind={kind} className={styles.smallArt} data-flx="mods.quest.team-card.lobby-art" />
						<strong data-flx="mods.quest.team-card.lobby-name">{nameOf(id)}</strong>
						<span className={styles.muted} data-flx="mods.quest.team-card.lobby-kind">
							{HERO_INFO[kind].name}
						</span>
					</div>
				))}
			</div>
			<p data-flx="mods.quest.team-card.lobby-status">{status}</p>
			<div className={styles.actions} data-flx="mods.quest.team-card.lobby-actions">
				{TeamGame.isHost ? (
					<Button
						variant="primary"
						small
						disabled={missing > 0}
						onClick={TeamGame.begin}
						data-flx="mods.quest.team-card.button.begin"
					>
						{missing > 0 ? `Waiting for ${missing} more` : 'Start the fight'}
					</Button>
				) : null}
				<Button variant="secondary" small onClick={TeamGame.leave} data-flx="mods.quest.team-card.button.leave-lobby">
					Leave
				</Button>
			</div>
		</>
	);
});

function warningFor(run: TeamRun, enemy: TeamEnemy): string {
	const name = enemyName(run);
	switch (enemy.intent) {
		case 'attack': {
			const isMe = enemy.targetId === SessionManager.userId;
			return isMe ? `${name} is coming for you. Guard!` : `${name} is about to attack ${playerName(enemy.targetId)}.`;
		}
		case 'sweep':
			return `${name} is about to hit everyone.`;
		case 'charge':
			return `${name} is charging! Hit it for ${breakNeeded(run)} together, or all guard.`;
		case 'guard':
			return `${name} is hiding behind its guard. Special moves get through.`;
	}
}

const ACTION_NAMES: Record<Exclude<TeamAction, 'special'>, string> = {strike: 'Strike', guard: 'Guard', help: 'Help'};

function FighterView({fighter, isTarget}: {fighter: Fighter; isTarget: boolean}) {
	const {id, kind, health, choice} = fighter;
	const max = maxHealthOf(fighter);
	const isDown = health === 0;
	let status = choice ? 'Ready' : 'Choosing…';
	if (isDown) status = 'Down';
	return (
		<div
			className={clsx(styles.fighter, isTarget && styles.target, isDown && styles.beaten)}
			data-flx="mods.quest.team-card.fighter"
		>
			<HeroArt kind={kind} className={styles.smallArt} data-flx="mods.quest.team-card.fighter-art" />
			<strong data-flx="mods.quest.team-card.fighter-name">{nameOf(id)}</strong>
			<Bar
				label={`Health of ${nameOf(id)}`}
				value={health}
				max={max}
				className={styles.health}
				data-flx="mods.quest.team-card.fighter-health"
			/>
			<span className={styles.muted} data-flx="mods.quest.team-card.fighter-status">
				{`${health} / ${max}, ${status}`}
			</span>
		</div>
	);
}

const Battle = observer(function Battle({run, enemy}: {run: TeamRun; enemy: TeamEnemy}) {
	const now = useNow(250);
	const me = run.fighters.find(({id}) => id === SessionManager.userId);
	const secondsLeft = Math.max(0, Math.ceil((TeamGame.deadline - now) / 1000));
	const labelOf = (action: TeamAction): string => {
		if (action !== 'special') return ACTION_NAMES[action];
		return me ? `${HERO_INFO[me.kind].special} (${me.focus}/${MAX_FOCUS})` : 'Special';
	};
	const fallen = me?.health === 0;
	return (
		<>
			<p className={styles.intent} data-flx="mods.quest.team-card.warning">
				{warningFor(run, enemy)}
			</p>
			<div className={styles.enemy} data-flx="mods.quest.team-card.enemy">
				<MonsterArt
					key={`${run.stage}:${run.round}`}
					look={enemy.look}
					isBoss={run.stage === MODE_INFO[run.mode].stages - 1}
					glow={enemy.trait === null ? undefined : TRAIT_INFO[enemy.trait].color}
					className={clsx(
						styles.art,
						run.mode === 'raid' && styles.raidArt,
						run.round > 0 && styles.shake,
						enemy.intent === 'charge' && styles.angry,
					)}
					data-flx="mods.quest.team-card.enemy-art"
				/>
				<Bar
					label={`Health of ${enemyName(run)}`}
					value={enemy.health}
					max={enemy.maxHealth}
					className={styles.enemyHealth}
					data-flx="mods.quest.team-card.enemy-health"
				/>
				<span className={styles.muted} data-flx="mods.quest.team-card.enemy-numbers">
					{`${enemy.health} / ${enemy.maxHealth}${enemy.helpers > 0 ? `, protected by helpers with ${enemy.helpers} health` : ''}`}
				</span>
			</div>
			<div className={styles.team} data-flx="mods.quest.team-card.team">
				{run.fighters.map((fighter) => (
					<FighterView
						key={fighter.id}
						fighter={fighter}
						isTarget={enemy.intent === 'attack' && enemy.targetId === fighter.id}
						data-flx="mods.quest.team-card.team-fighter"
					/>
				))}
			</div>
			<p className={styles.log} role="status" data-flx="mods.quest.team-card.log">
				{run.log}
			</p>
			<div className={styles.actions} data-flx="mods.quest.team-card.actions">
				{TEAM_ACTIONS.map((action) => (
					<Button
						key={action}
						variant={me?.choice === action ? 'primary' : 'secondary'}
						small
						aria-pressed={me?.choice === action}
						disabled={!me || !canChoose(action, me)}
						onClick={() => TeamGame.act(action)}
						data-flx="mods.quest.team-card.button.action"
					>
						{labelOf(action)}
					</Button>
				))}
				<Button variant="secondary" small onClick={TeamGame.leave} data-flx="mods.quest.team-card.button.leave-fight">
					Leave
				</Button>
			</div>
			<p className={styles.muted} data-flx="mods.quest.team-card.time">
				{fallen
					? 'You are down. Someone can get you back up with Help.'
					: `${secondsLeft}s left. Whoever has not chosen by then guards. Help heals everyone, or gets someone back up.`}
			</p>
		</>
	);
});

const Outcome = observer(function Outcome({run}: {run: TeamRun}) {
	const {prize} = TeamGame;
	const found = {gear: ' and a better piece of gear', potion: ' and a potion'};
	const mate = prize?.hasClanMate ? ' That includes the bonus for fighting with your clan.' : '';
	const bonus = Math.round(Progress.bonus * 100);
	const extra = bonus > 0 ? ` plus your ${bonus}% bonus` : '';
	const reward = prize ? `You get ${prize.xp} XP${extra}${prize.loot ? found[prize.loot] : ''}.${mate}` : '';
	return (
		<>
			<strong className={styles.outcome} data-flx="mods.quest.team-card.outcome">
				{run.phase === 'won' ? 'You won!' : 'Beaten this time'}
			</strong>
			<p data-flx="mods.quest.team-card.outcome-log">{run.log}</p>
			<p data-flx="mods.quest.team-card.outcome-prize">{reward}</p>
			<div className={styles.actions} data-flx="mods.quest.team-card.outcome-actions">
				<Button variant="primary" small onClick={TeamGame.leave} data-flx="mods.quest.team-card.button.done">
					Done
				</Button>
			</div>
		</>
	);
});

export const TeamCard = observer(function TeamCard() {
	const {run, isShared} = TeamGame;
	let title = 'Parties and raids';
	if (run)
		title =
			run.mode === 'party' && run.enemy
				? `${runTitle(run)}: room ${run.stage + 1} of ${MODE_INFO.party.stages}`
				: runTitle(run);
	return (
		<section className={styles.card} data-flx="mods.quest.team-card.card">
			<h3 className={styles.cardTitle} data-flx="mods.quest.team-card.title">
				{title}
			</h3>
			{!run && isShared ? <Gathering data-flx="mods.quest.team-card.gathering" /> : null}
			{!run && !isShared ? (
				<p data-flx="mods.quest.team-card.no-call">
					Join a call with friends who use this build, then fight together here. Calls over Fluxer Voice or a direct
					connection can't carry the game.
				</p>
			) : null}
			{run?.phase === 'lobby' ? <Lobby run={run} data-flx="mods.quest.team-card.lobby-view" /> : null}
			{run?.phase === 'fighting' && run.enemy ? (
				<Battle run={run} enemy={run.enemy} data-flx="mods.quest.team-card.battle" />
			) : null}
			{run?.phase === 'won' || run?.phase === 'lost' ? (
				<Outcome run={run} data-flx="mods.quest.team-card.outcome-view" />
			) : null}
		</section>
	);
});
