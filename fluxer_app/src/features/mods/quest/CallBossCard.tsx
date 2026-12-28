// SPDX-License-Identifier: AGPL-3.0-or-later

import {formatElapsed} from '@app/features/mods/extras/ExtraRules';
import {Bar} from '@app/features/mods/quest/Bar';
import {BOSS_XP} from '@app/features/mods/quest/BossRules';
import CallBossFight from '@app/features/mods/quest/CallBossFight';
import styles from '@app/features/mods/quest/Quest.module.css';
import {MonsterArt} from '@app/features/mods/quest/QuestArt';
import {bossName} from '@app/features/mods/quest/QuestRules';
import {playerName} from '@app/features/mods/quest/TeamGame';
import {useNow} from '@app/features/mods/quest/UseNow';
import SessionManager from '@app/features/platform/state/AuthSession';
import {Button} from '@app/features/ui/button/Button';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useEffect, useState} from 'react';

const TOP_FIGHTERS = 5;

function fighterName(userId: string): string {
	return userId === SessionManager.userId ? 'You' : playerName(userId);
}

export const CallBossCard = observer(function CallBossCard() {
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
		<section className={styles.card} data-flx="mods.quest.call-boss-card">
			<h3 className={styles.cardTitle} data-flx="mods.quest.call-boss-card.title">
				Call boss: {name}
			</h3>
			<div className={styles.camp} data-flx="mods.quest.call-boss-card.stage">
				<MonsterArt
					key={lastHit.count}
					look={boss.look}
					isBoss
					className={clsx(styles.art, lastHit.count > 0 && styles.shake, isBeaten && styles.beaten)}
					data-flx="mods.quest.call-boss-card.art"
				/>
				<div className={styles.levelText} data-flx="mods.quest.call-boss-card.numbers">
					<Bar
						label={`Health of ${name}`}
						value={healthLeft}
						max={boss.maxHealth}
						className={styles.enemyHealth}
						data-flx="mods.quest.call-boss-card.health"
					/>
					<span className={styles.muted} data-flx="mods.quest.call-boss-card.health-numbers">
						{`${healthLeft} / ${boss.maxHealth}${lastDamage}`}
					</span>
					<ol className={styles.gear} data-flx="mods.quest.call-boss-card.fighters">
						{fighters.map(([userId, dealt]) => (
							<li key={userId} data-flx="mods.quest.call-boss-card.fighter">
								{fighterName(userId)}: {dealt}
							</li>
						))}
					</ol>
				</div>
			</div>
			<p data-flx="mods.quest.call-boss-card.status">{status}</p>
			<div className={styles.actions} data-flx="mods.quest.call-boss-card.actions">
				<Button
					variant="primary"
					small
					disabled={isBeaten || now < nextHitAt}
					onClick={hit}
					data-flx="mods.quest.call-boss-card.button.hit"
				>
					Hit
				</Button>
			</div>
		</section>
	);
});
