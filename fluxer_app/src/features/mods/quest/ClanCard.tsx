// SPDX-License-Identifier: AGPL-3.0-or-later

import i18n from '@app/app/I18n';
import {Bar} from '@app/features/mods/quest/Bar';
import Clan from '@app/features/mods/quest/Clan';
import {
	activeMembers,
	CLAN_COLORS,
	type ClanBadge,
	type ClanState,
	clanLevel,
	cleanName,
	cleanTag,
	MAX_CLAN_NAME,
	MAX_CLAN_TAG,
	readInvite,
	toInvite,
	WEEKLY_GOAL_XP,
	weeklyGoal,
} from '@app/features/mods/quest/ClanRules';
import styles from '@app/features/mods/quest/Quest.module.css';
import {shareInChat, useShareChannel} from '@app/features/mods/quest/ShareInChat';
import TeamGame, {playerName} from '@app/features/mods/quest/TeamGame';
import SessionManager from '@app/features/platform/state/AuthSession';
import {Button} from '@app/features/ui/button/Button';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import {Input} from '@app/features/ui/components/form/FormInput';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

function ClanBanner({badge}: {badge: ClanBadge}) {
	return (
		<span
			className={styles.clanTag}
			style={{backgroundColor: CLAN_COLORS[badge.color]}}
			data-flx="mods.quest.clan-card.banner"
		>
			{badge.tag}
		</span>
	);
}

const Invites = observer(function Invites() {
	return Clan.invites.map(({badge, fromId}) => (
		<div key={badge.id} className={styles.player} data-flx="mods.quest.clan-card.invite">
			<ClanBanner badge={badge} data-flx="mods.quest.clan-card.invite-banner" />
			<span className={styles.levelText} data-flx="mods.quest.clan-card.invite-text">
				{`${playerName(fromId)} invites you to ${badge.name}`}
			</span>
			<Button variant="primary" small onClick={() => Clan.join(badge)} data-flx="mods.quest.clan-card.button.accept">
				Join
			</Button>
			<Button
				variant="secondary"
				small
				onClick={() => Clan.dismissInvite(badge.id)}
				data-flx="mods.quest.clan-card.button.dismiss"
			>
				No thanks
			</Button>
		</div>
	));
});

function FoundClan() {
	const [name, setName] = useState('');
	const [tag, setTag] = useState('');
	const [color, setColor] = useState(5);
	const found = (event: React.FormEvent) => {
		event.preventDefault();
		Clan.found(name, tag, color);
	};
	return (
		<form className={styles.form} onSubmit={found} data-flx="mods.quest.clan-card.form.found">
			<h4 className={styles.smallTitle} data-flx="mods.quest.clan-card.found-title">
				Start a clan
			</h4>
			<Input
				label="Name"
				placeholder="The Night Shift"
				value={name}
				maxLength={MAX_CLAN_NAME}
				onChange={(event) => setName(event.target.value)}
				data-flx="mods.quest.clan-card.input.name"
			/>
			<Input
				label={`Tag, up to ${MAX_CLAN_TAG} letters or numbers`}
				placeholder="NITE"
				value={tag}
				maxLength={MAX_CLAN_TAG}
				onChange={(event) => setTag(cleanTag(event.target.value))}
				data-flx="mods.quest.clan-card.input.tag"
			/>
			<div className={styles.colors} role="radiogroup" aria-label="Clan color" data-flx="mods.quest.clan-card.colors">
				{CLAN_COLORS.map((value, index) => (
					<label key={value} className={styles.color} data-flx="mods.quest.clan-card.color">
						<input
							type="radio"
							name="clan-color"
							aria-label={`Color ${index + 1}`}
							checked={color === index}
							onChange={() => setColor(index)}
							style={{accentColor: value, backgroundColor: value}}
							data-flx="mods.quest.clan-card.input.color"
						/>
					</label>
				))}
			</div>
			<div className={styles.actions} data-flx="mods.quest.clan-card.found-actions">
				<Button
					type="submit"
					variant="primary"
					small
					disabled={cleanName(name) === '' || cleanTag(tag) === ''}
					data-flx="mods.quest.clan-card.button.found"
				>
					Start clan
				</Button>
			</div>
		</form>
	);
}

function JoinClan() {
	const [text, setText] = useState('');
	const badge = readInvite(text);
	const isWrong = text.trim() !== '' && badge === null;
	return (
		<div className={styles.form} data-flx="mods.quest.clan-card.join">
			<h4 className={styles.smallTitle} data-flx="mods.quest.clan-card.join-title">
				Join a clan
			</h4>
			<Input
				label="Paste an invite"
				value={text}
				error={isWrong ? "That isn't a whole clan invite. Copy all of it and try again." : undefined}
				onChange={(event) => setText(event.target.value)}
				data-flx="mods.quest.clan-card.input.invite"
			/>
			<div className={styles.actions} data-flx="mods.quest.clan-card.join-actions">
				<Button
					variant="primary"
					small
					disabled={badge === null}
					onClick={() => badge && Clan.join(badge)}
					data-flx="mods.quest.clan-card.button.join"
				>
					{badge ? `Join ${badge.name}` : 'Join'}
				</Button>
			</div>
		</div>
	);
}

const InviteButtons = observer(function InviteButtons({clan}: {clan: ClanState}) {
	const channel = useShareChannel();
	const [done, setDone] = useState<'call' | 'chat' | null>(null);
	const invite = toInvite(clan);
	return (
		<div className={styles.actions} data-flx="mods.quest.clan-card.invite-buttons">
			{TeamGame.isShared ? (
				<Button
					variant="primary"
					small
					onClick={() => {
						Clan.inviteCall();
						setDone('call');
					}}
					data-flx="mods.quest.clan-card.button.invite-call"
				>
					{done === 'call' ? 'Invited the call' : 'Invite this call'}
				</Button>
			) : null}
			{channel ? (
				<Button
					variant="secondary"
					small
					disabled={done === 'chat'}
					onClick={() => {
						setDone('chat');
						void shareInChat(channel.id, `🛡️ Join my clan [${clan.tag}] ${clan.name}: \`${invite}\``);
					}}
					data-flx="mods.quest.clan-card.button.invite-chat"
				>
					{done === 'chat' ? 'Shared' : `Share invite in ${channel.place}`}
				</Button>
			) : null}
			<Button
				variant="secondary"
				small
				onClick={() => void TextCopyCommands.copy(i18n, invite)}
				data-flx="mods.quest.clan-card.button.copy-invite"
			>
				Copy invite
			</Button>
		</div>
	);
});

const MyClan = observer(function MyClan({clan}: {clan: ClanState}) {
	const [isLeaving, setIsLeaving] = useState(false);
	const {level, gained, needed, bonus} = clanLevel(clan);
	const week = weeklyGoal(clan, Date.now());
	const members = activeMembers(clan);
	const isReached = week.gained >= week.goal;
	return (
		<>
			<div className={styles.header} data-flx="mods.quest.clan-card.header">
				<ClanBanner badge={clan} data-flx="mods.quest.clan-card.my-banner" />
				<div className={styles.levelText} data-flx="mods.quest.clan-card.level">
					<div className={styles.levelNames} data-flx="mods.quest.clan-card.level-names">
						<strong data-flx="mods.quest.clan-card.name">{clan.name}</strong>
						<span className={styles.muted} data-flx="mods.quest.clan-card.level-numbers">
							{`Clan level ${level}, ${gained} / ${needed} XP`}
						</span>
					</div>
					<Bar label={`Clan level ${level}`} value={gained} max={needed} data-flx="mods.quest.clan-card.level-bar" />
					<span className={styles.muted} data-flx="mods.quest.clan-card.bonus">
						{`Everyone in the clan earns ${Math.round(bonus * 100)}% more XP`}
					</span>
				</div>
			</div>
			<div className={clsx(styles.challenge, isReached && styles.done)} data-flx="mods.quest.clan-card.week">
				<div className={styles.levelNames} data-flx="mods.quest.clan-card.week-names">
					<span data-flx="mods.quest.clan-card.week-label">This week together</span>
					<span className={styles.muted} data-flx="mods.quest.clan-card.week-numbers">
						{isReached ? `Reached, +${WEEKLY_GOAL_XP} XP each` : `${week.gained} / ${week.goal} XP`}
					</span>
				</div>
				<Bar
					label="Weekly clan goal"
					value={Math.min(week.gained, week.goal)}
					max={week.goal}
					data-flx="mods.quest.clan-card.week-bar"
				/>
			</div>
			<ol className={styles.members} data-flx="mods.quest.clan-card.members">
				{members.map(([userId, {xp}]) => (
					<li key={userId} className={styles.levelNames} data-flx="mods.quest.clan-card.member">
						<span data-flx="mods.quest.clan-card.member-name">
							{`${userId === SessionManager.userId ? 'You' : playerName(userId)}${userId === clan.founderId ? ' (founder)' : ''}`}
						</span>
						<span className={styles.muted} data-flx="mods.quest.clan-card.member-xp">
							{`${xp} XP`}
						</span>
					</li>
				))}
			</ol>
			<InviteButtons clan={clan} data-flx="mods.quest.clan-card.my-invites" />
			<p className={styles.muted} data-flx="mods.quest.clan-card.note">
				Members and XP catch up whenever clan members are in the same call. Anyone with the invite can join.
			</p>
			<div className={styles.actions} data-flx="mods.quest.clan-card.leave-actions">
				<Button
					variant="secondary"
					small
					onClick={() => {
						if (isLeaving) Clan.leave();
						setIsLeaving(!isLeaving);
					}}
					data-flx="mods.quest.clan-card.button.leave"
				>
					{isLeaving ? 'Really leave?' : 'Leave clan'}
				</Button>
			</div>
		</>
	);
});

export const ClanCard = observer(function ClanCard() {
	const clan = Clan.mine;
	return (
		<section className={styles.card} data-flx="mods.quest.clan-card.card">
			<h3 className={styles.cardTitle} data-flx="mods.quest.clan-card.title">
				Clan
			</h3>
			{clan ? (
				<MyClan clan={clan} data-flx="mods.quest.clan-card.my-clan" />
			) : (
				<>
					<p data-flx="mods.quest.clan-card.intro">
						A clan levels up with the XP of all its members, and gives everyone in it a bonus.
					</p>
					<Invites data-flx="mods.quest.clan-card.invites" />
					<JoinClan data-flx="mods.quest.clan-card.join-clan" />
					<FoundClan data-flx="mods.quest.clan-card.found-clan" />
				</>
			)}
		</section>
	);
});
