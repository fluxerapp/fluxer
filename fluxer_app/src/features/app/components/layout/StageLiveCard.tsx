// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {slideBy, slideIn, useChannelListScrollElement} from '@app/features/app/components/layout/ChannelListSlide';
import styles from '@app/features/app/components/layout/StageLiveCard.module.css';
import {
	StageSpeakerSlot,
	stageListenerCount,
	stageSpeakerLine,
} from '@app/features/app/components/layout/StageSidebarSummary';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import type {Guild} from '@app/features/guild/models/Guild';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import Permission from '@app/features/permissions/state/Permission';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useLayoutHeldUntilInput} from '@app/features/ui/hooks/useLayoutHeldUntilInput';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as DateUtils from '@app/features/user/utils/DateFormatting';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import tokens from '@app/features/voice/components/stage/StageTokens.module.css';
import {openStageTopicModal, openStartStageDraft} from '@app/features/voice/components/stage/StageTopicModal';
import {useVoiceParticipantAvatarEntries} from '@app/features/voice/components/VoiceParticipantAvatarList';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {usePendingVoiceConnection} from '@app/features/voice/hooks/usePendingVoiceConnection';
import StageChannels, {type StageInstance, useStageCounts} from '@app/features/voice/state/StageChannels';
import StageLiveCardDismissals from '@app/features/voice/state/StageLiveCardDismissals';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import {
	ACCEPT_INVITE_DESCRIPTOR,
	CANCEL_REQUEST_DESCRIPTOR,
	JOIN_STAGE_CHANNEL_LABEL_DESCRIPTOR,
	JOIN_STAGE_DESCRIPTOR,
	REQUEST_TO_SPEAK_DESCRIPTOR,
	SPEAK_ON_STAGE_DESCRIPTOR,
	STAGE_AUDIENCE_COUNT_DESCRIPTOR,
	STAGE_ENDED_DESCRIPTOR,
	STAGE_LIVE_CARD_DISMISS_DESCRIPTOR,
	STAGE_LIVE_CARD_ENDED_AT_DESCRIPTOR,
	STAGE_LIVE_CARD_HIDDEN_DESCRIPTOR,
	STAGE_LIVE_CARD_JOINING_DESCRIPTOR,
	STAGE_LIVE_CARD_LISTENING_DESCRIPTOR,
	STAGE_LIVE_CARD_NO_TOPIC_DESCRIPTOR,
	STAGE_LIVE_CARD_ON_STAGE_DESCRIPTOR,
	STAGE_LIVE_CARD_OPEN_STAGE_DESCRIPTOR,
	STAGE_LIVE_CARD_SHOW_AGAIN_DESCRIPTOR,
	STAGE_LIVE_CARD_VIEWING_DESCRIPTOR,
	STAGE_LIVE_NOW_DESCRIPTOR,
	STAGE_WAITING_TITLE_DESCRIPTOR,
	START_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, canModerateStage, canRequestToSpeak} from '@app/features/voice/utils/StageUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {ClockIcon, HeadphonesIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {type MouseEvent, type RefObject, useEffect, useId, useLayoutEffect, useRef, useState} from 'react';

type CardKind = 'live' | 'waiting' | 'ended';

interface StageLiveSlotProps {
	readonly guild: Guild;
	readonly selectedChannelId: string | null;
}

interface LiveStage {
	readonly instance: StageInstance;
	readonly channel: Channel;
}

interface CardState {
	readonly key: string;
	readonly kind: CardKind;
	readonly channel: Channel;
	readonly topic: string;
	readonly dismissKey: string;
	readonly rememberDismiss: boolean;
}

function canView(channel: Channel | null | undefined): channel is Channel {
	return channel?.isStage() === true && Permission.can(Permissions.VIEW_CHANNEL, channel);
}

function connectedStage(guild: Guild): Channel | null {
	const channelId = VoiceRuntime.channelId;
	if (VoiceRuntime.guildId !== guild.id || channelId == null) return null;
	const channel = Channels.getChannel(channelId);
	return canView(channel) ? channel : null;
}

function pickLiveStage(guild: Guild, connectedId: string | null): LiveStage | null {
	const candidates: Array<{stage: LiveStage; rank: number; audience: number; position: number}> = [];
	for (const instance of StageChannels.getLiveInstances(guild.id)) {
		if (StageLiveCardDismissals.isDismissed(instance.id)) continue;
		const channel = Channels.getChannel(instance.channelId);
		if (!canView(channel)) continue;
		const counts = StageChannels.getStageCounts(guild.id, channel.id);
		candidates.push({
			stage: {instance, channel},
			rank: channel.id === connectedId ? 0 : 1,
			audience: counts.listeners + counts.speakers,
			position: channel.position ?? 0,
		});
	}
	candidates.sort((a, b) => a.rank - b.rank || b.audience - a.audience || a.position - b.position);
	return candidates[0]?.stage ?? null;
}

function cardState(
	kind: CardKind,
	channel: Channel,
	topic: string,
	dismissKey: string,
	rememberDismiss = true,
): CardState {
	return {key: `${kind}:${channel.id}:${dismissKey}`, kind, channel, topic, dismissKey, rememberDismiss};
}

type ActionId =
	| 'join'
	| 'joining'
	| 'open'
	| 'start'
	| 'request'
	| 'cancelRequest'
	| 'speak'
	| 'accept'
	| 'viewing'
	| 'listening'
	| 'onStage'
	| 'show';

const StageLiveCardBody = observer(function StageLiveCardBody({
	card,
	selectedChannelId,
	hidden,
}: {
	readonly card: CardState;
	readonly selectedChannelId: string | null;
	readonly hidden: boolean;
}) {
	const {i18n} = useLingui();
	useVoiceRuntimeVersion();
	const actionRef = useRef<HTMLButtonElement>(null);
	const {kind, channel} = card;
	const guildId = channel.guildId ?? null;
	const counts = useStageCounts(guildId, channel.id);
	const listeners = stageListenerCount(channel, counts.listeners);
	const liveSpeakers = useVoiceParticipantAvatarEntries({guildId, channelId: channel.id});
	const speakers = kind === 'ended' ? [] : liveSpeakers;
	const {isPending, startConnection} = usePendingVoiceConnection({guildId, channelId: channel.id});
	const [rolePending, setRolePending] = useState(false);
	const channelName = channel.name ?? '';
	const dismissLabel = i18n._(STAGE_LIVE_CARD_DISMISS_DESCRIPTOR);
	const statusId = useId();
	const topicId = useId();
	const viewing = selectedChannelId === channel.id;
	const inStage = guildId != null && VoiceRuntime.guildId === guildId && VoiceRuntime.channelId === channel.id;
	const canConnect = Permission.can(Permissions.CONNECT, channel);
	const moderator = canModerateStage(channel);
	const role = inStage ? StageOptimisticRoles.roleOf(VoiceRuntime.getCurrentUserVoiceState(guildId)) : 'audience';
	const endedAt = kind === 'ended' ? StageChannels.getEndedAt(channel.id) : null;
	const openStage = () => NavigationCommands.selectChannel(guildId ?? undefined, channel.id);
	const joinStage = () => {
		startConnection({skipConfirm: true});
		openStage();
	};
	const startStage = () => {
		openStage();
		if (inStage) openStageTopicModal(channel, 'start');
		else openStartStageDraft(channel);
	};
	const runRole = (command: (guildId: string, channelId: string) => Promise<boolean>) => () => {
		if (guildId == null) return;
		setRolePending(true);
		void command(guildId, channel.id).finally(() => setRolePending(false));
	};
	const dismiss = () => StageLiveCardDismissals.dismiss(card.dismissKey, card.rememberDismiss);
	const dismissFromX = (event: MouseEvent<HTMLButtonElement>) => {
		const hadFocus = document.activeElement === event.currentTarget;
		dismiss();
		if (hadFocus) actionRef.current?.focus({preventScroll: true});
	};
	const restore = () => StageLiveCardDismissals.restore(card.dismissKey);
	useEffect(() => (hidden ? undefined : StageLiveCardDismissals.showOnCard(channel.id)), [channel.id, hidden]);
	const actionLabels: ReadonlyArray<{id: ActionId; label: string}> = [
		{id: 'join', label: i18n._(JOIN_STAGE_DESCRIPTOR)},
		{id: 'joining', label: i18n._(STAGE_LIVE_CARD_JOINING_DESCRIPTOR)},
		{id: 'open', label: i18n._(STAGE_LIVE_CARD_OPEN_STAGE_DESCRIPTOR)},
		{id: 'start', label: i18n._(START_STAGE_DESCRIPTOR)},
		{id: 'request', label: i18n._(REQUEST_TO_SPEAK_DESCRIPTOR)},
		{id: 'cancelRequest', label: i18n._(CANCEL_REQUEST_DESCRIPTOR)},
		{id: 'speak', label: i18n._(SPEAK_ON_STAGE_DESCRIPTOR)},
		{id: 'accept', label: i18n._(ACCEPT_INVITE_DESCRIPTOR)},
		{id: 'viewing', label: i18n._(STAGE_LIVE_CARD_VIEWING_DESCRIPTOR)},
		{id: 'listening', label: i18n._(STAGE_LIVE_CARD_LISTENING_DESCRIPTOR)},
		{id: 'onStage', label: i18n._(STAGE_LIVE_CARD_ON_STAGE_DESCRIPTOR)},
		{id: 'show', label: i18n._(STAGE_LIVE_CARD_SHOW_AGAIN_DESCRIPTOR)},
	];
	let actionId: ActionId = 'viewing';
	if (inStage) actionId = role === 'speaker' ? 'onStage' : 'listening';
	let action: (() => void) | undefined;
	if (hidden) {
		actionId = 'show';
		action = restore;
	} else if (kind !== 'live' && moderator && canConnect && (kind === 'ended' || inStage)) {
		actionId = 'start';
		action = startStage;
	} else if (kind === 'live' && canConnect && !inStage) {
		actionId = isPending ? 'joining' : 'join';
		action = isPending ? undefined : joinStage;
	} else if (!viewing) {
		actionId = 'open';
		action = openStage;
	} else if (kind === 'live' && inStage && role === 'requesting') {
		actionId = 'cancelRequest';
		action = runRole(StageCommands.lowerHand);
	} else if (kind === 'live' && inStage && role === 'invited') {
		actionId = 'accept';
		action = runRole(StageCommands.acceptSpeakerInvite);
	} else if (kind === 'live' && inStage && role === 'audience' && canManageStageSpeakers(channel)) {
		actionId = 'speak';
		action = runRole(StageCommands.speakOnStage);
	} else if (kind === 'live' && inStage && role === 'audience' && canRequestToSpeak(channel)) {
		actionId = 'request';
		action = runRole(StageCommands.raiseHand);
	}
	const busy = actionId === 'joining' || (rolePending && action != null && !hidden);
	const inactive = action == null || busy;
	const topicIsLink = kind === 'live' && !viewing && !hidden;
	let status = i18n._(STAGE_LIVE_NOW_DESCRIPTOR);
	if (kind === 'ended') status = i18n._(STAGE_ENDED_DESCRIPTOR);
	if (kind === 'waiting') status = i18n._(STAGE_WAITING_TITLE_DESCRIPTOR);
	if (hidden) status = i18n._(STAGE_LIVE_CARD_HIDDEN_DESCRIPTOR);
	const noTopic = card.topic === '';
	const topic = noTopic ? i18n._(STAGE_LIVE_CARD_NO_TOPIC_DESCRIPTOR) : card.topic;
	const speakerLine = stageSpeakerLine(i18n, speakers, guildId, channel.id);
	const audienceText =
		endedAt != null
			? i18n._(STAGE_LIVE_CARD_ENDED_AT_DESCRIPTOR, {time: DateUtils.getFormattedTime(endedAt)})
			: i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: listeners});
	const AudienceIcon = endedAt != null ? ClockIcon : HeadphonesIcon;
	return (
		<section className={styles.card} aria-labelledby={`${statusId} ${topicId}`} data-flx="app.stage-live-card.card">
			<div className={styles.cardContent} data-flx="app.stage-live-card.content">
				<div className={styles.liveRow} data-flx="app.stage-live-card.live-row">
					<span
						className={clsx(styles.live, (kind !== 'live' || hidden) && styles.liveEnded)}
						role="status"
						data-flx="app.stage-live-card.live"
					>
						<span className={styles.liveDot} aria-hidden={true} data-flx="app.stage-live-card.live-dot" />
						<span id={statusId} className={styles.liveLabel} data-flx="app.stage-live-card.live-label">
							{status}
						</span>
					</span>
					{topicIsLink ? (
						<FocusRing offset={-2} data-flx="app.stage-live-card.topic-focus-ring">
							<button
								id={topicId}
								type="button"
								className={clsx(styles.topic, styles.topicLink)}
								onClick={openStage}
								data-flx="app.stage-live-card.topic.click"
							>
								{topic}
							</button>
						</FocusRing>
					) : (
						<span
							id={topicId}
							className={clsx(styles.topic, noTopic && styles.topicEmpty)}
							data-flx="app.stage-live-card.topic"
						>
							{topic}
						</span>
					)}
					<Tooltip text={hidden ? '' : dismissLabel} data-flx="app.stage-live-card.dismiss-tooltip">
						<FocusRing offset={-2} data-flx="app.stage-live-card.dismiss-focus-ring">
							<button
								type="button"
								className={clsx(styles.dismiss, hidden && styles.dismissHidden)}
								aria-label={dismissLabel}
								aria-hidden={hidden ? true : undefined}
								tabIndex={hidden ? -1 : undefined}
								disabled={hidden}
								onClick={dismissFromX}
								data-flx="app.stage-live-card.dismiss.click"
							>
								<XIcon size={remFromPx(16)} weight="bold" data-flx="app.stage-live-card.x-icon" />
							</button>
						</FocusRing>
					</Tooltip>
				</div>
				<p className={styles.meta} data-flx="app.stage-live-card.meta">
					<span className={styles.iconSlot} aria-hidden={true} data-flx="app.stage-live-card.channel-icon-slot">
						<ChannelIcon channel={channel} className={styles.metaIcon} data-flx="app.stage-live-card.channel-icon" />
					</span>
					<span className={styles.channelName} title={channelName} data-flx="app.stage-live-card.channel-name">
						{channelName}
					</span>
					<span className={styles.separator} aria-hidden={true} data-flx="app.stage-live-card.separator" />
					<AudienceIcon
						className={styles.metaIcon}
						weight="fill"
						aria-hidden={true}
						data-flx="app.stage-live-card.audience-icon"
					/>
					<span className={styles.audience} data-flx="app.stage-live-card.audience">
						{audienceText}
					</span>
				</p>
				<p className={styles.speakers} data-flx="app.stage-live-card.speakers">
					<StageSpeakerSlot
						speakers={speakers}
						guildId={guildId}
						iconClassName={styles.metaIcon}
						data-flx="app.stage-live-card.speaker-slot"
					/>
					<span className={styles.speakerText} data-flx="app.stage-live-card.speaker-text">
						{speakerLine}
					</span>
				</p>
				<div className={styles.actionSlot} data-flx="app.stage-live-card.action-slot">
					<FocusRing offset={-2} data-flx="app.stage-live-card.action-focus-ring">
						<button
							ref={actionRef}
							type="button"
							className={clsx(tokens.liveButton, styles.action)}
							aria-disabled={inactive ? true : undefined}
							aria-busy={busy}
							aria-label={
								actionId === 'join' ? i18n._(JOIN_STAGE_CHANNEL_LABEL_DESCRIPTOR, {channel: channelName}) : undefined
							}
							onClick={inactive ? undefined : action}
							data-flx="app.stage-live-card.button.listen-in"
						>
							<span className={styles.actionLabels} data-flx="app.stage-live-card.action-labels">
								{actionLabels.map((entry) => (
									<span
										key={entry.id}
										className={clsx(styles.actionLabel, entry.id !== actionId && styles.actionLabelIdle)}
										aria-hidden={entry.id !== actionId}
										data-flx="app.stage-live-card.action-label"
									>
										{entry.label}
									</span>
								))}
							</span>
						</button>
					</FocusRing>
				</div>
			</div>
		</section>
	);
});

const StageLiveCard = observer(function StageLiveCard({guild, selectedChannelId}: StageLiveSlotProps) {
	useVoiceRuntimeVersion();
	const rememberedRef = useRef<LiveStage | null>(null);
	const renderedRef = useRef<CardState | null>(null);
	const enabled = StageChannels.isGuildEnabled(guild.id);
	const connected = enabled ? connectedStage(guild) : null;
	const live = enabled ? pickLiveStage(guild, connected?.id ?? null) : null;
	let desired: CardState | null = null;
	if (live) {
		desired = cardState('live', live.channel, live.instance.topic, live.instance.id);
	}
	const remembered = rememberedRef.current;
	if (!desired && enabled && remembered) {
		const channel = Channels.getChannel(remembered.channel.id);
		const instanceId = remembered.instance.id;
		if (!canView(channel) || StageLiveCardDismissals.isDismissed(instanceId)) {
			rememberedRef.current = null;
		} else if (connected?.id === channel.id) {
			desired = cardState('waiting', channel, '', instanceId);
		} else if (StageChannels.hasEnded(channel.id)) {
			desired = cardState('ended', channel, remembered.instance.topic, instanceId);
		} else {
			rememberedRef.current = null;
		}
	}
	if (!desired && connected && !StageChannels.isLive(connected.id)) {
		const dismissKey = `${connected.id}:${VoiceRuntime.connectionId ?? ''}`;
		if (!StageLiveCardDismissals.isDismissed(dismissKey)) {
			desired = cardState('waiting', connected, '', dismissKey, false);
		}
	}
	const rendered = renderedRef.current;
	const hiddenHeld = desired == null && rendered != null && StageLiveCardDismissals.isDismissed(rendered.dismissKey);
	const shownKey = useLayoutHeldUntilInput(desired?.key ?? null, !hiddenHeld);
	let card: CardState | null = null;
	if (shownKey != null && desired && desired.key === shownKey) {
		card = desired;
		renderedRef.current = desired;
		if (live && desired.kind === 'live') rememberedRef.current = live;
	} else if (shownKey != null && rendered && canView(Channels.getChannel(rendered.channel.id))) {
		card = rendered;
	}
	const slotRef = useRef<HTMLDivElement>(null);
	const padRef = useRef<HTMLDivElement>(null);
	useRowsSlide(card != null, slotRef, padRef);
	if (!card) return null;
	const current = card === desired;
	return (
		<>
			<div ref={slotRef} className={styles.slot} data-flx="app.stage-live-slot.slot">
				<StageLiveCardBody
					key={card.channel.id}
					card={card}
					selectedChannelId={selectedChannelId}
					hidden={!current && StageLiveCardDismissals.isDismissed(card.dismissKey)}
					data-flx={current ? 'app.stage-live-card.body' : 'app.stage-live-card.body--held'}
				/>
			</div>
			<div ref={padRef} className={styles.pad} aria-hidden={true} data-flx="app.stage-live-slot.pad" />
		</>
	);
});

function useRowsSlide(
	shown: boolean,
	slotRef: RefObject<HTMLDivElement | null>,
	padRef: RefObject<HTMLDivElement | null>,
): void {
	const getScrollElement = useChannelListScrollElement();
	const firstRowRef = useRef<Element | null>(null);
	const heightRef = useRef(0);
	const wasShownRef = useRef(shown);
	const runningRef = useRef<Array<Animation>>([]);
	useLayoutEffect(() => {
		const pad = padRef.current;
		if (!pad) return;
		firstRowRef.current = pad.nextElementSibling;
		heightRef.current = pad.offsetHeight;
	});
	useLayoutEffect(() => {
		if (wasShownRef.current === shown) return;
		wasShownRef.current = shown;
		const height = heightRef.current;
		const scroller = getScrollElement();
		if (height === 0 || !scroller || scroller.scrollTop > 0 || Accessibility.useReducedMotion) return;
		for (const animation of runningRef.current) animation.cancel();
		const offset = shown ? -height : height;
		const running: Array<Animation> = [];
		const slot = slotRef.current;
		if (shown && slot) running.push(slideIn(slot, offset));
		for (let row = firstRowRef.current; row; row = row.nextElementSibling) running.push(slideBy(row, offset));
		runningRef.current = running;
	}, [shown, slotRef, padRef, getScrollElement]);
	useEffect(
		() => () => {
			for (const animation of runningRef.current) animation.cancel();
		},
		[],
	);
}

export const stageLiveScopeClassName = styles.scope;

export function StageLiveSlot({guild, selectedChannelId}: StageLiveSlotProps) {
	return (
		<StageLiveCard
			key={guild.id}
			guild={guild}
			selectedChannelId={selectedChannelId}
			data-flx="app.stage-live-slot.stage-live-card"
		/>
	);
}
