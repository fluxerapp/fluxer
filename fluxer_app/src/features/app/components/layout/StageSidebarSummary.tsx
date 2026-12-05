// SPDX-License-Identifier: AGPL-3.0-or-later

import {useChannelListLineSlide} from '@app/features/app/components/layout/ChannelListSlide';
import {GroupedVoiceParticipant} from '@app/features/app/components/layout/GroupedVoiceParticipant';
import styles from '@app/features/app/components/layout/StageSidebarSummary.module.css';
import {VoiceParticipantItem} from '@app/features/app/components/layout/VoiceParticipantItem';
import voiceListStyles from '@app/features/app/components/layout/VoiceParticipantsList.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {
	useVoiceParticipantAvatarEntries,
	type VoiceParticipantAvatarEntry,
} from '@app/features/voice/components/VoiceParticipantAvatarList';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageChannels, {useStageCounts} from '@app/features/voice/state/StageChannels';
import StageLiveCardDismissals from '@app/features/voice/state/StageLiveCardDismissals';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import {
	STAGE_AUDIENCE_COUNT_DESCRIPTOR,
	STAGE_NOBODY_SPEAKING_LINE_DESCRIPTOR,
	STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR,
	STAGE_TWO_SPEAKERS_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canModerateStage} from '@app/features/voice/utils/StageUtils';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {HeadphonesIcon, type Icon, MicrophoneIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useCallback, useRef} from 'react';

export function stageListenerCount(channel: Channel, count: number): number {
	const guildId = channel.guildId ?? null;
	if (StageStartDraft.heldListeners?.channelId === channel.id || StageChannels.isLive(channel.id)) {
		return StageStartDraft.listeners(channel.id, count);
	}
	if (guildId == null || VoiceRuntime.guildId !== guildId || VoiceRuntime.channelId !== channel.id) return count;
	if (!canModerateStage(channel)) return count;
	const role = StageOptimisticRoles.roleOf(VoiceRuntime.getCurrentUserVoiceState(guildId));
	return role === 'speaker' ? count : Math.max(0, count - 1);
}

export function stageSpeakerLine(
	i18n: I18n,
	speakers: ReadonlyArray<VoiceParticipantAvatarEntry>,
	guildId: string | null,
	channelId: string,
): string {
	const name = (entry: VoiceParticipantAvatarEntry) =>
		NicknameUtils.getNickname(entry.user, guildId ?? undefined, channelId);
	const [first, second] = speakers;
	if (!first) return i18n._(STAGE_NOBODY_SPEAKING_LINE_DESCRIPTOR);
	if (!second) return name(first);
	if (speakers.length === 2) return i18n._(STAGE_TWO_SPEAKERS_DESCRIPTOR, {first: name(first), second: name(second)});
	return i18n._(STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR, {name: name(first), count: speakers.length - 1});
}

export function StageSpeakerSlot({
	speakers,
	guildId,
	iconClassName,
}: {
	speakers: ReadonlyArray<VoiceParticipantAvatarEntry>;
	guildId: string | null;
	iconClassName: string;
}) {
	const [first, second] = speakers;
	if (!first) {
		return (
			<span className={styles.iconSlot} aria-hidden={true} data-flx="app.stage-sidebar-summary.speaker-slot.icon-slot">
				<MicrophoneIcon
					className={iconClassName}
					weight="fill"
					data-flx="app.stage-sidebar-summary.speaker-slot.icon"
				/>
			</span>
		);
	}
	if (!second) {
		return (
			<span
				className={clsx(styles.iconSlot, styles.avatar)}
				aria-hidden={true}
				data-flx="app.stage-sidebar-summary.speaker-slot.avatar-item"
			>
				<Avatar
					user={first.user}
					size={20}
					guildId={guildId ?? undefined}
					data-flx="app.stage-sidebar-summary.speaker-slot.avatar"
				/>
			</span>
		);
	}
	return (
		<span
			className={clsx(styles.iconSlot, styles.pair)}
			aria-hidden={true}
			data-flx="app.stage-sidebar-summary.speaker-slot.pair"
		>
			<span className={styles.pairBack} data-flx="app.stage-sidebar-summary.speaker-slot.pair-back">
				<Avatar
					user={second.user}
					size={13}
					guildId={guildId ?? undefined}
					data-flx="app.stage-sidebar-summary.speaker-slot.pair-back-avatar"
				/>
			</span>
			<span className={styles.pairFront} data-flx="app.stage-sidebar-summary.speaker-slot.pair-front">
				<Avatar
					user={first.user}
					size={13}
					guildId={guildId ?? undefined}
					data-flx="app.stage-sidebar-summary.speaker-slot.pair-front-avatar"
				/>
			</span>
		</span>
	);
}

const StageSidebarSpeakers = observer(function StageSidebarSpeakers({
	guildId,
	channelId,
	speakers,
}: {
	guildId: string;
	channelId: string;
	speakers: ReadonlyArray<VoiceParticipantAvatarEntry>;
}) {
	const voiceStates = VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId);
	const currentUserId = Users.currentUser?.id ?? null;
	const byUser = new Map<string, Array<VoiceParticipantAvatarEntry>>();
	for (const entry of speakers) {
		const group = byUser.get(entry.userId);
		if (group) group.push(entry);
		else byUser.set(entry.userId, [entry]);
	}
	return Array.from(byUser.values(), (group) => {
		const [first] = group;
		const states = group.flatMap((entry) => {
			const state = voiceStates[entry.connectionId];
			return state ? [state] : [];
		});
		if (states.length > 1) {
			return (
				<GroupedVoiceParticipant
					key={first.userId}
					user={first.user}
					voiceStates={states}
					guildId={guildId}
					anySpeaking={group.some((entry) => entry.speaking)}
					data-flx="app.stage-sidebar-summary.grouped-voice-participant"
				/>
			);
		}
		return (
			<VoiceParticipantItem
				key={first.userId}
				user={first.user}
				voiceState={states[0] ?? null}
				guildId={guildId}
				isCurrentUser={first.userId === currentUserId}
				isCurrentUserConnection={first.isLocal}
				data-flx="app.stage-sidebar-summary.voice-participant-item"
			/>
		);
	});
});

function StageSidebarLine({
	icon: LineIcon,
	text,
	current,
	onClick,
}: {
	icon: Icon;
	text: string;
	current: boolean;
	onClick: () => void;
}) {
	return (
		<button
			type="button"
			tabIndex={-1}
			className={clsx(styles.line, current && styles.lineCurrent)}
			onClick={onClick}
			data-flx="app.stage-sidebar-summary.line.click"
		>
			<span className={styles.iconSlot} aria-hidden={true} data-flx="app.stage-sidebar-summary.line.icon-slot">
				<LineIcon className={styles.lineIcon} weight="fill" data-flx="app.stage-sidebar-summary.line.icon" />
			</span>
			<span className={styles.lineText} data-flx="app.stage-sidebar-summary.line.text">
				{text}
			</span>
		</button>
	);
}

export const StageSidebarGroup = observer(function StageSidebarGroup({channel}: {channel: Channel}) {
	useVoiceRuntimeVersion();
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? null;
	const entries = useVoiceParticipantAvatarEntries({guildId, channelId: channel.id});
	const counts = useStageCounts(channel.guildId, channel.id);
	const hidden = StageStartDraft.hidesConnection(channel.id) ? VoiceRuntime.connectionId : null;
	const live = StageChannels.isLive(channel.id);
	const inThisStage = guildId !== null && VoiceRuntime.guildId === guildId && VoiceRuntime.channelId === channel.id;
	const ended = !inThisStage && !live && StageChannels.hasEnded(channel.id);
	const speakers = ended ? [] : entries.filter((entry) => entry.connectionId !== hidden);
	const listening = ended ? 0 : stageListenerCount(channel, counts.listeners);
	const nobodyOnStage = live && speakers.length === 0 && !StageLiveCardDismissals.isOnCard(channel.id);
	const listeningHere = inThisStage && !speakers.some((entry) => entry.isLocal);
	const visible = guildId !== null && (speakers.length > 0 || listening > 0 || nobodyOnStage);
	const bodyRef = useRef<HTMLElement | null>(null);
	const lineRef = useRef<HTMLDivElement | null>(null);
	const attachLine = useCallback((node: HTMLDivElement | null) => {
		lineRef.current = node;
		if (node?.parentElement) bodyRef.current = node.parentElement;
	}, []);
	useChannelListLineSlide({shown: visible, boxRef: bodyRef, lineRef});
	if (!visible || guildId === null) return null;
	const openStage = () => NavigationCommands.selectChannel(guildId, channel.id);
	return (
		<div ref={attachLine} className={voiceListStyles.container} data-flx="app.stage-sidebar-summary.group">
			<StageSidebarSpeakers
				guildId={guildId}
				channelId={channel.id}
				speakers={speakers}
				data-flx="app.stage-sidebar-summary.stage-sidebar-speakers"
			/>
			{nobodyOnStage && (
				<StageSidebarLine
					icon={MicrophoneIcon}
					text={i18n._(STAGE_NOBODY_SPEAKING_LINE_DESCRIPTOR)}
					current={false}
					onClick={openStage}
					data-flx="app.stage-sidebar-summary.nobody-line"
				/>
			)}
			{listening > 0 && (
				<StageSidebarLine
					icon={HeadphonesIcon}
					text={i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: listening})}
					current={listeningHere}
					onClick={openStage}
					data-flx="app.stage-sidebar-summary.audience-line"
				/>
			)}
		</div>
	);
});
