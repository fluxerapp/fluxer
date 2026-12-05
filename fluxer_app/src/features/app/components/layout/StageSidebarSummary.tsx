// SPDX-License-Identifier: AGPL-3.0-or-later

import {useChannelListLineSlide} from '@app/features/app/components/layout/ChannelListSlide';
import styles from '@app/features/app/components/layout/StageSidebarSummary.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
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
import {HeadphonesIcon, MicrophoneIcon} from '@phosphor-icons/react';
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
	ringSpeaking = false,
}: {
	speakers: ReadonlyArray<VoiceParticipantAvatarEntry>;
	guildId: string | null;
	iconClassName: string;
	ringSpeaking?: boolean;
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
				className={clsx(styles.iconSlot, styles.avatar, ringSpeaking && first.speaking && styles.avatarSpeaking)}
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
			<span
				className={clsx(styles.pairFront, ringSpeaking && first.speaking && styles.pairFrontSpeaking)}
				data-flx="app.stage-sidebar-summary.speaker-slot.pair-front"
			>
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

function StageSidebarAudience({listening, ended}: {listening: number; ended: boolean}) {
	const {i18n} = useLingui();
	if (listening === 0) return null;
	const label = i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: listening});
	return (
		<Tooltip text={ended ? '' : label} data-flx="app.stage-sidebar-summary.audience-tooltip">
			<span
				className={clsx(styles.audience, ended && styles.audienceEnded)}
				role="img"
				aria-label={label}
				aria-hidden={ended ? true : undefined}
				data-flx="app.stage-sidebar-summary.audience"
			>
				<HeadphonesIcon
					className={styles.listeningIcon}
					weight="fill"
					aria-hidden={true}
					data-flx="app.stage-sidebar-summary.audience-icon"
				/>
				<span aria-hidden={true} data-flx="app.stage-sidebar-summary.audience-count">
					{i18n.number(listening)}
				</span>
			</span>
		</Tooltip>
	);
}

const StageSidebarSpeakers = observer(function StageSidebarSpeakers({
	speakers,
	guildId,
	channelId,
	listening,
	ended,
	onCard,
}: {
	speakers: ReadonlyArray<VoiceParticipantAvatarEntry>;
	guildId: string | null;
	channelId: string;
	listening: number;
	ended: boolean;
	onCard: boolean;
}) {
	const {i18n} = useLingui();
	const line = stageSpeakerLine(i18n, speakers, guildId, channelId);
	const speakingFirst = [...speakers].sort((a, b) => Number(b.speaking) - Number(a.speaking));
	return (
		<div
			className={clsx(styles.listening, onCard && styles.listeningOnCard)}
			data-flx="app.stage-sidebar-summary.speakers"
		>
			<StageSpeakerSlot
				speakers={speakingFirst}
				guildId={guildId}
				iconClassName={styles.listeningIcon}
				ringSpeaking={true}
				data-flx="app.stage-sidebar-summary.speaker-slot"
			/>
			<span className={styles.listeningText} data-flx="app.stage-sidebar-summary.speakers-text">
				{line}
			</span>
			<StageSidebarAudience
				listening={listening}
				ended={ended}
				data-flx="app.stage-sidebar-summary.stage-sidebar-audience"
			/>
		</div>
	);
});

export const StageSidebarGroup = observer(function StageSidebarGroup({channel}: {channel: Channel}) {
	useVoiceRuntimeVersion();
	const guildId = channel.guildId ?? null;
	const entries = useVoiceParticipantAvatarEntries({guildId, channelId: channel.id});
	const counts = useStageCounts(channel.guildId, channel.id);
	const hidden = StageStartDraft.hidesConnection(channel.id) ? VoiceRuntime.connectionId : null;
	let occupied = false;
	if (guildId) {
		for (const connectionId of Object.keys(VoiceRuntime.getAllVoiceStatesInChannel(guildId, channel.id))) {
			if (connectionId !== hidden) {
				occupied = true;
				break;
			}
		}
	}
	const inThisStage = VoiceRuntime.guildId === guildId && VoiceRuntime.channelId === channel.id;
	const ended = !inThisStage && !StageChannels.isLive(channel.id) && StageChannels.hasEnded(channel.id);
	const speakers = ended ? [] : entries;
	const listening = stageListenerCount(channel, counts.listeners);
	const onCard = speakers.length === 0 && StageLiveCardDismissals.isOnCard(channel.id);
	const hasContent = !onCard || (listening > 0 && !ended);
	const visible = hasContent && (occupied || StageChannels.isLive(channel.id) || StageChannels.hasEnded(channel.id));
	const bodyRef = useRef<HTMLElement | null>(null);
	const lineRef = useRef<HTMLButtonElement | null>(null);
	const attachLine = useCallback((node: HTMLButtonElement | null) => {
		lineRef.current = node;
		if (node?.parentElement) bodyRef.current = node.parentElement;
	}, []);
	useChannelListLineSlide({shown: visible, boxRef: bodyRef, lineRef});
	if (!visible) return null;
	return (
		<button
			ref={attachLine}
			type="button"
			tabIndex={-1}
			className={styles.group}
			onClick={() => NavigationCommands.selectChannel(guildId ?? undefined, channel.id)}
			data-flx="app.stage-sidebar-summary.group.click"
		>
			<StageSidebarSpeakers
				speakers={speakers}
				guildId={guildId}
				channelId={channel.id}
				listening={listening}
				ended={ended}
				onCard={onCard}
				data-flx="app.stage-sidebar-summary.stage-sidebar-speakers"
			/>
		</button>
	);
});
