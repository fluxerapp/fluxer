// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/StageLiveCard.module.css';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import type {Guild} from '@app/features/guild/models/Guild';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import Permission from '@app/features/permissions/state/Permission';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Avatar} from '@app/features/ui/components/Avatar';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import tokens from '@app/features/voice/components/stage/StageTokens.module.css';
import {useVoiceParticipantAvatarEntries} from '@app/features/voice/components/VoiceParticipantAvatarList';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {usePendingVoiceConnection} from '@app/features/voice/hooks/usePendingVoiceConnection';
import StageChannels, {type StageInstance, useStageCounts} from '@app/features/voice/state/StageChannels';
import StageLiveCardDismissals from '@app/features/voice/state/StageLiveCardDismissals';
import {
	NOBODY_SPEAKING_DESCRIPTOR,
	STAGE_AUDIENCE_COUNT_DESCRIPTOR,
	STAGE_LISTEN_IN_DESCRIPTOR,
	STAGE_LIVE_CARD_DISMISS_DESCRIPTOR,
	STAGE_LIVE_NOW_DESCRIPTOR,
	STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {HeadphonesIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

const SPEAKER_AVATAR_LIMIT = 3;

interface LiveStage {
	readonly instance: StageInstance;
	readonly channel: Channel;
}

function pickLiveStage(guild: Guild): LiveStage | null {
	const connectedChannelId = VoiceRuntime.guildId === guild.id ? VoiceRuntime.channelId : null;
	const candidates: Array<{stage: LiveStage; audience: number; position: number}> = [];
	for (const instance of StageChannels.getLiveInstances(guild.id)) {
		if (instance.channelId === connectedChannelId) continue;
		if (StageLiveCardDismissals.isDismissed(instance.id)) continue;
		const channel = Channels.getChannel(instance.channelId);
		if (!channel?.isStage() || !Permission.can(Permissions.VIEW_CHANNEL, channel)) continue;
		const counts = StageChannels.getStageCounts(guild.id, channel.id);
		candidates.push({
			stage: {instance, channel},
			audience: counts.listeners + counts.speakers,
			position: channel.position ?? 0,
		});
	}
	candidates.sort((a, b) => b.audience - a.audience || a.position - b.position);
	return candidates[0]?.stage ?? null;
}

const StageLiveCardBody = observer(function StageLiveCardBody({instance, channel}: LiveStage) {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? null;
	const counts = useStageCounts(guildId, channel.id);
	const speakers = useVoiceParticipantAvatarEntries({guildId, channelId: channel.id});
	const {isPending, startConnection} = usePendingVoiceConnection({guildId, channelId: channel.id});
	const [first] = speakers;
	const firstName = first ? NicknameUtils.getNickname(first.user, guildId ?? undefined, channel.id) : null;
	let speakerLine = i18n._(NOBODY_SPEAKING_DESCRIPTOR);
	if (firstName && speakers.length === 1) speakerLine = firstName;
	else if (firstName)
		speakerLine = i18n._(STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR, {name: firstName, count: speakers.length - 1});
	const channelName = channel.name ?? '';
	const dismissLabel = i18n._(STAGE_LIVE_CARD_DISMISS_DESCRIPTOR);
	const openStage = () => NavigationCommands.selectChannel(guildId ?? undefined, channel.id);
	const listenIn = () => {
		startConnection({skipConfirm: true});
		openStage();
	};
	return (
		<section className={styles.card} aria-label={instance.topic} data-flx="app.stage-live-card.card">
			<div className={styles.liveRow} data-flx="app.stage-live-card.live-row">
				<span className={styles.live} data-flx="app.stage-live-card.live">
					<span className={styles.liveDot} aria-hidden={true} data-flx="app.stage-live-card.live-dot" />
					{i18n._(STAGE_LIVE_NOW_DESCRIPTOR)}
				</span>
				<Tooltip text={dismissLabel} data-flx="app.stage-live-card.dismiss-tooltip">
					<FocusRing offset={-2} data-flx="app.stage-live-card.dismiss-focus-ring">
						<button
							type="button"
							className={styles.dismiss}
							aria-label={dismissLabel}
							onClick={() => StageLiveCardDismissals.dismiss(instance.id)}
							data-flx="app.stage-live-card.dismiss.click"
						>
							<XIcon size={remFromPx(16)} weight="bold" data-flx="app.stage-live-card.x-icon" />
						</button>
					</FocusRing>
				</Tooltip>
			</div>
			<FocusRing offset={-2} data-flx="app.stage-live-card.topic-focus-ring">
				<button type="button" className={styles.topic} onClick={openStage} data-flx="app.stage-live-card.topic.click">
					{instance.topic}
				</button>
			</FocusRing>
			<p className={styles.meta} data-flx="app.stage-live-card.meta">
				<ChannelIcon channel={channel} className={styles.metaIcon} data-flx="app.stage-live-card.channel-icon" />
				<span className={styles.channelName} title={channelName} data-flx="app.stage-live-card.channel-name">
					{channelName}
				</span>
				<span className={styles.separator} aria-hidden={true} data-flx="app.stage-live-card.separator" />
				<HeadphonesIcon
					className={styles.metaIcon}
					weight="fill"
					aria-hidden={true}
					data-flx="app.stage-live-card.headphones-icon"
				/>
				<span className={styles.audience} data-flx="app.stage-live-card.audience">
					{i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: counts.listeners})}
				</span>
			</p>
			<p className={styles.speakers} data-flx="app.stage-live-card.speakers">
				{speakers.length > 0 && (
					<span className={styles.avatars} aria-hidden={true} data-flx="app.stage-live-card.avatars">
						{speakers.slice(0, SPEAKER_AVATAR_LIMIT).map((entry) => (
							<span key={entry.connectionId} className={styles.avatar} data-flx="app.stage-live-card.avatar-item">
								<Avatar
									user={entry.user}
									size={20}
									guildId={guildId ?? undefined}
									data-flx="app.stage-live-card.avatar"
								/>
							</span>
						))}
					</span>
				)}
				<span className={styles.speakerText} data-flx="app.stage-live-card.speaker-text">
					{speakerLine}
				</span>
			</p>
			<FocusRing offset={-2} data-flx="app.stage-live-card.listen-in-focus-ring">
				<button
					type="button"
					className={clsx(tokens.liveButton, styles.listenIn)}
					disabled={isPending || !Permission.can(Permissions.CONNECT, channel)}
					onClick={listenIn}
					data-flx="app.stage-live-card.button.listen-in"
				>
					{i18n._(STAGE_LISTEN_IN_DESCRIPTOR)}
				</button>
			</FocusRing>
		</section>
	);
});

export const StageLiveCard = observer(function StageLiveCard({guild}: {guild: Guild}) {
	useVoiceRuntimeVersion();
	if (!StageChannels.isGuildEnabled(guild.id)) return null;
	const stage = pickLiveStage(guild);
	if (!stage) return null;
	return (
		<StageLiveCardBody
			key={stage.instance.id}
			instance={stage.instance}
			channel={stage.channel}
			data-flx="app.stage-live-card.body"
		/>
	);
});
