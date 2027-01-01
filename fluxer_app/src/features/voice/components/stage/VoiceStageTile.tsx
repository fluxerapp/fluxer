// SPDX-License-Identifier: AGPL-3.0-or-later

import GuildMembers from '@app/features/member/state/GuildMembers';
import {Avatar} from '@app/features/ui/components/Avatar';
import {HeadphonesSlashIcon} from '@app/features/ui/components/icons/HeadphonesSlashIcon';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {CallRingButton} from '@app/features/voice/components/CallRingButton';
import {getPlaceholderAvatarColor} from '@app/features/voice/components/GetPlaceholderAvatarColor';
import stageStyles from '@app/features/voice/components/stage/VoiceStage.module.css';
import voiceCallStyles from '@app/features/voice/components/VoiceCallView.module.css';
import tileStyles from '@app/features/voice/components/VoiceParticipantTile.module.css';
import {
	MUTED_DESCRIPTOR,
	TILE_AVATAR_BASE,
	TILE_AVATAR_MEDIA_SIZE,
	TILE_AVATAR_STYLE,
} from '@app/features/voice/components/voice_participant_tile/shared';
import {selectCallRecipientRinging, selectCallRingOffer} from '@app/features/voice/engine/CallStageRecipients';
import type {VoiceStageEntry} from '@app/features/voice/engine/VoiceStageModel';
import {
	getVoiceDeafenedStatusLabel,
	VOICE_MUTED_BY_MODERATORS_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {UNKNOWN_USER_DESCRIPTOR} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {DEFAULT_ACCENT_COLOR} from '@fluxer/constants/src/AppConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {MicrophoneSlashIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useId, useMemo} from 'react';

const RINGING_DESCRIPTOR = msg({
	message: 'Ringing',
	comment: 'Accessible description of a person in a call area who is being rung and has not answered yet.',
});

interface VoiceStageTileProps {
	entry: VoiceStageEntry;
	guildId: string | null;
	channelId: string;
}

export const VoiceStageTile = observer(function VoiceStageTile({entry, guildId, channelId}: VoiceStageTileProps) {
	const {i18n} = useLingui();
	const ringingId = useId();
	const user = Users.getUser(entry.userId);
	const ringing = entry.awaiting && guildId === null && selectCallRecipientRinging(channelId, entry.userId);
	const ringable = guildId === null && selectCallRingOffer(channelId, entry.awaiting, ringing);
	const member = guildId !== null && user ? GuildMembers.getMember(guildId, user.id) : null;
	const backgroundColor = useMemo(
		() =>
			`color-mix(in srgb, ${getPlaceholderAvatarColor(user, member, DEFAULT_ACCENT_COLOR)} 40%, var(--voice-surface-1, #151517))`,
		[user, member],
	);
	const voiceState = entry.voiceState;
	const moderatorMuted = voiceState?.mute === true;
	const muted = moderatorMuted || voiceState?.self_mute === true;
	const moderatorDeafened = voiceState?.deaf === true;
	const deafened = moderatorDeafened || voiceState?.self_deaf === true;
	const displayName =
		(user ? NicknameUtils.getNickname(user, guildId, channelId) : null) || i18n._(UNKNOWN_USER_DESCRIPTOR);
	return (
		<div
			className={clsx(voiceCallStyles.lkParticipantTile, 'lk-participant-tile')}
			data-speaking="false"
			data-video-muted="true"
			data-source="camera"
			data-tile-presentation="grid"
			data-voice-stage-tile={entry.key}
			data-voice-stage-awaiting={entry.awaiting ? 'true' : undefined}
			data-voice-stage-ringing={ringing ? 'true' : undefined}
			aria-describedby={ringing ? ringingId : undefined}
			data-flx="voice.stage.voice-stage-tile"
		>
			<div
				style={{backgroundColor}}
				className={voiceCallStyles.lkParticipantPlaceholder}
				data-flx="voice.stage.voice-stage-tile.placeholder"
			>
				{user && (
					<div
						className={clsx(tileStyles.tileAvatarRing, tileStyles.avatarRing, ringing && stageStyles.avatarRingRinging)}
						data-flx="voice.stage.voice-stage-tile.avatar-ring"
					>
						<Avatar
							user={user}
							size={TILE_AVATAR_BASE}
							mediaSize={TILE_AVATAR_MEDIA_SIZE}
							className={tileStyles.avatarFlexShrink}
							style={TILE_AVATAR_STYLE}
							guildId={guildId}
							data-flx="voice.stage.voice-stage-tile.avatar"
						/>
					</div>
				)}
				{ringable && (
					<CallRingButton
						channelId={channelId}
						userId={entry.userId}
						className={stageStyles.ringButton}
						data-flx="voice.stage.voice-stage-tile.call-ring-button"
					/>
				)}
			</div>
			<div className={voiceCallStyles.lkParticipantMetadata} data-flx="voice.stage.voice-stage-tile.metadata">
				<div
					className={voiceCallStyles.lkParticipantMetadataItem}
					data-flx="voice.stage.voice-stage-tile.metadata-item"
				>
					<div className={voiceCallStyles.lkParticipantIcons} data-flx="voice.stage.voice-stage-tile.icons">
						{muted && (
							<MicrophoneSlashIcon
								weight="fill"
								aria-label={i18n._(moderatorMuted ? VOICE_MUTED_BY_MODERATORS_DESCRIPTOR : MUTED_DESCRIPTOR)}
								className={moderatorMuted ? tileStyles.participantIconRed : tileStyles.participantIconMuted}
								data-flx="voice.stage.voice-stage-tile.muted-icon"
							/>
						)}
						{deafened && (
							<HeadphonesSlashIcon
								weight="fill"
								aria-label={getVoiceDeafenedStatusLabel(i18n, entry.isSelf)}
								className={moderatorDeafened ? tileStyles.participantIconRed : tileStyles.participantIconMuted}
								data-flx="voice.stage.voice-stage-tile.deafened-icon"
							/>
						)}
					</div>
					{ringing && (
						<span id={ringingId} className={stageStyles.srOnly} data-flx="voice.stage.voice-stage-tile.ringing">
							{i18n._(RINGING_DESCRIPTOR)}
						</span>
					)}
					<div className={voiceCallStyles.participantMetadataLabel} data-flx="voice.stage.voice-stage-tile.label">
						<span
							className={clsx(tileStyles.participantNameText, voiceCallStyles.participantName)}
							data-flx="voice.stage.voice-stage-tile.name"
						>
							{displayName}
						</span>
					</div>
				</div>
			</div>
		</div>
	);
});
