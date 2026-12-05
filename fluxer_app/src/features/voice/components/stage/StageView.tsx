// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import Authentication from '@app/features/auth/state/Authentication';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import type {Channel} from '@app/features/channel/models/Channel';
import Permission from '@app/features/permissions/state/Permission';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {UNFOCUS_DESCRIPTOR} from '@app/features/ui/action_menu/items/voice_participant_menu_data/shared';
import {VoiceParticipantContextMenu} from '@app/features/ui/action_menu/VoiceParticipantContextMenu';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import {Scroller, type ScrollerHandle} from '@app/features/ui/components/Scroller';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import {UserProfilePopout} from '@app/features/user/components/popouts/UserProfilePopout';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import * as AvatarUtils from '@app/features/user/utils/AvatarUtils';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import * as VoiceCallLayoutCommands from '@app/features/voice/commands/VoiceCallLayoutCommands';
import {CALL_SURFACE_CLASS_NAME} from '@app/features/voice/components/CallSurface';
import {getPlaceholderAvatarColor} from '@app/features/voice/components/GetPlaceholderAvatarColor';
import {LazyCompactVoiceCallViewInner} from '@app/features/voice/components/LazyVoiceComponents';
import {StageInviteStrip, useStageSpeakerInvite} from '@app/features/voice/components/stage/StageInviteModal';
import inviteStyles from '@app/features/voice/components/stage/StageInviteModal.module.css';
import {
	buildStageRows,
	focusHeightFor,
	placeAudience,
	placeFocus,
	placeSpeaker,
	resolveStageLayoutMetrics,
	type StageLayoutMetrics,
	visibleAudienceRange,
} from '@app/features/voice/components/stage/StageLayout';
import tokens from '@app/features/voice/components/stage/StageTokens.module.css';
import {openStageTopicModal, openStartStageDraft} from '@app/features/voice/components/stage/StageTopicModal';
import styles from '@app/features/voice/components/stage/StageView.module.css';
import {type StreamTrackInfo, useStreamTrackInfo} from '@app/features/voice/components/useStreamTrackInfo';
import {
	useVoiceParticipantAvatarEntries,
	type VoiceParticipantAvatarEntry,
} from '@app/features/voice/components/VoiceParticipantAvatarList';
import {VoiceParticipantTile} from '@app/features/voice/components/VoiceParticipantTile';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {asVoiceTrackSource, VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import StageChannels, {
	buildStageAudienceRanges,
	type StageAudienceRow,
	useStageCounts,
} from '@app/features/voice/state/StageChannels';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StagePanel, {type StageSectionKind} from '@app/features/voice/state/StagePanel';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import VoiceCallLayout from '@app/features/voice/state/VoiceCallLayout';
import {
	AUDIENCE_HAND_LABEL_DESCRIPTOR,
	AUDIENCE_INVITED_LABEL_DESCRIPTOR,
	COLLAPSE_SECTION_DESCRIPTOR,
	EXPAND_SECTION_DESCRIPTOR,
	JOIN_AND_WAIT_DESCRIPTOR,
	JOIN_STAGE_CHANNEL_LABEL_DESCRIPTOR,
	JOIN_STAGE_DESCRIPTOR,
	JOIN_WITHOUT_STARTING_DESCRIPTION_DESCRIPTOR,
	JOIN_WITHOUT_STARTING_DESCRIPTOR,
	NOBODY_LISTENING_DESCRIPTOR,
	NOBODY_SPEAKING_DESCRIPTOR,
	SPEAKER_TILE_LABEL_DESCRIPTOR,
	SPEAKER_TILE_MUTED_LABEL_DESCRIPTOR,
	STAGE_AUDIENCE_COUNT_DESCRIPTOR,
	STAGE_AUDIENCE_HEADING_DESCRIPTOR,
	STAGE_CURRENTLY_SPEAKING_DESCRIPTOR,
	STAGE_ENDED_DESCRIPTOR,
	STAGE_ENDED_EMPTY_DESCRIPTOR,
	STAGE_MODERATOR_DESCRIPTOR,
	STAGE_NOT_STARTED_DESCRIPTOR,
	STAGE_PEOPLE_SPEAKING_DESCRIPTOR,
	STAGE_SPEAKERS_HEADING_DESCRIPTOR,
	STAGE_SPEAKING_COUNT_DESCRIPTOR,
	STAGE_WAITING_LISTENER_DESCRIPTOR,
	STAGE_WAITING_MANY_DESCRIPTOR,
	STAGE_WAITING_MODERATOR_DESCRIPTOR,
	STAGE_WAITING_ONE_DESCRIPTOR,
	STAGE_WAITING_TITLE_DESCRIPTOR,
	STAGE_WAITING_TWO_DESCRIPTOR,
	START_STAGE_DESCRIPTION_DESCRIPTOR,
	START_STAGE_DESCRIPTOR,
	WAITING_TO_START_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canModerateStage} from '@app/features/voice/utils/StageUtils';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {isStageModerator} from '@fluxer/constants/src/StageConstants';
import {useLingui} from '@lingui/react/macro';
import {
	isTrackReference,
	ParticipantContext,
	TrackRefContext,
	type TrackReferenceOrPlaceholder,
} from '@livekit/components-react';
import {
	BroadcastIcon,
	CaretDownIcon,
	CaretRightIcon,
	CornersInIcon,
	HandPalmIcon,
	HeadphonesIcon,
	MicrophoneIcon,
	MicrophoneSlashIcon,
	ShieldStarIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type {Participant} from 'livekit-client';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState} from 'react';

const SPEAKER_HEADING_PREVIEW_LIMIT = 10;
const NOTICE_HEIGHT = 56;
const MOBILE_NOTICE_HEIGHT = 96;
const START_PROMPT_RESERVE = 96;

type I18n = ReturnType<typeof useLingui>['i18n'];

function useStageSpeakers(channel: Channel): Array<VoiceParticipantAvatarEntry> {
	return useVoiceParticipantAvatarEntries({guildId: channel.guildId ?? null, channelId: channel.id});
}

function speakerName(entry: VoiceParticipantAvatarEntry, channel: Channel): string {
	return NicknameUtils.getNickname(entry.user, channel.guildId ?? undefined, channel.id);
}

function avatarColorStyle(user: User | null | undefined): React.CSSProperties | undefined {
	const color = getPlaceholderAvatarColor(user, null, '');
	if (color === '') return undefined;
	return {'--stage-avatar-color': color} as React.CSSProperties;
}

function formatCount(i18n: I18n, value: number): string {
	return new Intl.NumberFormat(i18n.locale).format(value);
}

function StageOption({
	icon,
	title,
	description,
	primary,
	disabled,
	onClick,
}: {
	icon: React.ReactNode;
	title: string;
	description: string;
	primary: boolean;
	disabled: boolean;
	onClick: () => void;
}) {
	return (
		<button
			type="button"
			className={styles.option}
			disabled={disabled}
			onClick={onClick}
			data-flx="voice.stage.stage-view.stage-option.option.click"
		>
			<span
				className={clsx(styles.optionDisc, primary && styles.optionDiscPrimary)}
				aria-hidden={true}
				data-flx="voice.stage.stage-view.stage-option.option-disc"
			>
				{icon}
			</span>
			<span className={styles.optionText} data-flx="voice.stage.stage-view.stage-option.option-text">
				<span className={styles.optionTitle} data-flx="voice.stage.stage-view.stage-option.option-title">
					{title}
				</span>
				<span className={styles.optionDescription} data-flx="voice.stage.stage-view.stage-option.option-description">
					{description}
				</span>
			</span>
			<CaretRightIcon
				size={remFromPx(20)}
				weight="bold"
				className={styles.optionCaret}
				aria-hidden={true}
				data-flx="voice.stage.stage-view.stage-option.caret-right-icon"
			/>
		</button>
	);
}

function StageDisc({channel, className}: {channel: Channel; className?: string}) {
	return (
		<span
			className={clsx(styles.stateDisc, className)}
			aria-hidden={true}
			data-flx="voice.stage.stage-view.stage-disc.state-disc"
		>
			<ChannelIcon
				channel={channel}
				className={styles.stateDiscIcon}
				data-flx="voice.stage.stage-view.stage-disc.icon"
			/>
		</span>
	);
}

const StartStageOption = observer(function StartStageOption({
	channel,
	onStart,
	disabled,
}: {
	channel: Channel;
	onStart?: () => void;
	disabled: boolean;
}) {
	const {i18n} = useLingui();
	return (
		<StageOption
			icon={
				<BroadcastIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-view.start-stage-option.broadcast-icon"
				/>
			}
			title={i18n._(START_STAGE_DESCRIPTOR)}
			description={i18n._(START_STAGE_DESCRIPTION_DESCRIPTOR)}
			primary={true}
			disabled={disabled}
			onClick={onStart ?? (() => openStageTopicModal(channel, 'start'))}
			data-flx="voice.stage.stage-view.start-stage-option.stage-option"
		/>
	);
});

const PREVIEW_TILE_LIMIT = 3;

const PreviewTiles = observer(function PreviewTiles({
	channel,
	speakers,
}: {
	channel: Channel;
	speakers: ReadonlyArray<VoiceParticipantAvatarEntry>;
}) {
	const {serverMuted} = useModeratorFlags(channel, speakers);
	const shown = speakers.slice(0, PREVIEW_TILE_LIMIT);
	const avatarSize = MobileLayout.isMobileLayout() ? 40 : 48;
	return (
		<div className={styles.previewTiles} aria-hidden={true} data-flx="voice.stage.stage-view.preview-tiles.tiles">
			{shown.length === 0 && (
				<span
					className={clsx(styles.previewTile, styles.previewTileEmpty)}
					style={{'--tile-offset': 0} as React.CSSProperties}
					data-flx="voice.stage.stage-view.preview-tiles.empty"
				>
					<StageDisc channel={channel} data-flx="voice.stage.stage-view.preview-tiles.stage-disc" />
				</span>
			)}
			{shown.map((entry, index) => {
				const muted = entry.selfMute || serverMuted.has(entry.connectionId);
				return (
					<span
						key={entry.connectionId}
						className={clsx(styles.previewTile, entry.speaking && styles.previewTileSpeaking)}
						style={
							{
								'--tile-offset': index - (shown.length - 1) / 2,
								...avatarColorStyle(entry.user),
							} as React.CSSProperties
						}
						data-flx="voice.stage.stage-view.preview-tiles.tile"
					>
						<Avatar
							user={entry.user}
							size={avatarSize}
							guildId={channel.guildId ?? undefined}
							data-flx="voice.stage.stage-view.preview-tiles.avatar"
						/>
						{muted && (
							<span
								className={clsx(styles.disc, styles.discMute, serverMuted.has(entry.connectionId) && styles.discDanger)}
								data-flx="voice.stage.stage-view.preview-tiles.mute"
							>
								<MicrophoneSlashIcon
									size={remFromPx(14)}
									weight="fill"
									data-flx="voice.stage.stage-view.preview-tiles.mic-off-icon"
								/>
							</span>
						)}
					</span>
				);
			})}
		</div>
	);
});

interface WaitingPerson {
	user: User;
	name: string;
}

const StageWaitingLine = observer(function StageWaitingLine({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? '';
	const speakers = useStageSpeakers(channel);
	const counts = useStageCounts(channel.guildId, channel.id);
	const audience = StageChannels.getAudienceView(channel.id);
	useEffect(() => {
		StageChannels.setAudienceRanges(channel.id, buildStageAudienceRanges(0, 1));
	}, [channel.id]);
	const selfId = Authentication.currentUserId;
	const selfListening = VoiceRuntime.channelId === channel.id && !speakers.some((entry) => entry.userId === selfId);
	const people: Array<WaitingPerson> = [];
	const seen = new Set<string>();
	if (selfId) seen.add(selfId);
	for (const entry of speakers) seen.add(entry.userId);
	for (const row of audience?.items.slice(0, 3) ?? []) {
		const user = row ? Users.getUser(row.userId) : null;
		if (!row || !user || seen.has(row.userId) || people.length === 2) continue;
		seen.add(row.userId);
		people.push({user, name: row.nick ?? NicknameUtils.getNickname(user, guildId || undefined, channel.id)});
	}
	const total = Math.max(counts.listeners - (selfListening ? 1 : 0), people.length);
	const [first, second] = people;
	let text = '';
	if (first && total === 1) text = i18n._(STAGE_WAITING_ONE_DESCRIPTOR, {name: first.name});
	else if (first && second && total === 2) {
		text = i18n._(STAGE_WAITING_TWO_DESCRIPTOR, {first: first.name, second: second.name});
	} else if (first && total > 1) text = i18n._(STAGE_WAITING_MANY_DESCRIPTOR, {name: first.name, count: total - 1});
	return (
		<p
			className={clsx(styles.waitingLine, !text && styles.reserved)}
			aria-live="polite"
			data-flx="voice.stage.stage-view.stage-waiting-line.line"
		>
			{people.length > 0 && (
				<span
					className={styles.waitingAvatars}
					aria-hidden={true}
					data-flx="voice.stage.stage-view.stage-waiting-line.avatar"
				>
					{people.map((person) => (
						<span
							key={person.user.id}
							className={styles.waitingAvatar}
							data-flx="voice.stage.stage-view.stage-waiting-line.avatar-item"
						>
							<Avatar
								user={person.user}
								size={20}
								guildId={guildId || undefined}
								data-flx="voice.stage.stage-view.stage-waiting-line.avatar-image"
							/>
						</span>
					))}
				</span>
			)}
			<span className={styles.waitingText} data-flx="voice.stage.stage-view.stage-waiting-line.text">
				{text}
			</span>
		</p>
	);
});

const StageWaiting = observer(function StageWaiting({
	channel,
	prejoin,
}: {
	channel: Channel;
	prejoin?: {onJoin: () => void; submitting: boolean};
}) {
	const {i18n} = useLingui();
	const moderator = prejoin != null && canModerateStage(channel);
	const locked = !Permission.can(Permissions.CONNECT, channel);
	const ended = prejoin != null && StageChannels.hasEnded(channel.id);
	const busy = prejoin?.submitting ?? false;
	let subtitle = '';
	if (moderator) subtitle = i18n._(STAGE_WAITING_MODERATOR_DESCRIPTOR);
	else if (prejoin && !ended) subtitle = i18n._(JOIN_AND_WAIT_DESCRIPTOR);
	else if (!ended) subtitle = i18n._(STAGE_WAITING_LISTENER_DESCRIPTOR);
	return (
		<div className={styles.waiting} data-stage-waiting="" data-flx="voice.stage.stage-view.stage-waiting.waiting">
			<div className={styles.waitingBox} data-flx="voice.stage.stage-view.stage-waiting.box">
				<h2 className={styles.waitingTitle} data-flx="voice.stage.stage-view.stage-waiting.title">
					{i18n._(ended ? STAGE_ENDED_DESCRIPTOR : STAGE_WAITING_TITLE_DESCRIPTOR)}
				</h2>
				<p className={styles.waitingSubtitle} data-flx="voice.stage.stage-view.stage-waiting.subtitle">
					{subtitle}
				</p>
				{moderator && prejoin && (
					<div className={styles.waitingOptions} data-flx="voice.stage.stage-view.stage-waiting.options">
						<StartStageOption
							channel={channel}
							onStart={() => openStartStageDraft(channel)}
							disabled={locked || busy}
							data-flx="voice.stage.stage-view.stage-waiting.start-stage-option"
						/>
						<StageOption
							icon={
								<MicrophoneIcon
									size={remFromPx(20)}
									weight="fill"
									data-flx="voice.stage.stage-view.stage-waiting.microphone-icon"
								/>
							}
							title={i18n._(JOIN_WITHOUT_STARTING_DESCRIPTOR)}
							description={i18n._(JOIN_WITHOUT_STARTING_DESCRIPTION_DESCRIPTOR)}
							primary={false}
							disabled={locked || busy}
							onClick={prejoin.onJoin}
							data-flx="voice.stage.stage-view.stage-waiting.continue-without-starting"
						/>
					</div>
				)}
				{!moderator && prejoin && !ended && (
					<div className={styles.waitingAction} data-flx="voice.stage.stage-view.stage-waiting.action">
						<button
							type="button"
							className={clsx(tokens.liveButton, styles.liveJoinButton)}
							disabled={locked || prejoin.submitting}
							onClick={prejoin.onJoin}
							aria-label={i18n._(JOIN_STAGE_CHANNEL_LABEL_DESCRIPTOR, {channel: channel.name ?? ''})}
							data-flx="voice.stage.stage-view.stage-waiting.button.join"
						>
							{i18n._(JOIN_STAGE_DESCRIPTOR)}
						</button>
					</div>
				)}
				<StageWaitingLine channel={channel} data-flx="voice.stage.stage-view.stage-waiting.line" />
			</div>
		</div>
	);
});

const StagePrejoin = observer(function StagePrejoin({
	channel,
	onJoin,
	submitting,
}: {
	channel: Channel;
	onJoin: () => void;
	submitting: boolean;
}) {
	const {i18n} = useLingui();
	const instance = StageStartDraft.hidesStage(channel.id) ? null : StageChannels.getInstance(channel.id);
	const speakers = useStageSpeakers(channel);
	const locked = !Permission.can(Permissions.CONNECT, channel);
	useEffect(() => {
		void LazyCompactVoiceCallViewInner.preload();
	}, []);
	if (!instance) {
		return (
			<div className={styles.prejoin} data-flx="voice.stage.stage-view.stage-prejoin.prejoin">
				<StageWaiting
					channel={channel}
					prejoin={{onJoin, submitting}}
					data-flx="voice.stage.stage-view.stage-prejoin.stage-waiting"
				/>
			</div>
		);
	}
	const [first] = speakers;
	let summary = i18n._(NOBODY_SPEAKING_DESCRIPTOR);
	if (first && speakers.length === 1) {
		summary = i18n._(STAGE_CURRENTLY_SPEAKING_DESCRIPTOR, {name: speakerName(first, channel)});
	} else if (first) {
		summary = i18n._(STAGE_PEOPLE_SPEAKING_DESCRIPTOR, {count: speakers.length});
	}
	return (
		<div className={styles.prejoin} data-flx="voice.stage.stage-view.stage-prejoin.prejoin">
			<div className={styles.stateBox} data-flx="voice.stage.stage-view.stage-prejoin.state-box">
				<PreviewTiles
					channel={channel}
					speakers={speakers}
					data-flx="voice.stage.stage-view.stage-prejoin.preview-tiles"
				/>
				<h2 className={styles.prejoinHeading} data-flx="voice.stage.stage-view.stage-prejoin.heading">
					{channel.name}
				</h2>
				<p className={styles.prejoinSummary} data-flx="voice.stage.stage-view.stage-prejoin.prejoin-summary">
					{summary}
				</p>
				<div className={styles.prejoinAction} data-flx="voice.stage.stage-view.stage-prejoin.prejoin-action">
					<button
						type="button"
						className={clsx(tokens.liveButton, styles.liveJoinButton)}
						disabled={locked || submitting}
						onClick={onJoin}
						aria-label={i18n._(JOIN_STAGE_CHANNEL_LABEL_DESCRIPTOR, {channel: channel.name ?? ''})}
						data-flx="voice.stage.stage-view.stage-prejoin.button.join"
					>
						{i18n._(JOIN_STAGE_DESCRIPTOR)}
					</button>
				</div>
			</div>
		</div>
	);
});

function ProfileTarget({
	user,
	guildId,
	label,
	className,
	onContextMenu,
	children,
}: {
	user: User;
	guildId: string;
	label: string;
	className: string;
	onContextMenu: (event: React.MouseEvent<HTMLElement>) => void;
	children: React.ReactNode;
}) {
	return (
		<Popout
			render={({popoutKey, onClose}) => (
				<UserProfilePopout
					popoutKey={popoutKey}
					user={user}
					isWebhook={false}
					guildId={guildId || undefined}
					onClose={onClose}
					data-flx="voice.stage.stage-view.profile-target.user-profile-popout"
				/>
			)}
			position="right-start"
			animationType="profile-slide"
			constrainHeight={false}
			freezePosition
			keepOpenOnTargetUnmount
			data-flx="voice.stage.stage-view.profile-target.popout"
		>
			<button
				type="button"
				className={className}
				aria-label={label}
				onContextMenu={onContextMenu}
				data-flx="voice.stage.stage-view.profile-target.button.context-menu"
			>
				{children}
			</button>
		</Popout>
	);
}

function ModeratorDisc() {
	const {i18n} = useLingui();
	return (
		<Tooltip text={i18n._(STAGE_MODERATOR_DESCRIPTOR)} data-flx="voice.stage.stage-view.moderator-disc.tooltip">
			<span
				className={clsx(styles.disc, styles.discModerator)}
				role="img"
				aria-label={i18n._(STAGE_MODERATOR_DESCRIPTOR)}
				data-flx="voice.stage.stage-view.moderator-disc.disc"
			>
				<ShieldStarIcon size={remFromPx(14)} weight="fill" data-flx="voice.stage.stage-view.moderator-disc.icon" />
			</span>
		</Tooltip>
	);
}

function ModeratorNameIcon() {
	const {i18n} = useLingui();
	return (
		<Tooltip text={i18n._(STAGE_MODERATOR_DESCRIPTOR)} data-flx="voice.stage.stage-view.moderator-name-icon.tooltip">
			<span
				className={styles.nameModerator}
				role="img"
				aria-label={i18n._(STAGE_MODERATOR_DESCRIPTOR)}
				data-flx="voice.stage.stage-view.moderator-name-icon.icon-wrap"
			>
				<ShieldStarIcon size={remFromPx(14)} weight="fill" data-flx="voice.stage.stage-view.moderator-name-icon.icon" />
			</span>
		</Tooltip>
	);
}

interface StageTileItem {
	readonly key: string;
	readonly entry: VoiceParticipantAvatarEntry;
	readonly track: TrackReferenceOrPlaceholder | null;
	readonly stream: boolean;
}

function buildStageTiles(
	speakers: ReadonlyArray<VoiceParticipantAvatarEntry>,
	tracks: ReadonlyArray<TrackReferenceOrPlaceholder>,
): Array<StageTileItem> {
	const cameras = new Map<string, TrackReferenceOrPlaceholder>();
	const screens = new Map<string, TrackReferenceOrPlaceholder>();
	for (const track of tracks) {
		const {connectionId} = parseVoiceParticipantIdentity(track.participant.identity);
		if (!connectionId) continue;
		const source = asVoiceTrackSource(track.source);
		if (source === VoiceTrackSource.ScreenShare && !screens.has(connectionId)) screens.set(connectionId, track);
		else if (source === VoiceTrackSource.Camera && !cameras.has(connectionId)) cameras.set(connectionId, track);
	}
	const items: Array<StageTileItem> = [];
	for (const entry of speakers) {
		items.push({key: entry.connectionId, entry, track: cameras.get(entry.connectionId) ?? null, stream: false});
		const screen = screens.get(entry.connectionId);
		if (screen) items.push({key: `${entry.connectionId}:stream`, entry, track: screen, stream: true});
	}
	return items;
}

function isFocusedTile(item: StageTileItem, identity: string | null, source: string | null): boolean {
	if (!item.track || !identity || item.track.participant.identity !== identity) return false;
	if (source == null) return item.stream;
	return asVoiceTrackSource(item.track.source) === source;
}

const DEFAULT_MEDIA_ASPECT = 16 / 9;

function mediaAspect(track: TrackReferenceOrPlaceholder | null, info: StreamTrackInfo | null): number {
	if (info) return info.width / info.height;
	const dimensions = track && isTrackReference(track) ? track.publication.dimensions : undefined;
	if (dimensions && dimensions.width > 0 && dimensions.height > 0) return dimensions.width / dimensions.height;
	return DEFAULT_MEDIA_ASPECT;
}

const StageMediaTile = observer(function StageMediaTile({
	channel,
	track,
	style,
	moderatorBadge,
	focused,
}: {
	channel: Channel;
	track: TrackReferenceOrPlaceholder;
	style: React.CSSProperties;
	moderatorBadge: boolean;
	focused: boolean;
}) {
	const {i18n} = useLingui();
	return (
		<div
			className={styles.mediaTile}
			style={style}
			data-stage-media-tile={focused ? 'focused' : 'grid'}
			data-flx="voice.stage.stage-view.stage-media-tile.tile"
		>
			<TrackRefContext.Provider value={track}>
				<ParticipantContext.Provider value={track.participant as Participant}>
					<VoiceParticipantTile
						guildId={channel.guildId ?? undefined}
						channelId={channel.id}
						isPinned={focused}
						nameBadge={
							moderatorBadge ? (
								<ModeratorNameIcon data-flx="voice.stage.stage-view.stage-media-tile.moderator-name-icon" />
							) : undefined
						}
						data-flx="voice.stage.stage-view.stage-media-tile.participant-tile"
					/>
				</ParticipantContext.Provider>
			</TrackRefContext.Provider>
			{focused && (
				<Tooltip text={i18n._(UNFOCUS_DESCRIPTOR)} data-flx="voice.stage.stage-view.stage-media-tile.unfocus-tooltip">
					<button
						type="button"
						className={styles.unfocusButton}
						aria-label={i18n._(UNFOCUS_DESCRIPTOR)}
						onClick={() => VoiceCallLayoutCommands.setPinnedParticipant(null)}
						data-flx="voice.stage.stage-view.stage-media-tile.button.unfocus"
					>
						<CornersInIcon
							size={remFromPx(18)}
							weight="fill"
							aria-hidden={true}
							data-flx="voice.stage.stage-view.stage-media-tile.corners-in-icon"
						/>
					</button>
				</Tooltip>
			)}
		</div>
	);
});

const SpeakerTile = observer(function SpeakerTile({
	channel,
	entry,
	style,
	moderatorBadge,
	moderatorMuted,
	avatarSize,
	compact,
}: {
	channel: Channel;
	entry: VoiceParticipantAvatarEntry;
	style: React.CSSProperties;
	moderatorBadge: boolean;
	moderatorMuted: boolean;
	avatarSize: number;
	compact: boolean;
}) {
	const {i18n} = useLingui();
	const name = speakerName(entry, channel);
	const guildId = channel.guildId ?? '';
	const muted = entry.selfMute || moderatorMuted;
	const label = i18n._(muted ? SPEAKER_TILE_MUTED_LABEL_DESCRIPTOR : SPEAKER_TILE_LABEL_DESCRIPTOR, {name});
	const handleContextMenu = useCallback(
		(event: React.MouseEvent<HTMLElement>) => {
			ContextMenuCommands.openFromEvent(event, ({onClose}) => (
				<VoiceParticipantContextMenu
					user={entry.user}
					participantName={name}
					onClose={onClose}
					guildId={guildId || undefined}
					connectionId={entry.connectionId}
					surface="participant-avatar-list"
					source={{kind: 'participant'}}
					data-flx="voice.stage.stage-view.handle-context-menu.voice-participant-context-menu"
				/>
			));
		},
		[entry.connectionId, entry.user, guildId, name],
	);
	const muteBadge = muted && (
		<span
			className={clsx(styles.nameMute, moderatorMuted && styles.discDanger)}
			aria-hidden={true}
			data-flx="voice.stage.stage-view.speaker-tile.mute"
		>
			<MicrophoneSlashIcon
				size={remFromPx(14)}
				weight="fill"
				data-flx="voice.stage.stage-view.speaker-tile.mic-off-icon"
			/>
		</span>
	);
	const discs = (
		<>
			{compact && moderatorBadge && <ModeratorDisc data-flx="voice.stage.stage-view.speaker-tile.moderator-disc" />}
			{compact && muted && (
				<span
					className={clsx(styles.disc, styles.discMute, moderatorMuted && styles.discDanger)}
					aria-hidden={true}
					data-flx="voice.stage.stage-view.speaker-tile.compact-mute"
				>
					<MicrophoneSlashIcon
						size={remFromPx(14)}
						weight="fill"
						data-flx="voice.stage.stage-view.speaker-tile.compact-mic-off-icon"
					/>
				</span>
			)}
		</>
	);
	return (
		<div
			className={clsx(styles.speaker, compact && styles.speakerCompact, entry.speaking && styles.speaking)}
			style={{...style, ...avatarColorStyle(entry.user)}}
			data-flx="voice.stage.stage-view.speaker-tile.speaker"
		>
			<ProfileTarget
				user={entry.user}
				guildId={guildId}
				label={label}
				className={styles.speakerButton}
				onContextMenu={handleContextMenu}
				data-flx="voice.stage.stage-view.speaker-tile.speaker-button.context-menu"
			>
				<span className={styles.speakerAvatar} data-flx="voice.stage.stage-view.speaker-tile.speaker-avatar">
					<Avatar
						user={entry.user}
						size={avatarSize}
						guildId={guildId || undefined}
						data-flx="voice.stage.stage-view.speaker-tile.avatar"
					/>
					{compact && discs}
				</span>
				<span className={styles.speakerName} data-flx="voice.stage.stage-view.speaker-tile.speaker-name">
					{!compact && moderatorBadge && (
						<ModeratorNameIcon data-flx="voice.stage.stage-view.speaker-tile.moderator-name-icon" />
					)}
					{!compact && muteBadge}
					<span className={styles.speakerNameText} data-flx="voice.stage.stage-view.speaker-tile.speaker-name-text">
						{name}
					</span>
				</span>
			</ProfileTarget>
			{!compact && discs}
		</div>
	);
});

const AudienceCell = observer(function AudienceCell({
	channel,
	row,
	style,
}: {
	channel: Channel;
	row: StageAudienceRow;
	style: React.CSSProperties;
}) {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? '';
	const user = Users.getUser(row.userId);
	const name = user ? (row.nick ?? NicknameUtils.getNickname(user, guildId || undefined, channel.id)) : '';
	const raised = row.role === 'requesting';
	const invited = row.role === 'invited';
	const avatarUrl = row.memberAvatar
		? AvatarUtils.getGuildMemberAvatarURL({
				guildId,
				userId: row.userId,
				avatar: user?.avatar ?? null,
				memberAvatar: row.memberAvatar,
			})
		: undefined;
	const handleContextMenu = useCallback(
		(event: React.MouseEvent<HTMLElement>) => {
			if (!user) return;
			ContextMenuCommands.openFromEvent(event, ({onClose}) => (
				<VoiceParticipantContextMenu
					user={user}
					participantName={name}
					onClose={onClose}
					guildId={guildId || undefined}
					surface="participant-avatar-list"
					source={{kind: 'participant'}}
					stageTarget={{channelId: channel.id, role: row.role}}
					data-flx="voice.stage.stage-view.handle-context-menu.voice-participant-context-menu--2"
				/>
			));
		},
		[channel.id, guildId, name, row.role, user],
	);
	if (!user) {
		return <AudienceSkeleton style={style} data-flx="voice.stage.stage-view.audience-cell.audience-skeleton" />;
	}
	let label = name;
	if (raised) label = i18n._(AUDIENCE_HAND_LABEL_DESCRIPTOR, {name});
	else if (invited) label = i18n._(AUDIENCE_INVITED_LABEL_DESCRIPTOR, {name});
	return (
		<div className={styles.audience} style={style} data-flx="voice.stage.stage-view.audience-cell.audience">
			<ProfileTarget
				user={user}
				guildId={guildId}
				label={label}
				className={styles.audienceButton}
				onContextMenu={handleContextMenu}
				data-flx="voice.stage.stage-view.audience-cell.audience-button.context-menu"
			>
				<span className={styles.audienceAvatar} data-flx="voice.stage.stage-view.audience-cell.audience-avatar">
					<Avatar
						user={user}
						size={64}
						guildId={guildId || undefined}
						avatarUrl={avatarUrl}
						data-flx="voice.stage.stage-view.audience-cell.avatar"
					/>
					{(raised || invited) && (
						<span
							className={clsx(styles.handBadge, invited && styles.handBadgeInvited)}
							aria-hidden={true}
							data-flx="voice.stage.stage-view.audience-cell.hand-badge"
						>
							{invited ? (
								<MicrophoneIcon
									size={remFromPx(12)}
									weight="fill"
									data-flx="voice.stage.stage-view.audience-cell.invited-microphone-icon"
								/>
							) : (
								<HandPalmIcon
									size={remFromPx(12)}
									weight="fill"
									data-flx="voice.stage.stage-view.audience-cell.hand-palm-icon"
								/>
							)}
						</span>
					)}
				</span>
				<span className={styles.audienceName} data-flx="voice.stage.stage-view.audience-cell.audience-name">
					{name}
				</span>
			</ProfileTarget>
		</div>
	);
});

function AudienceSkeleton({style}: {style: React.CSSProperties}) {
	return (
		<div
			className={clsx(styles.audience, styles.skeleton)}
			style={style}
			aria-hidden={true}
			data-flx="voice.stage.stage-view.audience-skeleton.audience"
		>
			<span className={styles.skeletonAvatar} data-flx="voice.stage.stage-view.audience-skeleton.skeleton-avatar" />
			<span className={styles.skeletonName} data-flx="voice.stage.stage-view.audience-skeleton.skeleton-name" />
		</div>
	);
}

const COMPACT_SPEAKER_AVATAR = 64;

function speakerAvatarSize(tileHeight: number): number {
	if (tileHeight >= 320) return 128;
	if (tileHeight >= 160) return 96;
	if (tileHeight >= 136) return 80;
	if (tileHeight >= 104) return 64;
	return 48;
}

function placementStyle(placement: {x: number; y: number; width: number; height: number}): React.CSSProperties {
	const x = document.documentElement.dir === 'rtl' ? -placement.x : placement.x;
	return {
		transform: `translate(${remFromPx(x)}, ${remFromPx(placement.y)})`,
		width: remFromPx(placement.width),
		height: remFromPx(placement.height),
		'--stage-tile-width': remFromPx(placement.width),
		'--stage-tile-height': remFromPx(placement.height),
	} as React.CSSProperties;
}

function useElementSize(ref: React.RefObject<HTMLElement | null>): {width: number; height: number} {
	const [size, setSize] = useState({width: 0, height: 0});
	useLayoutEffect(() => {
		const node = ref.current;
		if (!node) return;
		const measure = () => {
			const rect = node.getBoundingClientRect();
			setSize((previous) =>
				previous.width === Math.round(rect.width) && previous.height === Math.round(rect.height)
					? previous
					: {width: Math.round(rect.width), height: Math.round(rect.height)},
			);
		};
		measure();
		const observer = new ResizeObserver(measure);
		observer.observe(node);
		return () => observer.disconnect();
	}, [ref]);
	return size;
}

function useModeratorFlags(channel: Channel, speakers: ReadonlyArray<VoiceParticipantAvatarEntry>) {
	useVoiceRuntimeVersion();
	const states = VoiceRuntime.getAllVoiceStatesInChannel(channel.guildId ?? '', channel.id);
	const moderators = new Set<string>();
	const serverMuted = new Set<string>();
	const record = channel.toJSON();
	for (const entry of speakers) {
		if (isStageModerator(PermissionUtils.computePermissions(entry.userId, record))) moderators.add(entry.userId);
		if (states[entry.connectionId]?.mute) serverMuted.add(entry.connectionId);
	}
	return {moderators, serverMuted};
}

const SectionHeading = observer(function SectionHeading({
	channel,
	section,
	label,
	count,
	style,
	preview,
}: {
	channel: Channel;
	section: StageSectionKind;
	label: string;
	count: string;
	style: React.CSSProperties;
	preview?: React.ReactNode;
}) {
	const {i18n} = useLingui();
	const collapsed = StagePanel.isCollapsed(channel.id, section);
	return (
		<h3 className={styles.sectionHeading} style={style} data-flx="voice.stage.stage-view.section-heading.heading">
			<button
				type="button"
				className={styles.sectionButton}
				aria-expanded={!collapsed}
				aria-label={i18n._(collapsed ? EXPAND_SECTION_DESCRIPTOR : COLLAPSE_SECTION_DESCRIPTOR, {section: label})}
				onClick={() => StagePanel.toggleSection(channel.id, section)}
				data-flx="voice.stage.stage-view.section-heading.button.toggle"
			>
				<span className={styles.sectionLabel} data-flx="voice.stage.stage-view.section-heading.label">
					{label}
				</span>
				<span className={styles.sectionCount} data-flx="voice.stage.stage-view.section-heading.count">
					{count}
				</span>
				<span
					className={styles.sectionPreview}
					aria-hidden={true}
					data-flx="voice.stage.stage-view.section-heading.preview"
				>
					{collapsed ? preview : null}
				</span>
				<CaretDownIcon
					size={remFromPx(20)}
					weight="bold"
					className={clsx(styles.sectionCaret, collapsed && styles.sectionCaretCollapsed)}
					aria-hidden={true}
					data-flx="voice.stage.stage-view.section-heading.caret-down-icon"
				/>
			</button>
		</h3>
	);
});

function SpeakerPreview({channel, speakers}: {channel: Channel; speakers: ReadonlyArray<VoiceParticipantAvatarEntry>}) {
	return (
		<>
			{speakers.slice(0, SPEAKER_HEADING_PREVIEW_LIMIT).map((entry) => (
				<span
					key={entry.connectionId}
					className={styles.previewAvatar}
					data-flx="voice.stage.stage-view.speaker-preview.avatar-item"
				>
					<Avatar
						user={entry.user}
						size={24}
						guildId={channel.guildId ?? undefined}
						data-flx="voice.stage.stage-view.speaker-preview.avatar"
					/>
				</span>
			))}
		</>
	);
}

const StageCountsLine = observer(function StageCountsLine({
	channel,
	reserved = false,
}: {
	channel: Channel;
	reserved?: boolean;
}) {
	const {i18n} = useLingui();
	const counts = useStageCounts(channel.guildId, channel.id);
	return (
		<p
			className={clsx(styles.countsLine, reserved && styles.reserved)}
			aria-hidden={reserved || undefined}
			data-flx="voice.stage.stage-view.stage-counts-line.counts"
		>
			<span className={styles.countsItem} data-flx="voice.stage.stage-view.stage-counts-line.speaking">
				<MicrophoneIcon
					size={remFromPx(16)}
					weight="fill"
					aria-hidden={true}
					data-flx="voice.stage.stage-view.stage-counts-line.microphone-icon"
				/>
				{i18n._(STAGE_SPEAKING_COUNT_DESCRIPTOR, {count: counts.speakers})}
			</span>
			{counts.listeners > 0 && (
				<span className={styles.countsItem} data-flx="voice.stage.stage-view.stage-counts-line.audience">
					<HeadphonesIcon
						size={remFromPx(16)}
						weight="fill"
						aria-hidden={true}
						data-flx="voice.stage.stage-view.stage-counts-line.headphones-icon"
					/>
					{i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: counts.listeners})}
				</span>
			)}
		</p>
	);
});

const StageTitle = observer(function StageTitle({
	channel,
	className,
	style,
	containerRef,
}: {
	channel: Channel;
	className?: string;
	style?: React.CSSProperties;
	containerRef?: React.Ref<HTMLDivElement>;
}) {
	const {i18n} = useLingui();
	const instance = StageChannels.getShownInstance(channel.id);
	const headingRef = useRef<HTMLHeadingElement>(null);
	const [clamped, setClamped] = useState(false);
	let text = i18n._(STAGE_NOT_STARTED_DESCRIPTOR);
	if (instance) text = instance.topic;
	else if (StageChannels.hasEnded(channel.id)) text = i18n._(STAGE_ENDED_DESCRIPTOR);
	const measure = () => {
		const node = headingRef.current;
		if (node) setClamped(node.scrollHeight > node.clientHeight + 1);
	};
	return (
		<div
			ref={containerRef}
			className={clsx(styles.title, className)}
			style={style}
			data-flx="voice.stage.stage-view.stage-title.title"
		>
			<Tooltip text={clamped ? text : ''} data-flx="voice.stage.stage-view.stage-title.tooltip">
				<h2
					ref={headingRef}
					className={styles.titleText}
					onMouseEnter={measure}
					onFocus={measure}
					data-flx="voice.stage.stage-view.stage-title.heading"
				>
					{text}
				</h2>
			</Tooltip>
			<StageCountsLine channel={channel} reserved={!instance} data-flx="voice.stage.stage-view.stage-title.counts" />
		</div>
	);
});

const StartPrompt = observer(function StartPrompt({channel}: {channel: Channel}) {
	return (
		<div
			className={styles.startPrompt}
			data-stage-start-prompt=""
			data-flx="voice.stage.stage-view.start-prompt.prompt"
		>
			<div className={styles.startPromptBox} data-flx="voice.stage.stage-view.start-prompt.box">
				<StartStageOption
					channel={channel}
					disabled={false}
					data-flx="voice.stage.stage-view.start-prompt.start-stage-option"
				/>
			</div>
		</div>
	);
});

const NO_TRACKS: ReadonlyArray<TrackReferenceOrPlaceholder> = [];

const StageBody = observer(function StageBody({
	channel,
	tracks = NO_TRACKS,
}: {
	channel: Channel;
	tracks?: ReadonlyArray<TrackReferenceOrPlaceholder>;
}) {
	const {i18n} = useLingui();
	useVoiceRuntimeVersion();
	const scrollerRef = useRef<ScrollerHandle>(null);
	const frameRef = useRef<HTMLDivElement>(null);
	const frameSize = useElementSize(frameRef);
	const [scrollOffset, setScrollOffset] = useState(0);
	const zoomLevel = Accessibility.zoomLevel;
	const remScale = getAppRemScale();
	const width = frameSize.width / remScale;
	const viewportHeight = frameSize.height / remScale;
	const mobile = MobileLayout.isMobileLayout();
	const speakers = useStageSpeakers(channel);
	const tiles = useMemo(() => buildStageTiles(speakers, tracks), [speakers, tracks]);
	const pinnedIdentity = VoiceCallLayout.pinnedParticipantIdentity;
	const pinnedSource = VoiceCallLayout.pinnedParticipantSource;
	const focusedTile = tiles.find((item) => isFocusedTile(item, pinnedIdentity, pinnedSource)) ?? null;
	const gridTiles = focusedTile ? tiles.filter((item) => item !== focusedTile) : tiles;
	const focused = focusedTile !== null;
	const focusedTrackInfo = useStreamTrackInfo(focusedTile?.track ?? null);
	const focusAspect = mediaAspect(focusedTile?.track ?? null, focusedTrackInfo);
	const compact = mobile && !tiles.some((item) => item.track !== null);
	const panelOpen = StagePanel.get(channel.id) !== null;
	const titleRef = useRef<HTMLDivElement>(null);
	const titleSize = useElementSize(titleRef);
	const titleHeight = titleSize.height > 0 ? Math.ceil(titleSize.height / remScale) : null;
	const metrics: StageLayoutMetrics = useMemo(
		() =>
			resolveStageLayoutMetrics(width, mobile, gridTiles.length, panelOpen, titleHeight, {
				compact,
				focused,
				viewportHeight,
			}),
		[width, mobile, gridTiles.length, panelOpen, titleHeight, compact, focused, viewportHeight, zoomLevel],
	);
	const instance = StageChannels.getShownInstance(channel.id);
	const stageCounts = useStageCounts(channel.guildId, channel.id);
	const audience = StageChannels.getAudienceView(channel.id);
	const moderator = canModerateStage(channel);
	const localState = VoiceRuntime.getCurrentUserVoiceState(channel.guildId);
	const connected = localState?.channel_id === channel.id;
	const {moderators, serverMuted} = useModeratorFlags(channel, speakers);
	const loaded = audience?.loaded ?? false;
	const count = loaded
		? (audience?.count ?? 0)
		: Math.max(stageCounts.listeners, audience?.count ?? 0, metrics.audienceColumns);
	const invited = useStageSpeakerInvite(channel.id) !== null;
	let noticeHeight = 0;
	if (invited) noticeHeight = mobile ? MOBILE_NOTICE_HEIGHT : NOTICE_HEIGHT;
	const startPrompt = !instance && moderator && connected;
	const bottomReserve = startPrompt ? START_PROMPT_RESERVE : 0;
	const focusHeight = focused ? focusHeightFor(metrics, viewportHeight, noticeHeight) : 0;
	const speakersOpen = !StagePanel.isCollapsed(channel.id, 'speakers');
	const audienceOpen = !StagePanel.isCollapsed(channel.id, 'audience');
	const {rows, height} = useMemo(
		() =>
			buildStageRows(
				metrics,
				focusHeight,
				gridTiles.length,
				count,
				{speakersOpen, audienceOpen},
				noticeHeight,
				bottomReserve,
			),
		[metrics, focusHeight, gridTiles.length, count, speakersOpen, audienceOpen, noticeHeight, bottomReserve],
	);
	const speakerTop = rows.find((row) => row.kind === 'speaker-row' || row.kind === 'speaker-empty')?.top ?? 0;
	const audienceRow = rows.find((row) => row.kind === 'audience-row');
	const audienceTop = audienceRow?.top ?? 0;
	const rangeForOffset = (offset: number): [number, number] =>
		audienceRow ? visibleAudienceRange(metrics, audienceTop, offset / remScale, viewportHeight, count) : [0, -1];
	const [firstVisible, lastVisible] = rangeForOffset(scrollOffset);
	const rangeForOffsetRef = useRef(rangeForOffset);
	useEffect(() => {
		StageChannels.setAudienceRanges(
			channel.id,
			buildStageAudienceRanges(Math.max(0, firstVisible), Math.max(0, lastVisible)),
		);
	}, [channel.id, firstVisible, lastVisible]);
	const handleScroll = useCallback(() => {
		const node = scrollerRef.current?.getViewportElement();
		if (!node) return;
		const next = node.scrollTop;
		frameRef.current?.toggleAttribute('data-fade-top', next > 0);
		frameRef.current?.toggleAttribute('data-fade-bottom', next + node.clientHeight < node.scrollHeight - 1);
		setScrollOffset((previous) => {
			const [previousFirst, previousLast] = rangeForOffsetRef.current(previous);
			const [nextFirst, nextLast] = rangeForOffsetRef.current(next);
			return previousFirst === nextFirst && previousLast === nextLast ? previous : next;
		});
	}, []);
	useLayoutEffect(() => {
		rangeForOffsetRef.current = rangeForOffset;
		handleScroll();
	});
	const cells: Array<React.ReactNode> = [];
	for (let index = firstVisible; index <= lastVisible; index++) {
		const row = audience?.items[index] ?? null;
		const style = placementStyle(placeAudience(metrics, audienceTop, index));
		cells.push(
			row ? (
				<AudienceCell
					key={row.connectionId}
					channel={channel}
					row={row}
					style={style}
					data-flx="voice.stage.stage-view.stage-body.audience-cell"
				/>
			) : (
				<AudienceSkeleton
					key={`skeleton-${index}`}
					style={style}
					data-flx="voice.stage.stage-view.stage-body.audience-skeleton"
				/>
			),
		);
	}
	let speakerEmptyDescriptor = WAITING_TO_START_DESCRIPTOR;
	if (instance) speakerEmptyDescriptor = NOBODY_SPEAKING_DESCRIPTOR;
	else if (StageChannels.hasEnded(channel.id)) speakerEmptyDescriptor = STAGE_ENDED_EMPTY_DESCRIPTOR;
	const speakerEmptyText = i18n._(speakerEmptyDescriptor);
	const contentStyle = {'--stage-gutter': remFromPx(metrics.padding)} as React.CSSProperties;
	const placedTiles: Array<{item: StageTileItem; style: React.CSSProperties; focused: boolean}> = [];
	if (focusedTile) {
		placedTiles.push({
			item: focusedTile,
			style: placementStyle(placeFocus(metrics, focusHeight, noticeHeight, focusAspect)),
			focused: true,
		});
	}
	if (speakersOpen) {
		gridTiles.forEach((item, index) => {
			placedTiles.push({
				item,
				style: placementStyle(placeSpeaker(metrics, speakerTop, index, gridTiles.length)),
				focused: false,
			});
		});
	}
	return (
		<div
			ref={frameRef}
			className={styles.bodyFrame}
			style={contentStyle}
			data-flx="voice.stage.stage-view.stage-body.body-frame"
		>
			<Scroller
				ref={scrollerRef}
				className={styles.body}
				onScroll={handleScroll}
				fade={false}
				data-flx="voice.stage.stage-view.stage-body.body"
			>
				<div
					className={styles.canvas}
					style={{height: remFromPx(height)}}
					data-flx="voice.stage.stage-view.stage-body.canvas"
				>
					{rows.map((row) => {
						const style = {transform: `translateY(${remFromPx(row.top)})`, height: remFromPx(row.height)};
						if (row.kind === 'title') {
							return (
								<StageTitle
									key={row.key}
									channel={channel}
									className={styles.titleRow}
									style={{transform: style.transform}}
									containerRef={titleRef}
									data-flx="voice.stage.stage-view.stage-body.stage-title"
								/>
							);
						}
						if (row.kind === 'speakers-heading') {
							return (
								<SectionHeading
									key={row.key}
									channel={channel}
									section="speakers"
									label={i18n._(STAGE_SPEAKERS_HEADING_DESCRIPTOR)}
									count={formatCount(i18n, stageCounts.speakers)}
									preview={
										<SpeakerPreview
											channel={channel}
											speakers={speakers}
											data-flx="voice.stage.stage-view.stage-body.speaker-preview"
										/>
									}
									style={style}
									data-flx="voice.stage.stage-view.stage-body.speakers-heading"
								/>
							);
						}
						if (row.kind === 'audience-heading') {
							return (
								<SectionHeading
									key={row.key}
									channel={channel}
									section="audience"
									label={i18n._(STAGE_AUDIENCE_HEADING_DESCRIPTOR)}
									count={formatCount(i18n, stageCounts.listeners)}
									style={style}
									data-flx="voice.stage.stage-view.stage-body.audience-heading"
								/>
							);
						}
						if (row.kind === 'notice') {
							return (
								<StageInviteStrip
									key={row.key}
									channelId={channel.id}
									style={style}
									className={mobile ? inviteStyles.stripMobile : undefined}
									data-flx="voice.stage.stage-view.stage-body.stage-invite-strip"
								/>
							);
						}
						if (row.kind === 'speaker-empty') {
							return (
								<p
									key={row.key}
									className={styles.emptyRow}
									style={style}
									data-flx="voice.stage.stage-view.stage-body.empty-row"
								>
									{speakerEmptyText}
								</p>
							);
						}
						if (row.kind === 'audience-row' && loaded && count === 0) {
							return (
								<p
									key={row.key}
									className={clsx(styles.emptyRow, styles.emptyRowStart)}
									style={style}
									data-flx="voice.stage.stage-view.stage-body.empty-row--2"
								>
									{i18n._(NOBODY_LISTENING_DESCRIPTOR)}
								</p>
							);
						}
						return null;
					})}
					{placedTiles.map(({item, style, focused: isFocused}) =>
						item.track ? (
							<StageMediaTile
								key={item.key}
								channel={channel}
								track={item.track}
								style={style}
								moderatorBadge={!item.stream && moderators.has(item.entry.userId)}
								focused={isFocused}
								data-flx="voice.stage.stage-view.stage-body.stage-media-tile"
							/>
						) : (
							<SpeakerTile
								key={item.key}
								channel={channel}
								entry={item.entry}
								moderatorBadge={moderators.has(item.entry.userId)}
								moderatorMuted={serverMuted.has(item.entry.connectionId)}
								avatarSize={metrics.compact ? COMPACT_SPEAKER_AVATAR : speakerAvatarSize(metrics.speakerHeight)}
								compact={metrics.compact}
								style={style}
								data-flx="voice.stage.stage-view.stage-body.speaker-tile"
							/>
						),
					)}
					{cells}
				</div>
			</Scroller>
			{startPrompt && <StartPrompt channel={channel} data-flx="voice.stage.stage-view.stage-body.start-prompt" />}
		</div>
	);
});

export const StageView = observer(function StageView({
	channel,
	tracks,
	prejoin,
}: {
	channel: Channel;
	tracks?: ReadonlyArray<TrackReferenceOrPlaceholder>;
	prejoin?: {onJoin: () => void; submitting: boolean};
}) {
	const mobile = MobileLayout.isMobileLayout();
	useVoiceRuntimeVersion();
	const localState = prejoin ? null : VoiceRuntime.getCurrentUserVoiceState(channel.guildId);
	const localRole = StageOptimisticRoles.roleOf(localState?.channel_id === channel.id ? localState : null);
	const waiting =
		!prejoin && !StageChannels.getShownInstance(channel.id) && localRole !== 'speaker' && !canModerateStage(channel);
	let content: React.ReactNode;
	if (prejoin) {
		content = (
			<StagePrejoin
				channel={channel}
				onJoin={prejoin.onJoin}
				submitting={prejoin.submitting}
				data-flx="voice.stage.stage-view.stage-prejoin"
			/>
		);
	} else if (waiting) {
		content = <StageWaiting channel={channel} data-flx="voice.stage.stage-view.stage-waiting" />;
	} else {
		content = <StageBody channel={channel} tracks={tracks} data-flx="voice.stage.stage-view.stage-body" />;
	}
	return (
		<div
			className={clsx(CALL_SURFACE_CLASS_NAME, styles.stage, mobile && styles.stageMobile)}
			data-stage-view
			data-flx="voice.stage.stage-view.stage"
		>
			{content}
		</div>
	);
});
