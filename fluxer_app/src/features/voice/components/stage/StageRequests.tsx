// SPDX-License-Identifier: AGPL-3.0-or-later

import * as ChannelCommands from '@app/features/channel/commands/ChannelCommands';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import Guilds from '@app/features/guild/state/Guilds';
import {CLOSE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import GuildMembers from '@app/features/member/state/GuildMembers';
import Permission from '@app/features/permissions/state/Permission';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {BottomSheet} from '@app/features/ui/bottom_sheet/BottomSheet';
import {Avatar} from '@app/features/ui/components/Avatar';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {MentionBadge} from '@app/features/ui/components/MentionBadge';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import styles from '@app/features/voice/components/stage/StageRequests.module.css';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StagePanel from '@app/features/voice/state/StagePanel';
import {
	ALLOW_REQUESTS_DESCRIPTOR,
	CANCEL_REQUEST_DESCRIPTOR,
	DISMISS_REQUEST_DESCRIPTOR,
	HIDE_REQUESTS_DESCRIPTOR,
	INVITE_SENT_DESCRIPTOR,
	INVITE_TO_SPEAK_DESCRIPTOR,
	NO_REQUESTS_DESCRIPTION_DESCRIPTOR,
	NO_REQUESTS_DESCRIPTOR,
	REQUESTS_TO_SPEAK_DESCRIPTOR,
	SHOW_REQUESTS_DESCRIPTOR,
	SPEAK_ON_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {HandPalmIcon, MicrophoneIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {action, observable, runInAction, when} from 'mobx';
import {observer} from 'mobx-react-lite';
import {useEffect, useState} from 'react';

interface StageRequest {
	readonly user: User;
	readonly requestedAt: number;
	readonly invited: boolean;
}

const ROW_ARM_MS = 1000;

export function useStageRequests(channel: Channel): Array<StageRequest> {
	useVoiceRuntimeVersion();
	const requests: Array<StageRequest> = [];
	const seen = new Set<string>();
	for (const voiceState of Object.values(VoiceRuntime.getAllVoiceStatesInChannel(channel.guildId ?? '', channel.id))) {
		if (!voiceState.user_id || seen.has(voiceState.user_id)) continue;
		const role = StageOptimisticRoles.roleOf(voiceState);
		if (role !== 'requesting' && role !== 'invited') continue;
		const user = Users.getUser(voiceState.user_id);
		if (!user) continue;
		seen.add(voiceState.user_id);
		requests.push({
			user,
			requestedAt: Date.parse(voiceState.request_to_speak_timestamp ?? '') || 0,
			invited: role === 'invited',
		});
	}
	return requests.sort(
		(left, right) => left.requestedAt - right.requestedAt || (BigInt(left.user.id) < BigInt(right.user.id) ? -1 : 1),
	);
}

function useRaisedHandCount(channel: Channel): number {
	return useStageRequests(channel).filter((request) => !request.invited).length;
}

function everyoneCanRequest(channel: Channel): boolean {
	const guildId = channel.guildId ?? '';
	const overwrite = channel.permissionOverwrites[guildId];
	if (overwrite && (overwrite.deny & Permissions.REQUEST_TO_SPEAK) !== 0n) return false;
	if (overwrite && (overwrite.allow & Permissions.REQUEST_TO_SPEAK) !== 0n) return true;
	const everyone = Guilds.getGuild(guildId)?.getRole(guildId);
	return everyone != null && (everyone.permissions & Permissions.REQUEST_TO_SPEAK) !== 0n;
}

function canEditRequestSetting(channel: Channel): boolean {
	return Permission.can(Permissions.MANAGE_CHANNELS, channel) && Permission.can(Permissions.MANAGE_ROLES, channel);
}

function requestSettingOverwrites(channel: Channel, allowed: boolean) {
	const guildId = channel.guildId ?? '';
	const overwrites = Object.values(channel.permissionOverwrites).map((overwrite) => overwrite.toJSON());
	const current = overwrites.find((overwrite) => overwrite.id === guildId);
	let allow = BigInt(current?.allow ?? '0');
	let deny = BigInt(current?.deny ?? '0');
	if (allowed) {
		allow |= Permissions.REQUEST_TO_SPEAK;
		deny &= ~Permissions.REQUEST_TO_SPEAK;
	} else {
		deny |= Permissions.REQUEST_TO_SPEAK;
		allow &= ~Permissions.REQUEST_TO_SPEAK;
	}
	const next = {id: guildId, type: 0 as const, allow: allow.toString(), deny: deny.toString()};
	const rest = overwrites
		.filter((overwrite) => overwrite.id !== guildId)
		.map((overwrite) => ({
			id: overwrite.id,
			type: overwrite.type === 1 ? (1 as const) : (0 as const),
			allow: String(overwrite.allow),
			deny: String(overwrite.deny),
		}));
	return [...rest, next];
}

interface RequestSettingIntent {
	readonly allowed: boolean;
	readonly generation: number;
}

const requestSettingIntents = observable.map<string, RequestSettingIntent>();
const requestSettingEchoWaiters = new Map<string, () => void>();
const requestSettingSenders = new Set<string>();
let requestSettingGeneration = 0;

function shownEveryoneCanRequest(channel: Channel): boolean {
	const intent = requestSettingIntents.get(channel.id);
	return intent ? intent.allowed : everyoneCanRequest(channel);
}

const dropRequestSettingIntent = action(function dropRequestSettingIntent(channelId: string, generation: number) {
	if (requestSettingIntents.get(channelId)?.generation !== generation) return;
	requestSettingIntents.delete(channelId);
});

function stopRequestSettingEchoWait(channelId: string): void {
	requestSettingEchoWaiters.get(channelId)?.();
	requestSettingEchoWaiters.delete(channelId);
}

function awaitRequestSettingEcho(channelId: string, intent: RequestSettingIntent): void {
	const dispose = when(
		() => {
			const channel = Channels.getChannel(channelId);
			return channel == null || everyoneCanRequest(channel) === intent.allowed;
		},
		() => {
			requestSettingEchoWaiters.delete(channelId);
			dropRequestSettingIntent(channelId, intent.generation);
		},
	);
	if (requestSettingIntents.get(channelId)?.generation === intent.generation) {
		requestSettingEchoWaiters.set(channelId, dispose);
	}
}

async function sendRequestSetting(channelId: string): Promise<void> {
	requestSettingSenders.add(channelId);
	try {
		for (;;) {
			const intent = requestSettingIntents.get(channelId);
			const channel = Channels.getChannel(channelId);
			if (!intent) return;
			if (!channel) {
				dropRequestSettingIntent(channelId, intent.generation);
				return;
			}
			let failure: {error: unknown} | null = null;
			try {
				await ChannelCommands.updatePermissionOverwrites(channelId, requestSettingOverwrites(channel, intent.allowed));
			} catch (error) {
				failure = {error};
			}
			const latest = requestSettingIntents.get(channelId);
			if (latest && latest.generation !== intent.generation) {
				if (failure || latest.allowed !== intent.allowed) continue;
				awaitRequestSettingEcho(channelId, latest);
				return;
			}
			if (failure) {
				dropRequestSettingIntent(channelId, intent.generation);
				StageCommands.showStageActionError(failure.error);
				return;
			}
			awaitRequestSettingEcho(channelId, intent);
			return;
		}
	} finally {
		requestSettingSenders.delete(channelId);
	}
}

function setEveryoneCanRequest(channel: Channel, allowed: boolean): void {
	stopRequestSettingEchoWait(channel.id);
	const generation = ++requestSettingGeneration;
	runInAction(() => requestSettingIntents.set(channel.id, {allowed, generation}));
	if (!requestSettingSenders.has(channel.id)) void sendRequestSetting(channel.id);
}

const RequestRow = observer(function RequestRow({channel, request}: {channel: Channel; request: StageRequest}) {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? '';
	const [pending, setPending] = useState(false);
	const [armed, setArmed] = useState(false);
	useEffect(() => {
		const timer = window.setTimeout(() => setArmed(true), ROW_ARM_MS);
		return () => window.clearTimeout(timer);
	}, []);
	const run = (action: () => Promise<unknown>) => {
		setPending(true);
		void action().finally(() => setPending(false));
	};
	const member = GuildMembers.getMember(guildId, request.user.id);
	const topRole = member?.getDisplayRoles()[0] ?? null;
	const own = request.user.id === Users.getCurrentUser()?.id;
	let inviteLabel = i18n._(request.invited ? INVITE_SENT_DESCRIPTOR : INVITE_TO_SPEAK_DESCRIPTOR);
	if (own && !request.invited) inviteLabel = i18n._(SPEAK_ON_STAGE_DESCRIPTOR);
	const dismissLabel = i18n._(own && !request.invited ? CANCEL_REQUEST_DESCRIPTOR : DISMISS_REQUEST_DESCRIPTOR);
	const invite = () =>
		own
			? StageCommands.speakOnStage(guildId, channel.id)
			: StageCommands.bringToStage(guildId, channel.id, request.user.id);
	const dismiss = () =>
		own
			? StageCommands.lowerHand(guildId, channel.id)
			: StageCommands.moveToAudience(guildId, channel.id, request.user.id);
	const locked = pending || !armed;
	return (
		<li className={styles.row} data-flx="voice.stage.stage-requests.request-row.row">
			<Avatar
				user={request.user}
				size={32}
				guildId={guildId || undefined}
				data-flx="voice.stage.stage-requests.request-row.avatar"
			/>
			<span className={styles.text} data-flx="voice.stage.stage-requests.request-row.text">
				<span
					className={styles.name}
					style={{color: member?.getColorString()}}
					data-flx="voice.stage.stage-requests.request-row.name"
				>
					{NicknameUtils.getNickname(request.user, guildId || undefined, channel.id)}
				</span>
				{request.invited ? (
					<span className={styles.role} data-flx="voice.stage.stage-requests.request-row.invite-sent">
						{inviteLabel}
					</span>
				) : (
					topRole && (
						<span className={styles.role} data-flx="voice.stage.stage-requests.request-row.role">
							{topRole.name}
						</span>
					)
				)}
			</span>
			<Tooltip text={inviteLabel} data-flx="voice.stage.stage-requests.request-row.tooltip">
				<button
					type="button"
					className={clsx(styles.action, styles.invite)}
					disabled={locked || request.invited}
					aria-label={inviteLabel}
					onClick={() => run(invite)}
					data-flx="voice.stage.stage-requests.request-row.invite.run"
				>
					<MicrophoneIcon
						size={remFromPx(16)}
						weight="fill"
						data-flx="voice.stage.stage-requests.request-row.invite-microphone-icon"
					/>
				</button>
			</Tooltip>
			<Tooltip text={dismissLabel} data-flx="voice.stage.stage-requests.request-row.tooltip--2">
				<button
					type="button"
					className={clsx(styles.action, styles.dismiss)}
					disabled={locked}
					aria-label={dismissLabel}
					onClick={() => run(dismiss)}
					data-flx="voice.stage.stage-requests.request-row.dismiss.run"
				>
					<XIcon size={remFromPx(16)} weight="bold" data-flx="voice.stage.stage-requests.request-row.x-icon" />
				</button>
			</Tooltip>
		</li>
	);
});

const StageRequestsBody = observer(function StageRequestsBody({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const requests = useStageRequests(channel);
	return (
		<div className={styles.listArea} data-flx="voice.stage.stage-requests.stage-requests-body.list-area">
			{canEditRequestSetting(channel) && (
				<>
					<div className={styles.setting} data-flx="voice.stage.stage-requests.stage-requests-body.setting">
						<Switch
							compact
							label={i18n._(ALLOW_REQUESTS_DESCRIPTOR)}
							value={shownEveryoneCanRequest(channel)}
							onChange={(value) => setEveryoneCanRequest(channel, value)}
							data-flx="voice.stage.stage-requests.stage-requests-body.switch"
						/>
					</div>
					<hr className={styles.rule} data-flx="voice.stage.stage-requests.stage-requests-body.rule" />
				</>
			)}
			{requests.length === 0 ? (
				<div className={styles.empty} data-flx="voice.stage.stage-requests.stage-requests-body.empty">
					<span
						className={styles.emptyDisc}
						aria-hidden={true}
						data-flx="voice.stage.stage-requests.stage-requests-body.empty-disc"
					>
						<HandPalmIcon
							size={remFromPx(32)}
							weight="fill"
							className={styles.emptyIcon}
							data-flx="voice.stage.stage-requests.stage-requests-body.empty-icon"
						/>
					</span>
					<p className={styles.emptyTitle} data-flx="voice.stage.stage-requests.stage-requests-body.empty-title">
						{i18n._(NO_REQUESTS_DESCRIPTOR)}
					</p>
					<p className={styles.emptyText} data-flx="voice.stage.stage-requests.stage-requests-body.empty-text">
						{i18n._(NO_REQUESTS_DESCRIPTION_DESCRIPTOR)}
					</p>
				</div>
			) : (
				<ul className={styles.list} data-flx="voice.stage.stage-requests.stage-requests-body.list">
					{requests.map((request) => (
						<RequestRow
							key={request.user.id}
							channel={channel}
							request={request}
							data-flx="voice.stage.stage-requests.stage-requests-body.request-row"
						/>
					))}
				</ul>
			)}
		</div>
	);
});

export const StageRequestsPanel = observer(function StageRequestsPanel({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const count = useStageRequests(channel).length;
	const closeLabel = i18n._(CLOSE_DESCRIPTOR);
	return (
		<section
			className={styles.panel}
			aria-label={i18n._(REQUESTS_TO_SPEAK_DESCRIPTOR)}
			data-flx="voice.stage.stage-requests.stage-requests-panel.panel"
		>
			<header className={styles.panelHeader} data-flx="voice.stage.stage-requests.stage-requests-panel.panel-header">
				<h2 className={styles.title} data-flx="voice.stage.stage-requests.stage-requests-panel.title">
					<HandPalmIcon
						size={remFromPx(20)}
						weight="fill"
						className={styles.titleIcon}
						aria-hidden={true}
						data-flx="voice.stage.stage-requests.stage-requests-panel.title-icon"
					/>
					<span className={styles.titleText} data-flx="voice.stage.stage-requests.stage-requests-panel.title-text">
						{i18n._(REQUESTS_TO_SPEAK_DESCRIPTOR)}
					</span>
					<span className={styles.count} data-flx="voice.stage.stage-requests.stage-requests-panel.count">
						{count}
					</span>
				</h2>
				<Tooltip text={closeLabel} position="bottom" data-flx="voice.stage.stage-requests.stage-requests-panel.tooltip">
					<button
						type="button"
						className={styles.close}
						aria-label={closeLabel}
						onClick={StagePanel.close}
						data-flx="voice.stage.stage-requests.stage-requests-panel.close"
					>
						<XIcon
							size={remFromPx(20)}
							weight="bold"
							data-flx="voice.stage.stage-requests.stage-requests-panel.x-icon"
						/>
					</button>
				</Tooltip>
			</header>
			<StageRequestsBody channel={channel} data-flx="voice.stage.stage-requests.stage-requests-panel.body" />
		</section>
	);
});

export const StageRequestsButton = observer(function StageRequestsButton({
	channel,
	className,
	iconSize,
}: {
	channel: Channel;
	className: string;
	iconSize: number;
}) {
	const {i18n} = useLingui();
	const count = useRaisedHandCount(channel);
	const mobile = MobileLayout.isMobileLayout();
	const [sheetOpen, setSheetOpen] = useState(false);
	const open = StagePanel.get(channel.id) === 'requests';
	const label = i18n._(REQUESTS_TO_SPEAK_DESCRIPTOR);
	const tooltip = mobile ? label : i18n._(open ? HIDE_REQUESTS_DESCRIPTOR : SHOW_REQUESTS_DESCRIPTOR);
	return (
		<>
			<Tooltip text={tooltip} position="bottom" data-flx="voice.stage.stage-requests.stage-requests-button.tooltip">
				<button
					type="button"
					className={className}
					aria-label={tooltip}
					aria-pressed={mobile ? undefined : open}
					onClick={() => (mobile ? setSheetOpen(true) : StagePanel.toggle(channel.id, 'requests'))}
					data-flx="voice.stage.stage-requests.stage-requests-button.button"
				>
					<HandPalmIcon
						size={remFromPx(iconSize)}
						weight="fill"
						data-flx="voice.stage.stage-requests.stage-requests-button.hand-palm-icon"
					/>
					{count > 0 && (
						<span className={styles.badge} data-flx="voice.stage.stage-requests.stage-requests-button.badge">
							<MentionBadge
								mentionCount={count}
								size="small"
								data-flx="voice.stage.stage-requests.stage-requests-button.mention-badge"
							/>
						</span>
					)}
				</button>
			</Tooltip>
			{mobile && (
				<BottomSheet
					isOpen={sheetOpen}
					onClose={() => setSheetOpen(false)}
					title={label}
					snapPoints={[0, 1]}
					initialSnap={1}
					fitContent
					disablePadding
					surface="primary"
					data-flx="voice.stage.stage-requests.stage-requests-button.bottom-sheet"
				>
					<div className={styles.sheet} data-flx="voice.stage.stage-requests.stage-requests-button.sheet">
						<StageRequestsBody channel={channel} data-flx="voice.stage.stage-requests.stage-requests-button.body" />
					</div>
				</BottomSheet>
			)}
		</>
	);
});
