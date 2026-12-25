// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import GuildMembers from '@app/features/member/state/GuildMembers';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import Users from '@app/features/user/state/Users';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {
	discardVoiceJoinChimeSequence,
	playSelfJoinChimeOnce,
	startVoiceJoinChimeSequence,
} from '@app/features/voice/engine/VoiceSelfJoinChime';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import StageChannels from '@app/features/voice/state/StageChannels';
import {storedStageVoiceState} from '@app/features/voice/state/StageVoiceStatesSession';
import VoiceRegionTeleport from '@app/features/voice/state/VoiceRegionTeleport';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {ME} from '@fluxer/constants/src/AppConstants';
import type {GuildMemberData} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';

const logger = new Logger('VoiceStateUpdate');

const JOIN_CHIME_DUPLICATE_WINDOW_MS = 2000;
const RECENT_JOIN_CHIME_MAX_ENTRIES = 64;

interface VoiceStateUpdatePayload {
	user_id: string;
	channel_id?: string | null;
	guild_id?: string | null;
	session_id?: string;
	connection_id?: string;
	self_mute?: boolean;
	self_deaf?: boolean;
	self_video?: boolean;
	self_stream?: boolean;
	mute?: boolean;
	deaf?: boolean;
	suppress?: boolean;
	request_to_speak_timestamp?: string | null;
}

interface JoinChimePayloadSummary {
	channel_id: string | null;
	connection_id: string | null;
	session_id: string | null;
}

interface RecentJoinChime {
	playedAt: number;
	summary: JoinChimePayloadSummary;
}

const recentJoinChimesByConnectionId = new Map<string, RecentJoinChime>();

function summarizeJoinChimePayload(data: VoiceStateUpdatePayload): JoinChimePayloadSummary {
	return {
		channel_id: data.channel_id ?? null,
		connection_id: data.connection_id ?? null,
		session_id: data.session_id ?? null,
	};
}

function pruneRecentJoinChimes(now: number): void {
	for (const [connectionId, entry] of recentJoinChimesByConnectionId) {
		if (now - entry.playedAt >= JOIN_CHIME_DUPLICATE_WINDOW_MS) {
			recentJoinChimesByConnectionId.delete(connectionId);
		}
	}
	while (recentJoinChimesByConnectionId.size >= RECENT_JOIN_CHIME_MAX_ENTRIES) {
		const oldestKey = recentJoinChimesByConnectionId.keys().next().value;
		if (oldestKey === undefined) break;
		recentJoinChimesByConnectionId.delete(oldestKey);
	}
}

function shouldSuppressDuplicateJoinChime(data: VoiceStateUpdatePayload, now: number): boolean {
	if (!data.connection_id) return false;
	const recent = recentJoinChimesByConnectionId.get(data.connection_id);
	if (!recent || now - recent.playedAt >= JOIN_CHIME_DUPLICATE_WINDOW_MS) return false;
	logger.warn('Suppressed duplicate gateway join chime within dedupe window', {
		connectionId: data.connection_id,
		windowMs: JOIN_CHIME_DUPLICATE_WINDOW_MS,
		previousPayload: JSON.stringify(recent.summary),
		incomingPayload: JSON.stringify(summarizeJoinChimePayload(data)),
	});
	return true;
}

function rememberJoinChime(data: VoiceStateUpdatePayload, now: number): void {
	if (!data.connection_id) return;
	pruneRecentJoinChimes(now);
	recentJoinChimesByConnectionId.set(data.connection_id, {
		playedAt: now,
		summary: summarizeJoinChimePayload(data),
	});
}

function isQuietStageUpdate(data: VoiceStateUpdatePayload): boolean {
	return data.connection_id !== VoiceRuntime.connectionId && isStageChannelId(VoiceRuntime.channelId);
}

function isOwnConnection(data: VoiceStateUpdatePayload): boolean {
	return data.connection_id === VoiceRuntime.connectionId;
}

function hasOtherConnectionOfUser(guildId: string, channelId: string, data: VoiceStateUpdatePayload): boolean {
	return Object.values(VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId)).some(
		(state) => state.user_id === data.user_id && state.connection_id !== data.connection_id,
	);
}

function shouldPlayJoinChime(data: VoiceStateUpdatePayload, fluxerVoice: boolean): boolean {
	if (!VoiceRuntime.connected) return false;
	if (isQuietStageUpdate(data)) return false;
	if (!data.channel_id) return false;
	if (!data.connection_id) return false;
	if (fluxerVoice && isOwnConnection(data)) return false;
	if (VoiceRuntime.isVoiceConnectionIgnored(data.connection_id)) return false;
	if (data.channel_id !== VoiceRuntime.channelId) return false;
	const previousState = VoiceRuntime.getVoiceStateByConnectionId(data.connection_id);
	if (previousState?.channel_id === data.channel_id) return false;
	if (fluxerVoice && hasOtherConnectionOfUser(VoiceRuntime.guildId ?? ME, data.channel_id, data)) return false;
	return true;
}

function shouldPlayLeaveChime(data: VoiceStateUpdatePayload, fluxerVoice: boolean): boolean {
	if (!VoiceRuntime.connected) return false;
	if (isQuietStageUpdate(data)) return false;
	if (!VoiceRuntime.channelId) return false;
	if (!data.connection_id) return false;
	if (fluxerVoice && isOwnConnection(data)) return false;
	if (VoiceRuntime.isVoiceConnectionIgnored(data.connection_id)) return false;
	const previousState = VoiceRuntime.getVoiceStateByConnectionId(data.connection_id);
	if (previousState?.channel_id !== VoiceRuntime.channelId) return false;
	if (data.channel_id === previousState.channel_id) return false;
	if (fluxerVoice && hasOtherConnectionOfUser(previousState.guild_id, previousState.channel_id, data)) return false;
	return true;
}

function streamSoundFor(data: VoiceStateUpdatePayload, fluxerVoice: boolean): SoundType | null {
	if (!fluxerVoice) return null;
	if (typeof data.self_stream !== 'boolean') return null;
	if (!VoiceRuntime.connected) return null;
	if (isQuietStageUpdate(data)) return null;
	if (!data.channel_id || !data.connection_id) return null;
	if (isOwnConnection(data)) return null;
	if (VoiceRuntime.isVoiceConnectionIgnored(data.connection_id)) return null;
	if (data.channel_id !== VoiceRuntime.channelId) return null;
	const previousState = VoiceRuntime.getVoiceStateByConnectionId(data.connection_id);
	if (!previousState || previousState.channel_id !== data.channel_id) return null;
	const wasStreaming = previousState.self_stream === true;
	if (wasStreaming === data.self_stream) return null;
	return data.self_stream ? SoundType.ScreenShareStart : SoundType.ScreenShareStop;
}

export function handleVoiceStateUpdate(rawData: VoiceStateUpdatePayload, _context: GatewayHandlerContext): void {
	StageChannels.noteVoiceState(rawData as VoiceState);
	const data = storedStageVoiceState(rawData as VoiceState, Users.getCurrentUser()?.id) as VoiceStateUpdatePayload;
	const guildId = data.guild_id ?? null;
	const voiceState = data as VoiceState;
	if (guildId && voiceState.member) {
		GuildMembers.hydrateIfMissing(guildId, voiceState.member as GuildMemberData);
	}
	const now = Date.now();
	const teleportingInPlace = VoiceRegionTeleport.shouldSuppressRejoinSounds();
	const fluxerVoice = isFluxerVoiceSwitchOn();
	const playJoinChime =
		!teleportingInPlace && shouldPlayJoinChime(data, fluxerVoice) && !shouldSuppressDuplicateJoinChime(data, now);
	const playLeaveChime = !teleportingInPlace && !playJoinChime && shouldPlayLeaveChime(data, fluxerVoice);
	const streamSound = teleportingInPlace ? null : streamSoundFor(data, fluxerVoice);
	const previousState = data.connection_id ? VoiceRuntime.getVoiceStateByConnectionId(data.connection_id) : null;
	if (
		previousState &&
		previousState.channel_id !== data.channel_id &&
		!hasOtherConnectionOfUser(previousState.guild_id, previousState.channel_id, data)
	) {
		discardVoiceJoinChimeSequence({userId: data.user_id, channelId: previousState.channel_id});
	}
	VoiceRuntime.handleGatewayVoiceStateUpdate(guildId, voiceState);
	if (playJoinChime) {
		if (!data.channel_id) return;
		rememberJoinChime(data, now);
		void startVoiceJoinChimeSequence(
			{userId: data.user_id, channelId: data.channel_id},
			data.connection_id ?? null,
			(signal) =>
				!fluxerVoice && isOwnConnection(data)
					? playSelfJoinChimeOnce(data.connection_id, signal)
					: SoundCommands.playOneShotSoundImmediatelyBypassingSelfDeafened(SoundType.UserJoin, signal),
		);
	} else if (playLeaveChime) {
		if (data.connection_id) {
			recentJoinChimesByConnectionId.delete(data.connection_id);
		}
		SoundCommands.playSoundBypassingSelfDeafened(SoundType.UserLeave);
	} else if (streamSound !== null) {
		SoundCommands.playSound(streamSound);
	}
}
