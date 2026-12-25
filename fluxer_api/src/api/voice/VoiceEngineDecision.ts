// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelTypes, isVoiceCapableChannelType} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import type {FluxerVoiceConfig} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';

type VoiceRoomEngine = 'empty' | 'fluxer_voice' | 'other';

export type FluxerVoiceBasis = 'feature' | 'forced_guild' | 'forced_user' | 'forced_call' | 'no_livekit' | 'follow';

export type VoiceEngineDeclineReason = 'engine_unsupported' | 'engine_unavailable' | 'channel_full';

export type VoiceRoomLimit = 'room_hard_max' | 'dave_ceiling' | 'room_config';

export interface VoiceEngineFacts {
	capable: boolean;
	roomEngine: VoiceRoomEngine;
	roomUsers: number;
	roomConnections: number;
	joinerUserPresent: boolean;
}

interface VoiceEngineChannel {
	type: number;
	guildId: string | null;
	rtcP2p: boolean;
	recipientIds: ReadonlyArray<string>;
}

interface FluxerVoiceEnrolmentResolvers {
	isForcedGuild: (config: FluxerVoiceConfig, guildId: string) => boolean;
	isForcedUser: (config: FluxerVoiceConfig, userId: string) => boolean;
}

export interface VoiceEngineDecisionInput {
	facts: VoiceEngineFacts | null;
	config: FluxerVoiceConfig;
	channel: VoiceEngineChannel;
	guildFeatures: ReadonlySet<string>;
	liveKitServers: () => boolean;
	userId: string;
	p2pRequested: boolean;
	p2pGrantable: () => boolean;
	available: () => Promise<boolean>;
	roomHardMax: () => Promise<number | null>;
	daveMembersCeiling: () => Promise<number | null>;
	forced: FluxerVoiceEnrolmentResolvers;
}

export type VoiceEngineDecision =
	| {engine: 'other'}
	| {engine: 'fluxer_voice'; basis: FluxerVoiceBasis}
	| {decline: Exclude<VoiceEngineDeclineReason, 'channel_full'>}
	| {decline: 'channel_full'; limit: VoiceRoomLimit};

const OTHER: VoiceEngineDecision = {engine: 'other'};

export function stageEnrolmentBasis(
	guildFeatures: ReadonlySet<string> | undefined,
	liveKitServers: boolean,
): 'feature' | 'no_livekit' | null {
	if (!liveKitServers) return 'no_livekit';
	return guildFeatures?.has(GuildFeatures.FLUXER_VOICE) === true ? 'feature' : null;
}

export async function decideVoiceEngine(input: VoiceEngineDecisionInput): Promise<VoiceEngineDecision> {
	const {facts} = input;
	if (facts === null || facts.roomEngine === 'other') return OTHER;
	if (facts.roomEngine === 'fluxer_voice') {
		if (!facts.capable) return {decline: 'engine_unsupported'};
		const limit = await bindingRoomLimit(input, facts);
		if (limit !== null) return {decline: 'channel_full', limit};
		if (!(await input.available())) return {decline: 'engine_unavailable'};
		return {engine: 'fluxer_voice', basis: 'follow'};
	}
	if (!input.config.enabled || input.channel.rtcP2p) return OTHER;
	const basis = enrolmentBasis(input, facts.capable);
	if (basis === null) return OTHER;
	if (input.p2pRequested && input.p2pGrantable()) return OTHER;
	if (!facts.capable) return {decline: 'engine_unsupported'};
	if (!(await input.available())) return {decline: 'engine_unavailable'};
	return {engine: 'fluxer_voice', basis};
}

async function bindingRoomLimit(
	input: VoiceEngineDecisionInput,
	facts: VoiceEngineFacts,
): Promise<VoiceRoomLimit | null> {
	const {room_users_max: usersMax, room_connections_max: connectionsMax} = input.config;
	const joined = facts.roomConnections + 1;
	const hardMax = await input.roomHardMax();
	if (hardMax !== null && joined > hardMax) return 'room_hard_max';
	const daveCeiling = await input.daveMembersCeiling();
	if (daveCeiling !== null && joined > daveCeiling) return 'dave_ceiling';
	if (input.channel.type === ChannelTypes.GUILD_STAGE_VOICE) return null;
	if (usersMax != null && !facts.joinerUserPresent && facts.roomUsers + 1 > usersMax) return 'room_config';
	if (connectionsMax != null && facts.roomConnections + 1 > connectionsMax) return 'room_config';
	return null;
}

function enrolmentBasis(input: VoiceEngineDecisionInput, starterCapable: boolean): FluxerVoiceBasis | null {
	const {config, channel, forced, userId} = input;
	const liveKitServers = input.liveKitServers();
	if (channel.guildId !== null && channel.type === ChannelTypes.GUILD_STAGE_VOICE) {
		return stageEnrolmentBasis(input.guildFeatures, liveKitServers);
	}
	if (!liveKitServers) return 'no_livekit';
	if (channel.guildId !== null && isVoiceCapableChannelType(channel.type)) {
		if (input.guildFeatures.has(GuildFeatures.FLUXER_VOICE)) return 'feature';
		if (config.scope_guild_voice && forced.isForcedGuild(config, channel.guildId)) return 'forced_guild';
		if (config.scope_guild_voice_by_user && starterCapable && forced.isForcedUser(config, userId)) return 'forced_user';
		return null;
	}
	const callScope =
		(channel.type === ChannelTypes.DM && config.scope_dm) ||
		(channel.type === ChannelTypes.GROUP_DM && config.scope_group_dm);
	if (!callScope || !starterCapable) return null;
	const members = new Set([userId, ...channel.recipientIds]);
	for (const member of members) {
		if (!forced.isForcedUser(config, member)) return null;
	}
	return 'forced_call';
}
