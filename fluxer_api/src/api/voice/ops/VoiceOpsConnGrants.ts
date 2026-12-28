// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createChannelID, createGuildID, createUserID, type UserID} from '@app/api/BrandedTypes';
import type {
	FluxerVoiceCreateTokenParams,
	FluxerVoiceDirectClaim,
	FluxerVoiceMigrateClaim,
	FluxerVoiceService,
} from '@app/api/infrastructure/FluxerVoiceService';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {type StageParticipantRole, StageParticipantRoles} from '@fluxer/constants/src/StageConstants';
import type {VoiceMediaCaps} from '@fluxer/limits/src/VoiceMediaCaps';
import type {VoiceQosClaim} from '@fluxer/limits/src/VoiceQos';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const GRANT_PREFIX = 'voice:fv:conn_grant';
const CONN_NODE_PREFIX = 'voice:fv:conn_node';
const CONN_STREAM_NODE_PREFIX = 'voice:fv:conn_stream_node';
const USER_GRANT_PREFIX = 'voice:fv:user_grant';
const VOICE_OPS_CONN_GRANT_TTL_SECONDS = 24 * 60 * 60;
const CONN_NODE_TTL_SECONDS = 24 * 60 * 60;

export interface VoiceOpsGrantServer {
	regionId: string;
	serverId: string;
}

export type VoiceOpsGrantInputs = Omit<FluxerVoiceCreateTokenParams, 'regionId' | 'serverId' | 'mig'> & {
	nativeDesktop: boolean;
	server?: VoiceOpsGrantServer;
};

interface StoredGrant {
	user_id: string;
	guild_id: string | null;
	channel_id: string;
	connection_id: string;
	token_nonce: string;
	mute: boolean;
	deaf: boolean;
	grants: VoiceOpsGrantInputs['grants'];
	media_caps: VoiceMediaCaps;
	qos: VoiceQosClaim | null;
	native_desktop: boolean;
	stage_role?: StageParticipantRole;
	region_id?: string;
	server_id?: string;
	direct?: FluxerVoiceDirectClaim;
}

function directField(value: unknown): {direct?: FluxerVoiceDirectClaim} {
	if (typeof value !== 'object' || value === null) return {};
	const claim = value as Partial<FluxerVoiceDirectClaim>;
	if (typeof claim.consent !== 'boolean' || typeof claim.eligible !== 'boolean') return {};
	return {
		direct: {
			consent: claim.consent,
			eligible: claim.eligible,
			assigned: claim.assigned === true,
			native: claim.native === true,
			...(claim.relay_only === true && {relay_only: true}),
			...(claim.mesh === true && {mesh: true}),
			...(typeof claim.mesh_max === 'number' && Number.isSafeInteger(claim.mesh_max) && {mesh_max: claim.mesh_max}),
			...(typeof claim.probe_ms === 'number' && Number.isSafeInteger(claim.probe_ms) && {probe_ms: claim.probe_ms}),
			...(typeof claim.attempts_max === 'number' &&
				Number.isSafeInteger(claim.attempts_max) && {attempts_max: claim.attempts_max}),
		},
	};
}

function stageRoleOf(value: unknown): StageParticipantRole | null {
	return value === StageParticipantRoles.SPEAKER || value === StageParticipantRoles.AUDIENCE ? value : null;
}

function stageRoleField(value: unknown): {stageRole?: StageParticipantRole} {
	const role = stageRoleOf(value);
	return role === null ? {} : {stageRole: role};
}

function voiceOpsConnGrantKey(connectionId: string): string {
	return `${GRANT_PREFIX}:${connectionId}`;
}

function voiceOpsConnNodeKey(connectionId: string): string {
	return `${CONN_NODE_PREFIX}:${connectionId}`;
}

function voiceOpsConnStreamNodeKey(connectionId: string, serverId: string): string {
	return `${CONN_STREAM_NODE_PREFIX}:${connectionId}:${serverId}`;
}

function fluxerVoiceUserGrantKey(userId: string): string {
	return `${USER_GRANT_PREFIX}:${userId}`;
}

export async function fluxerVoiceUserHoldsGrant(kvClient: Pick<IKVProvider, 'get'>, userId: UserID): Promise<boolean> {
	return (await kvClient.get(fluxerVoiceUserGrantKey(userId.toString()))) !== null;
}

export interface VoiceOpsStageQos {
	mediaCaps: VoiceMediaCaps;
	claim: VoiceQosClaim | null;
}

export class VoiceOpsConnGrants {
	constructor(private readonly kvClient: Pick<IKVProvider, 'setex' | 'get'>) {}

	async record(inputs: VoiceOpsGrantInputs): Promise<void> {
		const stored: StoredGrant = {
			user_id: inputs.userId.toString(),
			guild_id: inputs.guildId?.toString() ?? null,
			channel_id: inputs.channelId.toString(),
			connection_id: inputs.connectionId,
			token_nonce: inputs.tokenNonce,
			mute: inputs.mute,
			deaf: inputs.deaf,
			grants: inputs.grants,
			media_caps: inputs.mediaCaps,
			qos: inputs.qos ?? null,
			native_desktop: inputs.nativeDesktop,
			...(inputs.stageRole !== undefined && {stage_role: inputs.stageRole}),
			...(inputs.server !== undefined && {region_id: inputs.server.regionId, server_id: inputs.server.serverId}),
			...(inputs.direct !== undefined && {direct: inputs.direct}),
		};
		await this.write(inputs.connectionId, stored);
		await this.kvClient.setex(fluxerVoiceUserGrantKey(stored.user_id), VOICE_OPS_CONN_GRANT_TTL_SECONDS, '1');
	}

	async read(connectionId: string): Promise<VoiceOpsGrantInputs | null> {
		const stored = await this.readStored(connectionId);
		if (stored === null) return null;
		if (
			typeof stored.user_id !== 'string' ||
			typeof stored.channel_id !== 'string' ||
			typeof stored.token_nonce !== 'string' ||
			stored.connection_id !== connectionId ||
			typeof stored.grants !== 'object' ||
			typeof stored.media_caps !== 'object'
		) {
			return null;
		}
		return {
			userId: createUserID(BigInt(stored.user_id)),
			...(stored.guild_id !== null && {guildId: createGuildID(BigInt(stored.guild_id))}),
			channelId: createChannelID(BigInt(stored.channel_id)),
			connectionId,
			tokenNonce: stored.token_nonce,
			mute: stored.mute === true,
			deaf: stored.deaf === true,
			grants: stored.grants,
			mediaCaps: stored.media_caps,
			...(stored.qos !== null && {qos: stored.qos}),
			nativeDesktop: stored.native_desktop === true,
			...stageRoleField(stored.stage_role),
			...directField(stored.direct),
			...(typeof stored.region_id === 'string' &&
				typeof stored.server_id === 'string' && {server: {regionId: stored.region_id, serverId: stored.server_id}}),
		};
	}

	async noteStageRole(
		connectionId: string,
		channelId: ChannelID,
		role: StageParticipantRole,
		publish: Pick<VoiceOpsGrantInputs['grants'], 'speak' | 'video' | 'stream'>,
		qos?: VoiceOpsStageQos,
	): Promise<boolean> {
		const stored = await this.readStage(connectionId, channelId);
		if (stored === null || typeof stored.grants !== 'object') return false;
		const next: StoredGrant = {
			...stored,
			stage_role: role,
			grants: {...stored.grants, ...publish},
			...(qos !== undefined && {media_caps: qos.mediaCaps, qos: qos.claim}),
		};
		await this.write(connectionId, next);
		return true;
	}

	async noteStageOwner(connectionId: string, channelId: ChannelID, owner: VoiceOpsGrantServer): Promise<boolean> {
		const stored = await this.readStage(connectionId, channelId);
		if (stored === null) return false;
		if (stored.region_id === owner.regionId && stored.server_id === owner.serverId) return false;
		await this.write(connectionId, {...stored, region_id: owner.regionId, server_id: owner.serverId});
		return true;
	}

	async readStageGrant(connectionId: string, channelId: ChannelID): Promise<VoiceOpsGrantInputs | null> {
		const grant = await this.read(connectionId);
		if (grant === null || grant.stageRole === undefined || grant.channelId !== channelId) return null;
		return grant;
	}

	private async readStage(connectionId: string, channelId: ChannelID): Promise<StoredGrant | null> {
		const stored = await this.readStored(connectionId);
		if (stored === null || stageRoleOf(stored.stage_role) === null) return null;
		return stored.channel_id === channelId.toString() ? stored : null;
	}

	private async write(connectionId: string, stored: StoredGrant): Promise<void> {
		await this.kvClient.setex(
			voiceOpsConnGrantKey(connectionId),
			VOICE_OPS_CONN_GRANT_TTL_SECONDS,
			JSON.stringify(stored),
		);
	}

	private async readStored(connectionId: string): Promise<StoredGrant | null> {
		const raw = await this.kvClient.get(voiceOpsConnGrantKey(connectionId));
		const record = raw === null ? null : parseJsonRecord(raw);
		return record === null ? null : (record as unknown as StoredGrant);
	}

	async noteOwner(connectionId: string, serverId: string): Promise<void> {
		await this.kvClient.setex(voiceOpsConnNodeKey(connectionId), CONN_NODE_TTL_SECONDS, serverId);
	}

	async cachedOwner(connectionId: string): Promise<string | null> {
		return this.kvClient.get(voiceOpsConnNodeKey(connectionId));
	}

	async noteStreamServer(connectionId: string, serverId: string): Promise<void> {
		await this.kvClient.setex(voiceOpsConnStreamNodeKey(connectionId, serverId), CONN_NODE_TTL_SECONDS, '1');
	}

	async streamServer(connectionId: string, serverId: string): Promise<boolean> {
		return (await this.kvClient.get(voiceOpsConnStreamNodeKey(connectionId, serverId))) !== null;
	}
}

export interface VoiceOpsTokenTarget {
	regionId: string;
	serverId: string;
}

export class VoiceOpsTokenMinter {
	constructor(
		private readonly grants: Pick<VoiceOpsConnGrants, 'read'>,
		private readonly tokens: Pick<FluxerVoiceService, 'createToken'>,
	) {}

	async mint(
		connectionId: string,
		target: VoiceOpsTokenTarget,
		claim: Extract<FluxerVoiceMigrateClaim, {kind: 'move' | 'rescue'}>,
	): Promise<{token: string; nativeDesktop: boolean} | null> {
		const inputs = await this.grants.read(connectionId);
		if (inputs === null) return null;
		const {nativeDesktop, server: _server, ...params} = inputs;
		const {token} = this.tokens.createToken({
			...params,
			regionId: target.regionId,
			serverId: target.serverId,
			mig: claim,
		});
		return {token, nativeDesktop};
	}
}
