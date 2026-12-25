// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import type {VoiceRegionMetadata, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {StageParticipantRole} from '@fluxer/constants/src/StageConstants';
import type {ParticipantPermission} from 'livekit-server-sdk';

export interface CreateTokenParams {
	userId: UserID;
	guildId?: GuildID;
	channelId: ChannelID;
	connectionId: string;
	tokenNonce: string;
	regionId: string;
	serverId: string;
	mute?: boolean;
	deaf?: boolean;
	canSpeak?: boolean;
	canStream?: boolean;
	canVideo?: boolean;
	stageRole?: StageParticipantRole;
	roomName?: string;
}

export type UpdateParticipantOutcome = 'updated' | 'not_found';

export interface UpdateParticipantParams {
	userId: UserID;
	guildId?: GuildID;
	channelId: ChannelID;
	connectionId: string;
	regionId: string;
	serverId: string;
	mute?: boolean;
	deaf?: boolean;
	canSpeak?: boolean;
	canStream?: boolean;
	canVideo?: boolean;
	hidden?: boolean;
	canPublishData?: boolean;
	roomName?: string;
	backend?: VoiceServerRecord['backend'];
	stageRole?: StageParticipantRole;
}

export interface MuteMicrophoneTrackParams {
	userId: UserID;
	guildId?: GuildID;
	channelId: ChannelID;
	connectionId: string;
	regionId: string;
	serverId: string;
	trackSid: string;
}

export interface DisconnectParticipantParams {
	userId: UserID;
	guildId?: GuildID;
	channelId: ChannelID;
	connectionId: string;
	regionId: string;
	serverId: string;
	backend?: VoiceServerRecord['backend'];
	tokenNonce?: string;
	reason?: VoiceParticipantDisconnectReason;
}

export interface LiveKitParticipantRef {
	regionId: string;
	serverId: string;
	roomName: string;
	identity: string;
	tokenNonce?: string;
	decidedUs?: number;
}

type VoiceParticipantExpiry = 'session_expired';

export type VoiceParticipantRemovalCause = 'removed' | 'moved' | VoiceParticipantExpiry;

export type VoiceParticipantDisconnectReason = Exclude<VoiceParticipantRemovalCause, 'removed'>;

export interface CreateRoomParams {
	regionId: string;
	serverId: string;
	roomName: string;
	maxParticipants: number;
	emptyTimeoutSeconds: number;
	departureTimeoutSeconds: number;
	metadata?: string;
}

export interface CreatedRoom {
	maxParticipants: number;
}

export interface DeleteRoomParams {
	regionId: string;
	serverId: string;
	roomName: string;
}

export interface ListRoomsParams {
	regionId: string;
	serverId: string;
}

export interface RoomListing {
	rooms: Array<{
		name: string;
		numParticipants: number;
	}>;
	unlisted: number;
}

interface ListRoomsSuccess extends RoomListing {
	status: 'ok';
}

interface LiveKitLookupError {
	status: 'error';
	errorCode: string;
	retryable: boolean;
	serverMissing?: boolean;
}

export type ListRoomsResult = ListRoomsSuccess | LiveKitLookupError;

export interface ListParticipantsParams {
	guildId?: GuildID;
	channelId: ChannelID;
	regionId: string;
	serverId: string;
	roomName?: string;
	backend?: VoiceServerRecord['backend'];
}

interface ListParticipantsSuccess {
	status: 'ok';
	participants: Array<{
		identity: string;
		joinedAt: number;
		metadata: string;
	}>;
}

export type ListParticipantsResult = ListParticipantsSuccess | LiveKitLookupError;

export interface SetParticipantPermissionParams extends LiveKitParticipantRef {
	permission: Partial<ParticipantPermission>;
}

interface GetParticipantSuccess {
	status: 'ok';
	participant: {
		joinedAt: number;
		metadata: string;
	} | null;
}

export type GetParticipantResult = GetParticipantSuccess | LiveKitLookupError;

export abstract class ILiveKitService {
	abstract createToken(params: CreateTokenParams): Promise<{
		token: string;
		endpoint: string;
	}>;

	abstract updateParticipant(params: UpdateParticipantParams): Promise<void>;

	async updateParticipantOutcome(params: UpdateParticipantParams): Promise<UpdateParticipantOutcome> {
		await this.updateParticipant(params);
		return 'updated';
	}

	isFluxerVoiceServer(_server: {regionId: string; serverId: string}): boolean {
		return false;
	}

	abstract muteMicrophoneTrack(params: MuteMicrophoneTrackParams): Promise<void>;

	abstract disconnectParticipant(params: DisconnectParticipantParams): Promise<void>;

	abstract removeParticipant(params: LiveKitParticipantRef, cause?: VoiceParticipantRemovalCause): Promise<void>;
	abstract getParticipant(params: LiveKitParticipantRef): Promise<GetParticipantResult>;
	abstract setParticipantPermission(params: SetParticipantPermissionParams): Promise<void>;

	abstract listRooms(params: ListRoomsParams): Promise<ListRoomsResult>;

	abstract createRoom(params: CreateRoomParams): Promise<CreatedRoom | null>;

	abstract deleteRoom(params: DeleteRoomParams): Promise<void>;

	abstract listParticipants(params: ListParticipantsParams): Promise<ListParticipantsResult>;

	abstract listServers(): Array<{regionId: string; serverId: string}>;

	abstract listLiveKitServers(): Array<{regionId: string; serverId: string}>;

	abstract getDefaultRegionId(): string | null;

	abstract getRegionMetadata(): Array<VoiceRegionMetadata>;

	abstract getServer(regionId: string, serverId: string): VoiceServerRecord | null;
}
