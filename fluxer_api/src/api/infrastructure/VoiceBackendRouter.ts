// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import type {IFluxerVoiceRoomStore} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import {
	type CreatedRoom,
	type CreateRoomParams,
	type CreateTokenParams,
	type DeleteRoomParams,
	type DisconnectParticipantParams,
	type GetParticipantResult,
	ILiveKitService,
	type ListParticipantsParams,
	type ListParticipantsResult,
	type ListRoomsParams,
	type ListRoomsResult,
	type LiveKitParticipantRef,
	type MuteMicrophoneTrackParams,
	type SetParticipantPermissionParams,
	type UpdateParticipantOutcome,
	type UpdateParticipantParams,
	type VoiceParticipantRemovalCause,
} from '@app/api/infrastructure/ILiveKitService';
import type {LiveKitService} from '@app/api/infrastructure/LiveKitService';
import {voiceParticipantIdentity, voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {readPrioritySpeaker, type VoicePermissionReader} from '@app/api/voice/FluxerVoicePrioritySpeaker';
import type {FluxerVoiceDecidedRemoval, FluxerVoiceRemovalOutbox} from '@app/api/voice/FluxerVoiceRemovalOutbox';
import type {VoiceRegionMetadata, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {VoiceTopology} from '@app/api/voice/VoiceTopology';

type VoiceBackend = VoiceServerRecord['backend'];

type VoiceRoute = VoiceBackend | 'missing';

interface VoiceServerRef {
	regionId: string;
	serverId: string;
	backend?: VoiceBackend;
}

const IDENTITY_USER_PATTERN = /^user_(\d+)_./;

class FluxerVoiceTokenRouteError extends Error {
	constructor(
		readonly regionId: string,
		readonly serverId: string,
	) {
		super(`fluxer_voice server ${regionId}/${serverId} does not take LiveKit tokens`);
		this.name = 'FluxerVoiceTokenRouteError';
	}
}

export class VoiceBackendRouter extends ILiveKitService {
	constructor(
		private readonly liveKit: LiveKitService,
		private readonly fluxerVoice: FluxerVoiceService,
		private readonly topology: Pick<VoiceTopology, 'getFluxerVoiceServer' | 'listFluxerVoiceServers'>,
		private readonly removalOutbox: Pick<FluxerVoiceRemovalOutbox, 'enqueue' | 'remember'>,
		private readonly controlVersions: Pick<IFluxerVoiceRoomStore, 'nextControlVersion' | 'nextSubscribeVersion'>,
		private readonly permissions: VoicePermissionReader,
		private readonly now: () => number = () => Date.now(),
	) {
		super();
	}

	private routeOf({regionId, serverId, backend}: VoiceServerRef): VoiceRoute {
		if (this.topology.getFluxerVoiceServer(regionId, serverId) !== null) return 'fluxer_voice';
		return backend === 'fluxer_voice' ? 'missing' : 'livekit';
	}

	private skipMissing(ref: VoiceServerRef, operation: string): void {
		Logger.warn(
			{regionId: ref.regionId, serverId: ref.serverId, operation},
			'Skipping fluxer_voice call for a server with no row',
		);
	}

	async createToken(params: CreateTokenParams): Promise<{token: string; endpoint: string}> {
		if (this.routeOf(params) === 'fluxer_voice') {
			throw new FluxerVoiceTokenRouteError(params.regionId, params.serverId);
		}
		return this.liveKit.createToken(params);
	}

	async updateParticipant(params: UpdateParticipantParams): Promise<void> {
		await this.updateParticipantOutcome(params);
	}

	override isFluxerVoiceServer({regionId, serverId}: {regionId: string; serverId: string}): boolean {
		return this.topology.getFluxerVoiceServer(regionId, serverId) !== null;
	}

	override async updateParticipantOutcome(params: UpdateParticipantParams): Promise<UpdateParticipantOutcome> {
		const {userId, guildId, channelId, connectionId, regionId, serverId} = params;
		const route = this.routeOf(params);
		if (route === 'livekit') {
			await this.liveKit.updateParticipant(params);
			return 'updated';
		}
		if (route === 'missing') {
			this.skipMissing(params, 'update_participant');
			return 'not_found';
		}
		const roomName = voiceRoomName(guildId, channelId);
		const prioritySpeaker =
			guildId === undefined ? null : await readPrioritySpeaker(this.permissions, {guildId, channelId, userId});
		const result = await this.fluxerVoice.updateParticipant({
			regionId,
			serverId,
			roomName,
			userId,
			identity: voiceParticipantIdentity(userId, connectionId),
			version: await this.controlVersions.nextControlVersion(roomName, userId.toString()),
			mute: params.mute,
			deaf: params.deaf,
			canSpeak: params.canSpeak,
			canStream: params.canStream,
			canVideo: params.canVideo,
			...(prioritySpeaker !== null && {prioritySpeaker}),
			...(params.stageRole !== undefined && {stageRole: params.stageRole}),
		});
		if (result.status === 'ok') return 'updated';
		if (result.errorCode === 'not_found') return 'not_found';
		throw new Error(`fluxer_voice update_participant failed on ${regionId}/${serverId}: ${result.errorCode}`);
	}

	async createRoom(params: CreateRoomParams): Promise<CreatedRoom | null> {
		if (this.routeOf(params) !== 'livekit') return null;
		return this.liveKit.createRoom(params);
	}

	async deleteRoom(params: DeleteRoomParams): Promise<void> {
		if (this.routeOf(params) === 'livekit') {
			return this.liveKit.deleteRoom(params);
		}
	}

	async muteMicrophoneTrack(params: MuteMicrophoneTrackParams): Promise<void> {
		if (this.routeOf(params) === 'livekit') {
			return this.liveKit.muteMicrophoneTrack(params);
		}
	}

	async disconnectParticipant(params: DisconnectParticipantParams): Promise<void> {
		const {userId, guildId, channelId, connectionId, regionId, serverId} = params;
		const route = this.routeOf(params);
		if (route === 'livekit') {
			return this.liveKit.disconnectParticipant(params);
		}
		if (route === 'missing') {
			this.skipMissing(params, 'remove_participant');
			return;
		}
		await this.removeParticipant(
			{
				regionId,
				serverId,
				roomName: voiceRoomName(guildId, channelId),
				identity: voiceParticipantIdentity(userId, connectionId),
				...(params.tokenNonce !== undefined && {tokenNonce: params.tokenNonce}),
			},
			params.reason ?? 'removed',
		);
	}

	async removeParticipant(
		params: LiveKitParticipantRef,
		cause: VoiceParticipantRemovalCause = 'removed',
	): Promise<void> {
		if (this.routeOf(params) === 'livekit') {
			return this.liveKit.removeParticipant(params);
		}
		const removal: FluxerVoiceDecidedRemoval = {
			...params,
			reason: cause,
			decidedUs: params.decidedUs ?? this.now() * 1000,
		};
		const target = {
			regionId: params.regionId,
			serverId: params.serverId,
			roomName: params.roomName,
			participantIdentity: params.identity,
		};
		const remembered = this.removalOutbox.remember(removal).catch((error: unknown) => {
			Logger.error({...target, error}, 'Failed to keep a fluxer_voice revocation for node restarts');
		});
		const result = await this.fluxerVoice.removeParticipant(removal);
		await remembered;
		if (result.status === 'ok') {
			return;
		}
		const logContext = {...target, errorCode: result.errorCode};
		Logger.error(logContext, 'Error disconnecting fluxer_voice participant');
		if (!result.retryable) {
			return;
		}
		try {
			await this.removalOutbox.enqueue(removal);
		} catch (error) {
			Logger.error({...logContext, error}, 'Failed to queue fluxer_voice participant removal');
		}
	}

	async getParticipant(params: LiveKitParticipantRef): Promise<GetParticipantResult> {
		if (this.routeOf(params) === 'livekit') {
			return this.liveKit.getParticipant(params);
		}
		return this.fluxerVoice.getParticipant(params);
	}

	async setParticipantPermission(params: SetParticipantPermissionParams): Promise<void> {
		const {regionId, serverId, roomName, identity, permission} = params;
		if (this.routeOf(params) === 'livekit') {
			return this.liveKit.setParticipantPermission(params);
		}
		const userId = IDENTITY_USER_PATTERN.exec(identity)?.[1];
		if (permission.canSubscribe === undefined || userId === undefined) {
			return;
		}
		const result = await this.fluxerVoice.updateParticipant({
			regionId,
			serverId,
			roomName,
			userId: createUserID(BigInt(userId)),
			identity,
			subscribe: permission.canSubscribe,
			subscribeVersion: await this.controlVersions.nextSubscribeVersion(roomName, userId),
		});
		if (result.status === 'error' && result.errorCode !== 'not_found') {
			Logger.error(
				{regionId, serverId, roomName, participantIdentity: identity, errorCode: result.errorCode},
				'Error updating fluxer_voice participant permission',
			);
		}
	}

	async listRooms(params: ListRoomsParams): Promise<ListRoomsResult> {
		if (this.routeOf(params) === 'livekit') {
			return this.liveKit.listRooms(params);
		}
		return this.fluxerVoice.listRooms(params);
	}

	async listParticipants(params: ListParticipantsParams): Promise<ListParticipantsResult> {
		const {guildId, channelId, regionId, serverId} = params;
		const route = this.routeOf(params);
		if (route === 'livekit') {
			return this.liveKit.listParticipants(params);
		}
		if (route === 'missing') {
			return {status: 'error', errorCode: 'server_missing', retryable: false, serverMissing: true};
		}
		return this.fluxerVoice.listParticipants({regionId, serverId, roomName: voiceRoomName(guildId, channelId)});
	}

	listServers(): Array<{regionId: string; serverId: string}> {
		return [...this.listLiveKitServers(), ...this.listFluxerVoiceServers()];
	}

	listLiveKitServers(): Array<{regionId: string; serverId: string}> {
		return this.liveKit.listServers();
	}

	listFluxerVoiceServers(): Array<{regionId: string; serverId: string}> {
		return this.topology.listFluxerVoiceServers().map(({regionId, serverId}) => ({regionId, serverId}));
	}

	getDefaultRegionId(): string | null {
		return this.liveKit.getDefaultRegionId();
	}

	getRegionMetadata(): Array<VoiceRegionMetadata> {
		return this.liveKit.getRegionMetadata();
	}

	getServer(regionId: string, serverId: string): VoiceServerRecord | null {
		return this.liveKit.getServer(regionId, serverId);
	}
}

export function isVoiceBackend(service: ILiveKitService): service is VoiceBackendRouter {
	return service instanceof VoiceBackendRouter;
}

export function disconnectInBackground(
	service: ILiveKitService,
	servers: Array<{regionId: string; serverId: string}>,
	params: Omit<DisconnectParticipantParams, 'regionId' | 'serverId'>,
): void {
	for (const {regionId, serverId} of servers) {
		service.disconnectParticipant({...params, regionId, serverId}).catch((error) => {
			Logger.warn(
				{
					regionId,
					serverId,
					guildId: params.guildId?.toString(),
					channelId: params.channelId.toString(),
					userId: params.userId.toString(),
					error,
				},
				'fluxer_voice disconnect fan-out failed',
			);
		});
	}
}
