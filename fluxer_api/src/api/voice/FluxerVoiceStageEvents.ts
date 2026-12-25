// SPDX-License-Identifier: AGPL-3.0-or-later

import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ILiveKitService} from '@app/api/infrastructure/ILiveKitService';
import {parseParticipantMetadataWithRaw, stageRoleOf} from '@app/api/infrastructure/VoiceRoomContext';
import {StageWebhookBatcher} from '@app/api/stage/StageWebhookBatcher';
import type {FluxerVoiceStageEngine} from '@app/api/voice/FluxerVoiceStageEngine';
import type {VoiceParticipantSource} from '@app/api/voice/VoiceParticipantEventService';
import {StageParticipantRoles} from '@fluxer/constants/src/StageConstants';

export type FluxerVoiceStageEventKind = 'join' | 'leave';

export interface FluxerVoiceStageEventParticipant {
	identity: string;
	metadata: string;
}

export interface FluxerVoiceStageEventsDeps {
	gatewayService: IGatewayService;
	removals: ILiveKitService;
	stage: Pick<FluxerVoiceStageEngine, 'treeNodes' | 'connection' | 'noteOwner'>;
}

export class FluxerVoiceStageEvents {
	private readonly batcher: StageWebhookBatcher;

	constructor(private readonly deps: FluxerVoiceStageEventsDeps) {
		this.batcher = new StageWebhookBatcher(deps.gatewayService, deps.removals, () => null);
	}

	async inTree(
		room: string,
		participant: FluxerVoiceStageEventParticipant,
		source: VoiceParticipantSource,
	): Promise<boolean> {
		const parsed = parseParticipantMetadataWithRaw(participant.metadata);
		if (parsed === null || stageRoleOf(parsed.raw) === undefined) return false;
		const nodes = await this.deps.stage.treeNodes(room);
		return nodes.some((node) => node.regionId === source.regionId && node.serverId === source.serverId);
	}

	async route(
		kind: FluxerVoiceStageEventKind,
		room: string,
		participant: FluxerVoiceStageEventParticipant,
		source: VoiceParticipantSource,
	): Promise<boolean> {
		const parsed = parseParticipantMetadataWithRaw(participant.metadata);
		if (parsed === null || parsed.context.type !== 'guild') return false;
		const tokenRole = stageRoleOf(parsed.raw);
		if (tokenRole === undefined) return false;
		const {context} = parsed;
		const known = await this.deps.stage.connection(context.connectionId, context.channelId);
		if (
			kind === 'join' &&
			known !== null &&
			(known.owner?.regionId !== source.regionId || known.owner.serverId !== source.serverId)
		) {
			await this.deps.stage.noteOwner(context.connectionId, context.channelId, {
				regionId: source.regionId,
				serverId: source.serverId,
			});
		}
		if ((known?.role ?? tokenRole) !== StageParticipantRoles.AUDIENCE) return false;
		const entry = {
			guildId: context.guildId,
			channelId: context.channelId,
			userId: context.userId,
			connectionId: context.connectionId,
			room,
			regionId: source.regionId,
			serverId: source.serverId,
			...(parsed.raw.token_nonce !== undefined && {tokenNonce: parsed.raw.token_nonce}),
		};
		if (kind === 'join') {
			this.batcher.enqueueJoin(entry);
		} else {
			this.batcher.enqueueLeave(entry);
		}
		return true;
	}

	flushAll(): Promise<void> {
		return this.batcher.flushAll();
	}
}
