// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createChannelID, createGuildID, type GuildID, type UserID} from '@app/api/BrandedTypes';
import {type ParsedStreamKey, parseStreamKey} from '@app/api/channel/StreamKeys';
import type {ChannelService} from '@app/api/channel/services/ChannelService';
import {
	type StreamPreview,
	type StreamPreviewProtection,
	type StreamPreviewService,
	streamPreviewProtection,
} from '@app/api/channel/services/StreamPreviewService';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {fluxerVoiceEnabledNow} from '@app/api/voice/FluxerVoiceActivation';
import {ChannelTypes, isGuildVoiceLikeChannelType, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {InvalidChannelTypeError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeError';
import {InvalidStreamKeyFormatError} from '@fluxer/errors/src/domains/channel/InvalidStreamKeyFormatError';
import {InvalidStreamThumbnailPayloadError} from '@fluxer/errors/src/domains/channel/InvalidStreamThumbnailPayloadError';
import {StreamKeyChannelMismatchError} from '@fluxer/errors/src/domains/channel/StreamKeyChannelMismatchError';
import {AccessDeniedError} from '@fluxer/errors/src/domains/core/AccessDeniedError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {StreamKeyScopeMismatchError} from '@fluxer/errors/src/domains/oauth/StreamKeyScopeMismatchError';
import type {StreamPreviewUploadUrlResponseSchema} from '@fluxer/schema/src/domains/channel/ChannelRequestSchemas';
import {isValidBase64} from '@fluxer/schema/src/primitives/FileValidators';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import {seconds} from 'itty-time';

export interface StreamFluxerVoiceRooms {
	runs(guildId: GuildID | undefined, channelId: ChannelID): Promise<boolean>;
}

export class StreamService {
	constructor(
		private readonly cacheService: ICacheService,
		private readonly channelService: ChannelService,
		private readonly gatewayService: IGatewayService,
		private readonly streamPreviewService: StreamPreviewService,
		private readonly fluxerVoiceRooms: StreamFluxerVoiceRooms | null,
	) {}

	private getParsedStreamKeyOrThrow(streamKey: string): ParsedStreamKey {
		const parsedKey = parseStreamKey(streamKey);
		if (!parsedKey || (parsedKey.format === 'owner' && !fluxerVoiceEnabledNow())) {
			throw new InvalidStreamKeyFormatError();
		}
		return parsedKey;
	}

	private getChannelIdFromParsedKeyOrThrow(parsedKey: ParsedStreamKey): ChannelID {
		try {
			return createChannelID(BigInt(parsedKey.channelId));
		} catch {
			throw new InvalidStreamKeyFormatError();
		}
	}

	private getGuildIdFromParsedKeyOrThrow(parsedKey: ParsedStreamKey): GuildID | undefined {
		if (parsedKey.guildId === undefined) {
			return undefined;
		}
		try {
			return createGuildID(BigInt(parsedKey.guildId));
		} catch {
			throw new InvalidStreamKeyFormatError();
		}
	}

	private async assertStreamChannelAccess(params: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		parsedKey: ParsedStreamKey;
	}): Promise<number> {
		const channel = await this.channelService.channelData.operations.getChannel({
			userId: params.userId,
			viewer: params.viewer,
			channelId: params.channelId,
		});
		if (channel.guildId) {
			if (params.parsedKey.guildId !== channel.guildId.toString()) {
				throw new StreamKeyScopeMismatchError();
			}
			if (!isGuildVoiceLikeChannelType(channel.type)) {
				throw new InvalidChannelTypeError();
			}
			const hasConnect = await this.gatewayService.checkPermission({
				guildId: channel.guildId,
				channelId: params.channelId,
				userId: params.userId,
				permission: Permissions.CONNECT,
			});
			if (!hasConnect) {
				throw new MissingPermissionsError();
			}
		} else {
			if (params.parsedKey.guildId !== undefined) {
				throw new StreamKeyScopeMismatchError();
			}
			if (channel.type !== ChannelTypes.DM && channel.type !== ChannelTypes.GROUP_DM) {
				throw new InvalidChannelTypeError();
			}
		}
		if (params.parsedKey.channelId !== params.channelId.toString()) {
			throw new StreamKeyChannelMismatchError();
		}
		return channel.type;
	}

	private async assertStreamMutationAccess(params: {
		userId: UserID;
		viewer: ThreadViewer;
		channelId: ChannelID;
		parsedKey: ParsedStreamKey;
	}): Promise<StreamPreviewProtection> {
		const channelType = await this.assertStreamChannelAccess(params);
		const guildId = this.getGuildIdFromParsedKeyOrThrow(params.parsedKey);
		if (guildId !== undefined) {
			const hasStream = await this.gatewayService.checkPermission({
				guildId,
				channelId: params.channelId,
				userId: params.userId,
				permission: Permissions.STREAM,
			});
			if (!hasStream) {
				throw new MissingPermissionsError();
			}
		}
		const {voiceStates} = await this.gatewayService.getVoiceStatesForChannel({
			guildId,
			channelId: params.channelId,
			speakersOnly: channelType === ChannelTypes.GUILD_STAGE_VOICE,
		});
		const {parsedKey} = params;
		const userId = params.userId.toString();
		const ownsStream =
			(parsedKey.format === 'connection' || parsedKey.ownerId === userId) &&
			voiceStates.some(
				(voiceState) =>
					voiceState.userId === userId &&
					voiceState.channelId === params.channelId.toString() &&
					(parsedKey.format === 'owner' || voiceState.connectionId === parsedKey.connectionId) &&
					voiceState.stageRole !== 'audience',
			);
		if (!ownsStream) {
			throw new AccessDeniedError();
		}
		const runsOnFluxerVoice = (await this.fluxerVoiceRooms?.runs(guildId, params.channelId)) ?? false;
		return streamPreviewProtection(runsOnFluxerVoice, channelType);
	}

	async updateStreamRegion(params: {
		userId: UserID;
		viewer: ThreadViewer;
		streamKey: string;
		region?: string;
	}): Promise<void> {
		const parsedKey = this.getParsedStreamKeyOrThrow(params.streamKey);
		const channelId = this.getChannelIdFromParsedKeyOrThrow(parsedKey);
		await this.assertStreamMutationAccess({
			userId: params.userId,
			viewer: params.viewer,
			channelId,
			parsedKey,
		});
		await this.cacheService.set(
			`stream_region:${params.streamKey}`,
			{region: params.region, updatedAt: Date.now()},
			seconds('1 day'),
		);
	}

	async getPreview(params: {
		userId: UserID;
		viewer: ThreadViewer;
		streamKey: string;
		acceptsSealed: boolean;
	}): Promise<StreamPreview | null> {
		const parsedKey = this.getParsedStreamKeyOrThrow(params.streamKey);
		const channelId = this.getChannelIdFromParsedKeyOrThrow(parsedKey);
		await this.assertStreamChannelAccess({
			userId: params.userId,
			viewer: params.viewer,
			channelId,
			parsedKey,
		});
		return this.streamPreviewService.getPreview(params.streamKey, params.acceptsSealed);
	}

	async uploadPreview(params: {
		userId: UserID;
		viewer: ThreadViewer;
		streamKey: string;
		channelId: ChannelID;
		thumbnail: string;
		contentType?: string;
	}): Promise<void> {
		const parsedKey = this.getParsedStreamKeyOrThrow(params.streamKey);
		const protection = await this.assertStreamMutationAccess({
			userId: params.userId,
			viewer: params.viewer,
			channelId: params.channelId,
			parsedKey,
		});
		if (!isValidBase64(params.thumbnail)) {
			throw new InvalidStreamThumbnailPayloadError();
		}
		const body = Uint8Array.from(Buffer.from(params.thumbnail, 'base64'));
		await this.streamPreviewService.uploadPreview({
			streamKey: params.streamKey,
			channelId: params.channelId,
			userId: params.userId,
			body,
			contentType: params.contentType,
			protection,
		});
	}

	async createPreviewUploadUrl(params: {
		userId: UserID;
		viewer: ThreadViewer;
		streamKey: string;
		channelId: ChannelID;
		contentType?: string;
		clientIp?: string | null;
	}): Promise<StreamPreviewUploadUrlResponseSchema> {
		const parsedKey = this.getParsedStreamKeyOrThrow(params.streamKey);
		const protection = await this.assertStreamMutationAccess({
			userId: params.userId,
			viewer: params.viewer,
			channelId: params.channelId,
			parsedKey,
		});
		return this.streamPreviewService.createUploadUrl({
			streamKey: params.streamKey,
			channelId: params.channelId,
			userId: params.userId,
			contentType: params.contentType,
			clientIp: params.clientIp,
			protection,
		});
	}

	async deletePreview(params: {userId: UserID; viewer: ThreadViewer; streamKey: string}): Promise<void> {
		const parsedKey = this.getParsedStreamKeyOrThrow(params.streamKey);
		const channelId = this.getChannelIdFromParsedKeyOrThrow(parsedKey);
		await this.assertStreamMutationAccess({
			userId: params.userId,
			viewer: params.viewer,
			channelId,
			parsedKey,
		});
		await this.streamPreviewService.deletePreview(params.streamKey);
	}
}
