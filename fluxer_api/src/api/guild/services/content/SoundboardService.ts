// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	createEmojiID,
	createSoundboardSoundID,
	type EmojiID,
	type GuildID,
	type SoundboardSoundID,
	type UserID,
} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {
	availableSoundboardSoundIds,
	mapGuildSoundboardSoundToGatewayResponse,
	mapGuildSoundboardSoundToResponse,
	mapGuildToGuildResponse,
	mapSoundboardAvailabilityChanges,
} from '@app/api/guild/GuildModel';
import {type GuildUpdateLocks, withGuildUpdateLock} from '@app/api/guild/GuildUpdateLock';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {ContentHelpers} from '@app/api/guild/services/content/ContentHelpers';
import type {ExpressionAssetPurger} from '@app/api/guild/services/content/ExpressionAssetPurger';
import {resolveGuildSoundboardSlots} from '@app/api/guild/services/content/ExpressionHelpers';
import {contentModerationService} from '@app/api/infrastructure/ContentModerationService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {IMediaService} from '@app/api/infrastructure/IMediaService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {GuildSoundboardSound} from '@app/api/models/GuildSoundboardSound';
import type {User} from '@app/api/models/User';
import {serializeSoundboardSoundForAudit} from '@app/api/utils/AuditSerializationUtils';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {
	SOUNDBOARD_SOUND_CONTENT_TYPES,
	SOUNDBOARD_SOUND_MAX_BYTES,
	SOUNDBOARD_SOUND_MAX_DURATION_MS,
	SOUNDBOARD_SOUND_VOLUME_DEFAULT,
	soundboardSoundFormatFromProbe,
} from '@fluxer/constants/src/SoundboardConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MaxGuildSoundboardSoundsError} from '@fluxer/errors/src/domains/guild/MaxGuildSoundboardSoundsError';
import {UnknownGuildSoundboardSoundError} from '@fluxer/errors/src/domains/guild/UnknownGuildSoundboardSoundError';
import type {
	GuildSoundboardSoundCreateRequest,
	GuildSoundboardSoundListResponse,
	GuildSoundboardSoundUpdateRequest,
	SoundboardSoundResponse,
} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';

interface ProbedSound {
	bytes: Buffer;
	contentType: string;
	durationMs: number;
}

export class SoundboardService {
	constructor(
		private readonly guildRepository: GuildRepository,
		private readonly userCacheService: UserCacheService,
		private readonly gatewayService: IGatewayService,
		private readonly snowflakeService: ISnowflakeService,
		private readonly contentHelpers: ContentHelpers,
		private readonly assetPurger: ExpressionAssetPurger,
		private readonly limitConfigService: LimitConfigService,
		private readonly mediaService: IMediaService,
		private readonly storageService: IStorageService,
		private readonly locks: GuildUpdateLocks,
	) {}

	async listSounds(params: {
		userId: UserID;
		guildId: GuildID;
		requestCache: RequestCache;
	}): Promise<GuildSoundboardSoundListResponse> {
		const {userId, guildId, requestCache} = params;
		const guildData = await this.gatewayService.getGuildData({userId, guildId});
		const sounds = await this.guildRepository.listSoundboardSounds(guildId);
		const available = availableSoundboardSoundIds(sounds, this.slotsFor(guildData.features));
		const users = (await this.canSeeCreators(userId, guildId))
			? await this.userCacheService.getUserPartialResponses(
					[...new Set(sounds.map((sound) => sound.creatorId))],
					requestCache,
				)
			: null;
		return {
			items: sounds.map((sound) =>
				mapGuildSoundboardSoundToResponse(sound, available.has(sound.id), users?.get(sound.creatorId)),
			),
		};
	}

	async getSound(params: {
		userId: UserID;
		guildId: GuildID;
		soundId: SoundboardSoundID;
		requestCache: RequestCache;
	}): Promise<SoundboardSoundResponse> {
		const {userId, guildId, soundId, requestCache} = params;
		const guildData = await this.gatewayService.getGuildData({userId, guildId});
		const sounds = await this.guildRepository.listSoundboardSounds(guildId);
		const sound = sounds.find((candidate) => candidate.id === soundId);
		if (!sound) throw new UnknownGuildSoundboardSoundError();
		const available = availableSoundboardSoundIds(sounds, this.slotsFor(guildData.features));
		const user = (await this.canSeeCreators(userId, guildId))
			? await this.userCacheService.getUserPartialResponse(sound.creatorId, requestCache)
			: undefined;
		return mapGuildSoundboardSoundToResponse(sound, available.has(sound.id), user);
	}

	async createSound(
		params: {
			user: User;
			guildId: GuildID;
			data: GuildSoundboardSoundCreateRequest;
			requestCache: RequestCache;
		},
		auditLogReason?: string | null,
	): Promise<SoundboardSoundResponse> {
		const {user, guildId, data, requestCache} = params;
		this.scanName(user.id, guildId, data.name);
		await this.gatewayService.getGuildData({userId: user.id, guildId});
		await this.contentHelpers.checkPermission({userId: user.id, guildId, permission: Permissions.CREATE_EXPRESSIONS});
		const emoji = await this.resolveEmoji(data.emoji_id, data.emoji_name);
		const probed = await this.probeSound(data.sound);
		const {sound, existing, beforeSlots, slots} = await withGuildUpdateLock(this.locks, guildId, async () => {
			const guild = await this.guildRepository.findUnique(guildId);
			const features = new Set(guild?.features ?? []);
			const beforeSlots = this.slotsFor(features);
			if (guild) features.add(GuildFeatures.SOUNDBOARD);
			const slots = this.slotsFor(features);
			const existing = await this.guildRepository.listSoundboardSounds(guildId);
			if (existing.length >= slots) throw new MaxGuildSoundboardSoundsError(slots);
			const soundId = createSoundboardSoundID(await this.snowflakeService.generate());
			await this.uploadSound(soundId, probed);
			const sound = await this.guildRepository
				.upsertSoundboardSound({
					guild_id: guildId,
					sound_id: soundId,
					name: data.name,
					volume: data.volume ?? SOUNDBOARD_SOUND_VOLUME_DEFAULT,
					emoji_id: emoji.emojiId,
					emoji_name: emoji.emojiName,
					creator_id: user.id,
					content_type: probed.contentType,
					size_bytes: probed.bytes.length,
					duration_ms: probed.durationMs,
					version: 1,
				})
				.catch(async (error: unknown) => {
					await this.assetPurger.purgeSoundboardSound(soundId.toString());
					throw error;
				});
			if (guild && !guild.features.has(GuildFeatures.SOUNDBOARD)) {
				await this.setSoundboardFeature(guildId, true);
			}
			return {sound, existing, beforeSlots, slots};
		});
		await this.dispatchAvailabilityChanges({
			guildId,
			before: existing,
			beforeSlots,
			after: existing,
			afterSlots: slots,
		});
		const available = availableSoundboardSoundIds([...existing, sound], slots).has(sound.id);
		await this.gatewayService.dispatchGuild({
			guildId,
			event: 'GUILD_SOUNDBOARD_SOUND_CREATE',
			data: mapGuildSoundboardSoundToGatewayResponse(sound, available),
		});
		await this.contentHelpers.guildAuditLogService.record({
			guildId,
			userId: user.id,
			action: AuditLogActionType.SOUNDBOARD_SOUND_CREATE,
			targetId: sound.id,
			auditLogReason: auditLogReason ?? null,
			changes: this.contentHelpers.guildAuditLogService.computeChanges(null, serializeSoundboardSoundForAudit(sound)),
		});
		return mapGuildSoundboardSoundToResponse(
			sound,
			available,
			await this.userCacheService.getUserPartialResponse(user.id, requestCache),
		);
	}

	async updateSound(
		params: {
			userId: UserID;
			guildId: GuildID;
			soundId: SoundboardSoundID;
			data: GuildSoundboardSoundUpdateRequest;
			requestCache: RequestCache;
		},
		auditLogReason?: string | null,
	): Promise<SoundboardSoundResponse> {
		const {userId, guildId, soundId, data, requestCache} = params;
		if (data.name !== undefined) this.scanName(userId, guildId, data.name);
		const guildData = await this.gatewayService.getGuildData({userId, guildId});
		const initial = await this.guildRepository.getSoundboardSound(guildId, soundId);
		if (!initial) throw new UnknownGuildSoundboardSoundError();
		await this.contentHelpers.checkModifyExpressionPermission({userId, guildId, creatorId: initial.creatorId});
		const emojiChanged = data.emoji_id !== undefined || data.emoji_name !== undefined;
		const resolvedEmoji = emojiChanged ? await this.resolveEmoji(data.emoji_id, data.emoji_name) : null;
		const {sound, sounds, updated} = await withGuildUpdateLock(this.locks, guildId, async () => {
			const sounds = await this.guildRepository.listSoundboardSounds(guildId);
			const sound = sounds.find((candidate) => candidate.id === soundId);
			if (!sound) throw new UnknownGuildSoundboardSoundError();
			const emoji = resolvedEmoji ?? {emojiId: sound.emojiId, emojiName: sound.emojiName};
			const updated = await this.guildRepository.upsertSoundboardSound({
				...sound.toRow(),
				name: data.name ?? sound.name,
				volume: data.volume === undefined ? sound.volume : (data.volume ?? SOUNDBOARD_SOUND_VOLUME_DEFAULT),
				emoji_id: emoji.emojiId,
				emoji_name: emoji.emojiName,
			});
			return {sound, sounds, updated};
		});
		const available = availableSoundboardSoundIds(sounds, this.slotsFor(guildData.features)).has(sound.id);
		await this.gatewayService.dispatchGuild({
			guildId,
			event: 'GUILD_SOUNDBOARD_SOUND_UPDATE',
			data: mapGuildSoundboardSoundToGatewayResponse(updated, available),
		});
		await this.contentHelpers.guildAuditLogService.record({
			guildId,
			userId,
			action: AuditLogActionType.SOUNDBOARD_SOUND_UPDATE,
			targetId: sound.id,
			auditLogReason: auditLogReason ?? null,
			changes: this.contentHelpers.guildAuditLogService.computeChanges(
				serializeSoundboardSoundForAudit(sound),
				serializeSoundboardSoundForAudit(updated),
			),
		});
		return mapGuildSoundboardSoundToResponse(
			updated,
			available,
			await this.userCacheService.getUserPartialResponse(updated.creatorId, requestCache),
		);
	}

	async deleteSound(
		params: {userId: UserID; guildId: GuildID; soundId: SoundboardSoundID},
		auditLogReason?: string | null,
	): Promise<void> {
		const {userId, guildId, soundId} = params;
		await this.gatewayService.getGuildData({userId, guildId});
		const initial = await this.guildRepository.getSoundboardSound(guildId, soundId);
		if (!initial) throw new UnknownGuildSoundboardSoundError();
		await this.contentHelpers.checkModifyExpressionPermission({userId, guildId, creatorId: initial.creatorId});
		const {sound, before, after, slots} = await withGuildUpdateLock(this.locks, guildId, async () => {
			const guild = await this.guildRepository.findUnique(guildId);
			const before = await this.guildRepository.listSoundboardSounds(guildId);
			const sound = before.find((candidate) => candidate.id === soundId);
			if (!sound) throw new UnknownGuildSoundboardSoundError();
			await this.guildRepository.deleteSoundboardSound(guildId, soundId);
			const after = before.filter((candidate) => candidate.id !== soundId);
			if (after.length === 0 && guild?.features.has(GuildFeatures.SOUNDBOARD)) {
				await this.setSoundboardFeature(guildId, false);
			}
			return {sound, before, after, slots: this.slotsFor(guild?.features ?? [])};
		});
		await this.assetPurger.purgeSoundboardSound(sound.id.toString());
		await this.gatewayService.dispatchGuild({
			guildId,
			event: 'GUILD_SOUNDBOARD_SOUND_DELETE',
			data: {guild_id: guildId.toString(), sound_id: sound.id.toString()},
		});
		await this.dispatchAvailabilityChanges({guildId, before, beforeSlots: slots, after, afterSlots: slots});
		await this.contentHelpers.guildAuditLogService.record({
			guildId,
			userId,
			action: AuditLogActionType.SOUNDBOARD_SOUND_DELETE,
			targetId: sound.id,
			auditLogReason: auditLogReason ?? null,
			changes: this.contentHelpers.guildAuditLogService.computeChanges(serializeSoundboardSoundForAudit(sound), null),
		});
	}

	private async dispatchAvailabilityChanges(params: {
		guildId: GuildID;
		before: ReadonlyArray<GuildSoundboardSound>;
		beforeSlots: number;
		after: ReadonlyArray<GuildSoundboardSound>;
		afterSlots: number;
	}): Promise<void> {
		const changed = mapSoundboardAvailabilityChanges(params);
		if (changed.length === 0) return;
		try {
			await this.gatewayService.dispatchGuild({
				guildId: params.guildId,
				event: 'GUILD_SOUNDBOARD_SOUNDS_UPDATE',
				data: {guild_id: params.guildId.toString(), soundboard_sounds: changed},
			});
		} catch (error) {
			Logger.error({error, guildId: params.guildId.toString()}, 'Failed to resend soundboard availability');
		}
	}

	private slotsFor(features: Iterable<string>): number {
		return resolveGuildSoundboardSlots(this.limitConfigService, new Set(features));
	}

	private async canSeeCreators(userId: UserID, guildId: GuildID): Promise<boolean> {
		const [canCreate, canManage] = await Promise.all([
			this.gatewayService.checkPermission({guildId, userId, permission: Permissions.CREATE_EXPRESSIONS}),
			this.gatewayService.checkPermission({guildId, userId, permission: Permissions.MANAGE_EXPRESSIONS}),
		]);
		return canCreate || canManage;
	}

	private scanName(userId: UserID, guildId: GuildID, name: string): void {
		contentModerationService.scanText(name, {
			userId,
			guildId,
			channelId: null,
			messageId: null,
			surface: 'soundboard_sound',
		});
	}

	private async resolveEmoji(
		emojiId: bigint | null | undefined,
		emojiName: string | null | undefined,
	): Promise<{emojiId: EmojiID | null; emojiName: string | null}> {
		if (emojiId == null) return {emojiId: null, emojiName: emojiName ?? null};
		const emoji = await this.guildRepository.getEmojiById(createEmojiID(emojiId));
		if (!emoji) throw InputValidationError.fromCode('emoji_id', ValidationErrorCodes.CUSTOM_EMOJI_NOT_FOUND);
		return {emojiId: emoji.id, emojiName: null};
	}

	private async probeSound(base64: string): Promise<ProbedSound> {
		const bytes = Buffer.from(base64, 'base64');
		if (bytes.length === 0) {
			throw InputValidationError.fromCode('sound', ValidationErrorCodes.INVALID_BASE64_FORMAT);
		}
		if (bytes.length > SOUNDBOARD_SOUND_MAX_BYTES) {
			throw InputValidationError.fromCode('sound', ValidationErrorCodes.SOUNDBOARD_SOUND_SIZE_EXCEEDS_LIMIT, {
				max_kib: SOUNDBOARD_SOUND_MAX_BYTES / 1024,
			});
		}
		const metadata = await this.mediaService.getMetadata({type: 'base64', base64, version: 2, nsfw: 'allow'});
		const format = metadata ? soundboardSoundFormatFromProbe(metadata.format, metadata.content_type) : null;
		if (!metadata || !format) {
			throw InputValidationError.fromCode('sound', ValidationErrorCodes.SOUNDBOARD_SOUND_INVALID_FORMAT);
		}
		const metadataSeconds =
			typeof metadata.duration === 'number' && Number.isFinite(metadata.duration) && metadata.duration > 0
				? metadata.duration
				: null;
		const seconds = (await this.mediaService.getAudioDurationSeconds(base64)) ?? metadataSeconds;
		if (seconds == null) {
			throw InputValidationError.fromCode('sound', ValidationErrorCodes.SOUNDBOARD_SOUND_INVALID_FORMAT);
		}
		const durationMs = Math.round(seconds * 1000);
		if (durationMs > SOUNDBOARD_SOUND_MAX_DURATION_MS) {
			throw InputValidationError.fromCode('sound', ValidationErrorCodes.SOUNDBOARD_SOUND_DURATION_EXCEEDS_LIMIT, {
				max_seconds: SOUNDBOARD_SOUND_MAX_DURATION_MS / 1000,
			});
		}
		return {bytes, contentType: SOUNDBOARD_SOUND_CONTENT_TYPES[format], durationMs};
	}

	private async uploadSound(soundId: SoundboardSoundID, probed: ProbedSound): Promise<void> {
		const key = `soundboard-sounds/${soundId}`;
		try {
			await this.storageService.uploadObject({
				bucket: Config.s3.buckets.cdn,
				key,
				body: new Uint8Array(probed.bytes),
				contentType: probed.contentType,
			});
		} catch (error) {
			Logger.error({error, key}, 'Failed to upload soundboard sound');
			throw InputValidationError.fromCode('sound', ValidationErrorCodes.SOUNDBOARD_SOUND_UPLOAD_FAILED);
		}
	}

	private async setSoundboardFeature(guildId: GuildID, enabled: boolean): Promise<void> {
		const guild = await this.guildRepository.findUnique(guildId);
		if (!guild) return;
		const features = new Set(guild.features);
		if (enabled) features.add(GuildFeatures.SOUNDBOARD);
		else features.delete(GuildFeatures.SOUNDBOARD);
		const updated = await this.guildRepository.upsertPartial(guildId, {features}, guild.toRow());
		await this.gatewayService.dispatchGuild({
			guildId,
			event: 'GUILD_UPDATE',
			data: mapGuildToGuildResponse(updated),
		});
	}
}
