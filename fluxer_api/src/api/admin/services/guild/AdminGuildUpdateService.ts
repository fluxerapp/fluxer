// SPDX-License-Identifier: AGPL-3.0-or-later

import {mapGuildToAdminResponse} from '@app/api/admin/models/GuildTypes';
import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {assertCustomBadgeAssignmentLimit, assertCustomBadgeIdsOfType} from '@app/api/admin/services/AdminBadgeService';
import type {AdminGuildUpdatePropagator} from '@app/api/admin/services/guild/AdminGuildUpdatePropagator';
import {createGuildID, createRoleID, createUserID, type GuildID, type UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {GuildRow} from '@app/api/database/types/GuildTypes';
import type {GuildDiscoveryRepository} from '@app/api/guild/repositories/GuildDiscoveryRepository';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {hasDiscoveryAutoApproval} from '@app/api/guild/services/GuildDiscoveryService';
import {
	GUILD_PLANNED_JOIN_WAVES_KEY,
	GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY,
	staffEditTouchesInvitePause,
} from '@app/api/guild/services/GuildInvitePauseApplier';
import type {GuildService} from '@app/api/guild/services/GuildService';
import {onGuildVisitSettingsChanged} from '@app/api/guild/visits/GuildVisitLifecycle';
import {emitGuildFeaturesChanged} from '@app/api/infrastructure/activity/GuildEvents';
import type {EntityAssetService, PreparedAssetUpload} from '@app/api/infrastructure/EntityAssetService';
import {emitGuildUpdated} from '@app/api/infrastructure/events/DomainEvents';
import type {CustomBadgeCatalog} from '@app/api/instance/custom_badges/CustomBadgeCatalog';
import {Logger} from '@app/api/Logger';
import {getGatewayService} from '@app/api/middleware/ServiceRegistry';
import {getChannelRepository} from '@app/api/middleware/ServiceSingletons';
import {endAllStagesForGuild} from '@app/api/stage/StageChannelLifecycle';
import {guildHasStageChannels} from '@app/api/stage/StageChannelsGate';
import {backfillGuildRequestToSpeak} from '@app/api/stage/StagePermissionBackfill';
import {getStageInstanceRepository} from '@app/api/stage/StageSingletons';
import {DiscoveryApplicationStatus} from '@fluxer/constants/src/DiscoveryConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {UnknownGuildRoleError} from '@fluxer/errors/src/domains/guild/UnknownGuildRoleError';
import type {
	ClearGuildFieldsRequest,
	TransferGuildOwnershipRequest,
	UpdateGuildNameRequest,
	UpdateGuildSettingsRequest,
} from '@fluxer/schema/src/domains/admin/AdminGuildSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

interface AdminGuildUpdateServiceDeps {
	guildRepository: GuildRepository;
	discoveryRepository: GuildDiscoveryRepository;
	entityAssetService: EntityAssetService;
	auditService: AdminAuditService;
	updatePropagator: AdminGuildUpdatePropagator;
	guildService: Pick<GuildService, 'withUpdateLock'>;
	customBadgeCatalog: Pick<CustomBadgeCatalog, 'getByIds' | 'state'>;
	schedule: Pick<IKVProvider, 'zadd' | 'zrem' | 'sadd' | 'srem'>;
}

function sameMinute(a: Date, b: Date | null): boolean {
	return b !== null && Math.floor(a.getTime() / 60_000) === Math.floor(b.getTime() / 60_000);
}

export class AdminGuildUpdateService {
	constructor(private readonly deps: AdminGuildUpdateServiceDeps) {}

	async updateGuildFeatures({
		guildId,
		addFeatures,
		removeFeatures,
		plannedJoinWavesUntil,
		adminUserId,
		auditLogReason,
	}: {
		guildId: GuildID;
		addFeatures: Array<string>;
		removeFeatures: Array<string>;
		plannedJoinWavesUntil?: Date | null;
		adminUserId: UserID;
		auditLogReason: string | null;
	}) {
		const {guildRepository, discoveryRepository, auditService, updatePropagator, guildService, schedule} = this.deps;
		const {guild, newFeatures, updatedGuild} = await guildService.withUpdateLock(guildId, async () => {
			const guild = await guildRepository.findUnique(guildId);
			if (!guild) {
				throw new UnknownGuildError();
			}
			let wavesUntil = plannedJoinWavesUntil;
			if (wavesUntil && wavesUntil.getTime() <= Date.now()) {
				if (!sameMinute(wavesUntil, guild.plannedJoinWavesUntil)) {
					throw InputValidationError.create('planned_join_waves_until', 'The end date must be in the future');
				}
				wavesUntil = undefined;
			}
			const newFeatures = new Set(guild.features);
			for (const feature of addFeatures) {
				newFeatures.add(feature);
			}
			for (const feature of removeFeatures) {
				newFeatures.delete(feature);
			}
			if (
				hasDiscoveryAutoApproval(newFeatures) &&
				!newFeatures.has(GuildFeatures.DISCOVERABLE) &&
				!removeFeatures.includes(GuildFeatures.DISCOVERABLE) &&
				guild.memberCount >= Config.discovery.minMemberCount
			) {
				const application = await discoveryRepository.findByGuildId(guildId);
				if (application?.status === DiscoveryApplicationStatus.PENDING) {
					newFeatures.add(GuildFeatures.DISCOVERABLE);
					newFeatures.add(GuildFeatures.VISITS_ENABLED);
				}
			}
			const patch: Partial<GuildRow> = {features: newFeatures};
			if (staffEditTouchesInvitePause(guild, [...addFeatures, ...removeFeatures])) {
				patch.invites_paused_until = null;
			}
			const hasWaves = newFeatures.has(GuildFeatures.PLANNED_JOIN_WAVES);
			if (hasWaves) {
				if (wavesUntil !== undefined) patch.planned_join_waves_until = wavesUntil;
			} else if (wavesUntil != null) {
				throw InputValidationError.create(
					'planned_join_waves_until',
					'Planned join waves must be on to set an end date',
				);
			} else if (guild.plannedJoinWavesUntil !== null) {
				patch.planned_join_waves_until = null;
			}
			if (hasWaves) {
				await schedule.sadd(GUILD_PLANNED_JOIN_WAVES_KEY, guildId.toString());
			}
			if (patch.planned_join_waves_until) {
				await schedule.zadd(
					GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY,
					patch.planned_join_waves_until.getTime(),
					guildId.toString(),
				);
			}
			const updatedGuild = await guildRepository.upsertPartial(guildId, patch, guild.toRow());
			if (patch.planned_join_waves_until === null && guild.plannedJoinWavesUntil !== null) {
				await schedule.zrem(GUILD_PLANNED_JOIN_WAVES_SCHEDULE_KEY, guildId.toString());
			}
			if (!hasWaves && guild.features.has(GuildFeatures.PLANNED_JOIN_WAVES)) {
				await schedule.srem(GUILD_PLANNED_JOIN_WAVES_KEY, guildId.toString());
			}
			return {guild, newFeatures, updatedGuild};
		});
		await onGuildVisitSettingsChanged({guildId, before: guild, after: updatedGuild});
		await this.applyStageChannelsChange(guildId, guild.features, updatedGuild.features);
		await updatePropagator.dispatchGuildUpdate(guildId, updatedGuild, {
			adminUserId,
			reconcileDiscoveryFeature: true,
		});
		await emitGuildFeaturesChanged({
			previous: guild,
			updated: updatedGuild,
			actorId: adminUserId,
			source: 'staff',
		});
		emitGuildUpdated({previous: guild, updated: updatedGuild, actorId: adminUserId});
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'update_features',
			auditLogReason,
			metadata: new Map([
				['add_features', addFeatures.join(',')],
				['remove_features', removeFeatures.join(',')],
				['new_features', Array.from(newFeatures).join(',')],
				['planned_join_waves_until', updatedGuild.plannedJoinWavesUntil?.toISOString() ?? ''],
			]),
		});
		return {
			guild: mapGuildToAdminResponse(updatedGuild),
		};
	}

	private async applyStageChannelsChange(
		guildId: GuildID,
		before: ReadonlySet<string>,
		after: ReadonlySet<string>,
	): Promise<void> {
		const had = guildHasStageChannels(before);
		const has = guildHasStageChannels(after);
		try {
			if (!before.has(GuildFeatures.STAGE_CHANNELS) && after.has(GuildFeatures.STAGE_CHANNELS)) {
				await backfillGuildRequestToSpeak({
					guildId,
					guildRepository: this.deps.guildRepository,
					channelRepository: getChannelRepository(),
					gatewayService: getGatewayService(),
				});
			}
			if (had && !has) {
				await endAllStagesForGuild({
					guildId,
					gatewayService: getGatewayService(),
					repository: getStageInstanceRepository(),
				});
			}
		} catch (error) {
			Logger.error({error, guildId: guildId.toString()}, 'Failed to apply a stage channels feature change');
		}
	}

	async updateGuildBadges({
		guildId,
		badgeIds,
		adminUserId,
		auditLogReason,
	}: {
		guildId: GuildID;
		badgeIds: ReadonlyArray<bigint>;
		adminUserId: UserID;
		auditLogReason: string | null;
	}) {
		const {guildRepository, auditService, updatePropagator, guildService, customBadgeCatalog} = this.deps;
		await assertCustomBadgeIdsOfType(customBadgeCatalog, 'guild', badgeIds);
		const assigned = new Set(badgeIds);
		const {max_per_guild: maxPerGuild} = await customBadgeCatalog.state();
		const updatedGuild = await guildService.withUpdateLock(guildId, async () => {
			const guild = await guildRepository.findUnique(guildId);
			if (!guild) {
				throw new UnknownGuildError();
			}
			assertCustomBadgeAssignmentLimit(guild.badgeIds, assigned, maxPerGuild);
			return guildRepository.upsertPartial(guildId, {badge_ids: assigned.size > 0 ? assigned : null}, guild.toRow());
		});
		await updatePropagator.dispatchGuildUpdate(guildId, updatedGuild);
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'update_guild_badges',
			auditLogReason,
			metadata: new Map([['badge_ids', Array.from(assigned).join(',')]]),
		});
	}

	async clearGuildFields(data: ClearGuildFieldsRequest, adminUserId: UserID, auditLogReason: string | null) {
		const {guildRepository, entityAssetService, auditService, updatePropagator} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const guild = await guildRepository.findUnique(guildId);
		if (!guild) {
			throw new UnknownGuildError();
		}
		const patch: Partial<GuildRow> = {};
		const preparedAssets: Array<PreparedAssetUpload> = [];
		const imageFields = {
			icon: {previousHash: guild.iconHash, patchField: 'icon_hash'},
			banner: {previousHash: guild.bannerHash, patchField: 'banner_hash'},
			splash: {previousHash: guild.splashHash, patchField: 'splash_hash'},
			embed_splash: {previousHash: guild.embedSplashHash, patchField: 'embed_splash_hash'},
		} as const;
		for (const field of data.fields) {
			const {previousHash, patchField} = imageFields[field];
			const prepared = await entityAssetService.prepareAssetUpload({
				assetType: field,
				entityType: 'guild',
				entityId: guildId,
				previousHash,
				base64Image: null,
				errorPath: field,
			});
			preparedAssets.push(prepared);
			patch[patchField] = prepared.newHash;
		}
		const updatedGuild =
			Object.keys(patch).length === 0 ? guild : await guildRepository.upsertPartial(guildId, patch, guild.toRow());
		const commitResults = await Promise.allSettled(
			preparedAssets.map((prepared) => entityAssetService.commitAssetChange(prepared)),
		);
		for (const [index, result] of commitResults.entries()) {
			if (result.status === 'fulfilled') continue;
			Logger.error(
				{error: result.reason, guildId, previousS3Key: preparedAssets[index].previousS3Key},
				'Failed to queue cleared guild asset for deletion after successful DB update',
			);
		}
		await updatePropagator.dispatchGuildUpdate(guildId, updatedGuild);
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'clear_fields',
			auditLogReason,
			metadata: new Map([['fields', data.fields.join(',')]]),
		});
	}

	async clearRoleIcon(
		data: {guild_id: bigint; role_id: bigint},
		adminUserId: UserID,
		auditLogReason: string | null,
	): Promise<void> {
		const {guildRepository, entityAssetService, auditService, updatePropagator} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const roleId = createRoleID(data.role_id);
		const role = await guildRepository.getRole(roleId, guildId);
		if (!role) {
			throw new UnknownGuildRoleError();
		}
		const prepared = await entityAssetService.prepareAssetUpload({
			assetType: 'role_icon',
			entityType: 'role',
			entityId: roleId,
			guildId,
			previousHash: role.iconHash,
			base64Image: null,
			errorPath: 'icon',
		});
		const updatedRole = await guildRepository.upsertRole(
			{...role.toRow(), icon_hash: null, unicode_emoji: null},
			role.toRow(),
		);
		try {
			await entityAssetService.commitAssetChange(prepared);
		} catch (error) {
			Logger.error(
				{error, guildId, previousS3Key: prepared.previousS3Key},
				'Failed to queue cleared role icon for deletion after successful DB update',
			);
		}
		await updatePropagator.dispatchGuildRoleUpdate(guildId, updatedRole);
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'clear_role_icon',
			auditLogReason,
			metadata: new Map(
				[
					['role_id', roleId.toString()],
					['icon_hash', role.iconHash],
					['unicode_emoji', role.unicodeEmoji],
				].filter((entry): entry is [string, string] => entry[1] !== null),
			),
		});
	}

	async updateGuildName(data: UpdateGuildNameRequest, adminUserId: UserID, auditLogReason: string | null) {
		const {guildRepository, auditService, updatePropagator} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const guild = await guildRepository.findUnique(guildId);
		if (!guild) {
			throw new UnknownGuildError();
		}
		const oldName = guild.name;
		const updatedGuild = await guildRepository.upsertPartial(guildId, {name: data.name}, guild.toRow());
		await updatePropagator.dispatchGuildUpdate(guildId, updatedGuild);
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'update_name',
			auditLogReason,
			metadata: new Map([
				['old_name', oldName],
				['new_name', data.name],
			]),
		});
		return {
			guild: mapGuildToAdminResponse(updatedGuild),
		};
	}

	async updateGuildSettings(data: UpdateGuildSettingsRequest, adminUserId: UserID, auditLogReason: string | null) {
		const {guildRepository, auditService, updatePropagator} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const guild = await guildRepository.findUnique(guildId);
		if (!guild) {
			throw new UnknownGuildError();
		}
		const patch: Partial<GuildRow> = {};
		const metadata = new Map<string, string>();
		if (data.verification_level !== undefined) {
			patch.verification_level = data.verification_level;
			metadata.set('verification_level', data.verification_level.toString());
		}
		if (data.mfa_level !== undefined) {
			patch.mfa_level = data.mfa_level;
			metadata.set('mfa_level', data.mfa_level.toString());
		}
		if (data.nsfw_level !== undefined) {
			patch.nsfw_level = data.nsfw_level;
			metadata.set('nsfw_level', data.nsfw_level.toString());
		}
		if (data.nsfw !== undefined) {
			patch.nsfw = data.nsfw;
			metadata.set('nsfw', data.nsfw.toString());
		}
		if (data.content_warning_level !== undefined) {
			patch.content_warning_level = data.content_warning_level;
			metadata.set('content_warning_level', data.content_warning_level.toString());
		}
		if (data.content_warning_text !== undefined) {
			patch.content_warning_text = data.content_warning_text;
			metadata.set('content_warning_text', data.content_warning_text ?? '');
		}
		if (data.explicit_content_filter !== undefined) {
			patch.explicit_content_filter = data.explicit_content_filter;
			metadata.set('explicit_content_filter', data.explicit_content_filter.toString());
		}
		if (data.default_message_notifications !== undefined) {
			patch.default_message_notifications = data.default_message_notifications;
			metadata.set('default_message_notifications', data.default_message_notifications.toString());
		}
		if (data.disabled_operations !== undefined) {
			patch.disabled_operations = data.disabled_operations;
			metadata.set('disabled_operations', data.disabled_operations.toString());
		}
		if (data.max_stage_video_channel_users !== undefined) {
			patch.max_stage_video_channel_users = data.max_stage_video_channel_users;
			metadata.set('max_stage_video_channel_users', data.max_stage_video_channel_users?.toString() ?? '');
		}
		const updatedGuild =
			Object.keys(patch).length === 0 ? guild : await guildRepository.upsertPartial(guildId, patch, guild.toRow());
		if (updatedGuild !== guild) {
			await onGuildVisitSettingsChanged({guildId, before: guild, after: updatedGuild});
		}
		await updatePropagator.dispatchGuildUpdate(guildId, updatedGuild);
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'update_settings',
			auditLogReason,
			metadata,
		});
		return {
			guild: mapGuildToAdminResponse(updatedGuild),
		};
	}

	async transferGuildOwnership(
		data: TransferGuildOwnershipRequest,
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {guildRepository, auditService, updatePropagator} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const guild = await guildRepository.findUnique(guildId);
		if (!guild) {
			throw new UnknownGuildError();
		}
		const newOwnerId = createUserID(data.new_owner_id);
		const oldOwnerId = guild.ownerId;
		const updatedGuild = await guildRepository.upsertPartial(
			guildId,
			{owner_id: newOwnerId},
			guild.toRow(),
			oldOwnerId,
		);
		await updatePropagator.dispatchGuildUpdate(guildId, updatedGuild);
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild',
			targetId: BigInt(guildId),
			action: 'transfer_ownership',
			auditLogReason,
			metadata: new Map([
				['old_owner_id', oldOwnerId.toString()],
				['new_owner_id', newOwnerId.toString()],
			]),
		});
		return {
			guild: mapGuildToAdminResponse(updatedGuild),
		};
	}
}
