// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import {createChannelID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {takeBulkMentionSlot} from '@app/api/channel/services/message/BulkMentionAdmission';
import type {StageInstanceRow} from '@app/api/database/types/StageTypes';
import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {GatewayVoiceStateWire, StageInstanceWire} from '@app/api/infrastructure/GatewayService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import {Logger} from '@app/api/Logger';
import type {Channel} from '@app/api/models/Channel';
import {endAllStagesForGuild, endStageForDeletedChannel} from '@app/api/stage/StageChannelLifecycle';
import {assertGuildHasStageChannels} from '@app/api/stage/StageChannelsGate';
import type {StageInstanceRepository} from '@app/api/stage/StageInstanceRepository';
import type {StageMessageService} from '@app/api/stage/StageMessageService';
import type {StageRelayClient} from '@app/api/stage/StageRelayClient';
import {scheduleStageRelaySync} from '@app/api/stage/StageRelaySync';
import type {StageRoomAssigner} from '@app/api/stage/StageRoomAssigner';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import type {FluxerVoiceStageClose} from '@app/api/voice/FluxerVoiceStageEngine';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {
	canManageStageSpeakers,
	isStageModerator,
	STAGE_LIMITS,
	StageInstancePrivacyLevel,
	type StageInstanceRemoveReason,
	StageInstanceRemoveReasons,
	type StageVoiceTransition,
	StageVoiceTransitions,
} from '@fluxer/constants/src/StageConstants';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {RateLimitError} from '@fluxer/errors/src/domains/core/RateLimitError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {ChannelMustBeStageError} from '@fluxer/errors/src/domains/stage/ChannelMustBeStageError';
import {RequestToSpeakTimestampInvalidError} from '@fluxer/errors/src/domains/stage/RequestToSpeakTimestampInvalidError';
import {StageAlreadyOpenError} from '@fluxer/errors/src/domains/stage/StageAlreadyOpenError';
import {StagePrivacyLevelUnsupportedError} from '@fluxer/errors/src/domains/stage/StagePrivacyLevelUnsupportedError';
import {UnknownGuildScheduledEventError} from '@fluxer/errors/src/domains/stage/UnknownGuildScheduledEventError';
import {UnknownStageInstanceError} from '@fluxer/errors/src/domains/stage/UnknownStageInstanceError';
import {UnknownVoiceStateError} from '@fluxer/errors/src/domains/stage/UnknownVoiceStateError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import type {
	VoiceStateUpdateSelfRequest,
	VoiceStateUpdateUserRequest,
} from '@fluxer/schema/src/domains/stage/GuildVoiceStateSchemas';
import type {
	StageInstanceCreateRequest,
	StageInstanceResponse,
	StageInstanceUpdateRequest,
} from '@fluxer/schema/src/domains/stage/StageInstanceSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {IRateLimitService} from '@pkgs/rate_limit/src/IRateLimitService';

const HAND_TOGGLE_INTERVAL_SECONDS = 2;
const GATEWAY_REMOVE_ATTEMPTS = 3;
const VOICE_STATE_LOOKUP_LIMIT = 10;
const VOICE_STATE_LOOKUP_WINDOW_MS = 60_000;
const TOPIC_LOCK_TTL_SECONDS = 10;
const TOPIC_LOCK_RETRY_MS = 20;
const TOPIC_LOCK_ATTEMPTS = 250;

function mapStageInstanceToResponse(row: StageInstanceRow): StageInstanceResponse {
	return {
		id: row.id.toString(),
		guild_id: row.guild_id.toString(),
		channel_id: row.channel_id.toString(),
		topic: row.topic,
		privacy_level: StageInstancePrivacyLevel.GUILD_ONLY,
		discoverable_disabled: true,
		guild_scheduled_event_id: null,
	};
}

function toWire(row: StageInstanceRow): StageInstanceWire {
	return mapStageInstanceToResponse(row);
}

export interface StageServiceDependencies {
	guildRepository: GuildRepository;
	channelRepository: ChannelRepository;
	userRepository: UserRepository;
	gatewayService: IGatewayService;
	guildAuditLogService: GuildAuditLogService;
	snowflakeService: ISnowflakeService;
	repository: StageInstanceRepository;
	messages: StageMessageService;
	kv: IKVProvider;
	rateLimitService: IRateLimitService;
	roomAssigner: StageRoomAssigner | null;
	relayClient: StageRelayClient;
	fluxerVoice?: StageFluxerVoiceRooms | null;
}

export interface StageFluxerVoiceRooms {
	runs(guildId: GuildID, channelId: ChannelID): Promise<boolean>;
	enrolled(guildId: GuildID): Promise<boolean>;
	close(guildId: GuildID, channelId: ChannelID, since: number | null): Promise<FluxerVoiceStageClose>;
}

export class StageService {
	constructor(private readonly deps: StageServiceDependencies) {}

	async listGuildInstances(guildId: GuildID): Promise<Array<StageInstanceResponse>> {
		try {
			return (await this.deps.repository.listByGuild(guildId)).map(mapStageInstanceToResponse);
		} catch (error) {
			Logger.error({error, guildId: guildId.toString()}, 'Failed to load stage instances for a guild');
			return [];
		}
	}

	async getInstance({userId, channelId}: {userId: UserID; channelId: ChannelID}): Promise<StageInstanceResponse> {
		const {channel, guildId} = await this.loadStageChannel(channelId, userId);
		const row = await this.deps.repository.get(guildId, channel.id);
		if (!row) throw new UnknownStageInstanceError();
		return mapStageInstanceToResponse(row);
	}

	async createInstance({
		userId,
		data,
		auditLogReason,
	}: {
		userId: UserID;
		data: StageInstanceCreateRequest;
		auditLogReason: string | null;
	}): Promise<StageInstanceResponse> {
		const {channel, guildId, permissions, memberCount} = await this.loadStageChannel(
			createChannelID(data.channel_id),
			userId,
		);
		if (!isStageModerator(permissions)) throw new MissingPermissionsError();
		if (data.privacy_level === StageInstancePrivacyLevel.PUBLIC) throw new StagePrivacyLevelUnsupportedError();
		if (data.guild_scheduled_event_id != null) throw new UnknownGuildScheduledEventError();
		const notifyRequested = data.send_start_notification === true;
		if (notifyRequested && !hasPermission(permissions, Permissions.MENTION_EVERYONE)) {
			throw new MissingPermissionsError();
		}
		const notify =
			notifyRequested && (await takeBulkMentionSlot(this.deps.rateLimitService, guildId, memberCount)) === null;
		const row: StageInstanceRow = {
			guild_id: guildId,
			channel_id: channel.id,
			id: await this.deps.snowflakeService.generate(),
			topic: data.topic,
			privacy_level: StageInstancePrivacyLevel.GUILD_ONLY,
			discoverable_disabled: true,
			guild_scheduled_event_id: null,
			started_by: userId,
			created_at: new Date(),
		};
		if (!(await this.deps.repository.create(row))) throw new StageAlreadyOpenError();
		try {
			await this.deps.gatewayService.stageInstancePut({
				guildId,
				instance: toWire(row),
				actorId: userId,
				promoteActor: true,
			});
		} catch (error) {
			await this.deps.repository.deleteIfId(guildId, channel.id, row.id).catch(() => false);
			await this.removeFromGateway({
				guildId,
				channelId: channel.id,
				instanceId: row.id,
				reason: StageInstanceRemoveReasons.DELETE,
				disconnectAll: false,
			});
			throw error;
		}
		await this.deps.guildAuditLogService
			.createBuilder(guildId, userId)
			.withAction(AuditLogActionType.STAGE_INSTANCE_CREATE, row.id.toString())
			.withMetadata({channel_id: channel.id.toString()})
			.withChanges(
				this.deps.guildAuditLogService.computeChanges(null, {
					topic: row.topic,
					privacy_level: row.privacy_level,
				}),
			)
			.withReason(auditLogReason)
			.commit();
		await this.deps.messages.postStart(channel, userId, row.topic, notify);
		return mapStageInstanceToResponse(row);
	}

	async updateInstance({
		userId,
		channelId,
		data,
		auditLogReason,
	}: {
		userId: UserID;
		channelId: ChannelID;
		data: StageInstanceUpdateRequest;
		auditLogReason: string | null;
	}): Promise<StageInstanceResponse> {
		const {channel, guildId, permissions} = await this.loadStageChannel(channelId, userId);
		if (!isStageModerator(permissions)) throw new MissingPermissionsError();
		if (data.privacy_level === StageInstancePrivacyLevel.PUBLIC) throw new StagePrivacyLevelUnsupportedError();
		const outcome = await this.withTopicLock(channel.id, async () => {
			const current = await this.deps.repository.get(guildId, channel.id);
			if (!current) throw new UnknownStageInstanceError();
			const topic = data.topic ?? current.topic;
			if (topic === current.topic) return {current, updated: null};
			const updated = await this.deps.repository.update(current, {
				topic,
				privacyLevel: StageInstancePrivacyLevel.GUILD_ONLY,
			});
			if (!updated) throw new UnknownStageInstanceError();
			await this.deps.gatewayService.stageInstancePut({
				guildId,
				instance: toWire(updated),
				actorId: userId,
				promoteActor: false,
				updateOnly: true,
			});
			return {current, updated};
		});
		const {current, updated} = outcome;
		if (!updated) return mapStageInstanceToResponse(current);
		await this.deps.guildAuditLogService
			.createBuilder(guildId, userId)
			.withAction(AuditLogActionType.STAGE_INSTANCE_UPDATE, updated.id.toString())
			.withMetadata({channel_id: channel.id.toString()})
			.withChanges(this.deps.guildAuditLogService.computeChanges({topic: current.topic}, {topic: updated.topic}))
			.withReason(auditLogReason)
			.commit();
		await this.deps.messages.postTopic(channel, userId, updated.topic);
		return mapStageInstanceToResponse(updated);
	}

	async deleteInstance({
		userId,
		channelId,
		disconnectAll,
		auditLogReason,
	}: {
		userId: UserID;
		channelId: ChannelID;
		disconnectAll: boolean;
		auditLogReason: string | null;
	}): Promise<void> {
		const {channel, guildId, permissions} = await this.loadStageChannel(channelId, userId);
		if (!isStageModerator(permissions)) throw new MissingPermissionsError();
		const current = await this.deps.repository.get(guildId, channel.id);
		if (!current) throw new UnknownStageInstanceError();
		if (!(await this.deps.repository.deleteIfId(guildId, channel.id, current.id))) {
			throw new UnknownStageInstanceError();
		}
		await this.removeFromGateway({
			guildId,
			channelId: channel.id,
			instanceId: current.id,
			reason: StageInstanceRemoveReasons.DELETE,
			disconnectAll,
		});
		await this.deps.guildAuditLogService
			.createBuilder(guildId, userId)
			.withAction(AuditLogActionType.STAGE_INSTANCE_DELETE, current.id.toString())
			.withMetadata({channel_id: channel.id.toString()})
			.withChanges(
				this.deps.guildAuditLogService.computeChanges(
					{topic: current.topic, privacy_level: current.privacy_level},
					null,
				),
			)
			.withReason(auditLogReason)
			.commit();
		await this.deps.messages.postEnd(channel, userId, current.topic);
	}

	async autoClose({
		guildId,
		channelId,
		instanceId,
	}: {
		guildId: GuildID;
		channelId: ChannelID;
		instanceId: bigint;
	}): Promise<boolean> {
		const current = await this.deps.repository.get(guildId, channelId);
		if (!current || current.id !== instanceId) return false;
		if (!(await this.deps.repository.deleteIfId(guildId, channelId, instanceId))) return false;
		await this.removeFromGateway({
			guildId,
			channelId,
			instanceId,
			reason: StageInstanceRemoveReasons.AUTO,
			disconnectAll: false,
		});
		const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
		if (channel && current.started_by) {
			await this.deps.messages.postAutoEnd(channel, current.started_by, current.topic);
		}
		return true;
	}

	async staleInstances({
		guildId,
		instances,
	}: {
		guildId: GuildID;
		instances: Array<{channelId: ChannelID; instanceId: bigint}>;
	}): Promise<Array<ChannelID>> {
		const stale: Array<ChannelID> = [];
		for (const {channelId, instanceId} of instances) {
			const current = await this.deps.repository.get(guildId, channelId);
			if (!current || current.id !== instanceId) stale.push(channelId);
		}
		return stale;
	}

	private async removeFromGateway(params: {
		guildId: GuildID;
		channelId: ChannelID;
		instanceId: bigint;
		reason: StageInstanceRemoveReason;
		disconnectAll: boolean;
	}): Promise<void> {
		for (let attempt = 1; attempt <= GATEWAY_REMOVE_ATTEMPTS; attempt += 1) {
			try {
				await this.deps.gatewayService.stageInstanceRemove(params);
				return;
			} catch (error) {
				if (attempt === GATEWAY_REMOVE_ATTEMPTS) {
					Logger.error(
						{
							error,
							guildId: params.guildId.toString(),
							channelId: params.channelId.toString(),
							instanceId: params.instanceId.toString(),
						},
						'Failed to end a stage in the gateway, the gateway check will end it',
					);
				}
			}
		}
	}

	private async withTopicLock<T>(channelId: ChannelID, run: () => Promise<T>): Promise<T> {
		const key = `stage:${channelId}:topic_lock`;
		const token = crypto.randomUUID();
		for (let attempt = 0; attempt < TOPIC_LOCK_ATTEMPTS; attempt += 1) {
			if (await this.deps.kv.acquireLock(key, token, TOPIC_LOCK_TTL_SECONDS)) {
				try {
					return await run();
				} finally {
					await this.deps.kv.releaseLock(key, token).catch(() => false);
				}
			}
			await new Promise((resolve) => setTimeout(resolve, TOPIC_LOCK_RETRY_MS));
		}
		throw new Error(`Timed out waiting for the stage topic lock of channel ${channelId}`);
	}

	async closeRooms({
		guildId,
		channelId,
		since,
	}: {
		guildId: GuildID;
		channelId: ChannelID;
		since: number | null;
	}): Promise<void> {
		const fluxerVoice = this.deps.fluxerVoice;
		if (fluxerVoice != null) {
			if ((await fluxerVoice.close(guildId, channelId, since)) !== 'none') return;
			if ((await fluxerVoice.runs(guildId, channelId)) || (await fluxerVoice.enrolled(guildId))) {
				const liveKitRooms = (await this.deps.roomAssigner?.listRooms(channelId)) ?? [];
				if (liveKitRooms.length === 0) return;
			}
		}
		if (!this.deps.roomAssigner) return;
		await this.deps.roomAssigner.closeAll(guildId, channelId, since);
	}

	async removeForChannelDelete(channel: Channel): Promise<void> {
		await endStageForDeletedChannel({
			channel,
			gatewayService: this.deps.gatewayService,
			repository: this.deps.repository,
		});
	}

	async removeAllForGuild(guildId: GuildID): Promise<void> {
		await endAllStagesForGuild({guildId, gatewayService: this.deps.gatewayService, repository: this.deps.repository});
	}

	async getVoiceState({
		userId,
		guildId,
		targetId,
	}: {
		userId: UserID;
		guildId: GuildID;
		targetId: UserID;
	}): Promise<GatewayVoiceStateWire> {
		const guild = await this.deps.guildRepository.findUnique(guildId);
		if (!guild) throw new UnknownGuildError();
		if (!(await this.deps.gatewayService.hasGuildMember({guildId, userId}))) throw new UnknownGuildError();
		if (targetId !== userId) await this.assertVoiceStateLookupAllowed(guildId, userId);
		const state = await this.deps.gatewayService.voiceStateGet({guildId, userId: targetId});
		if (!state?.channel_id) throw new UnknownVoiceStateError();
		if (targetId !== userId) {
			const permissions = await this.permissionsOf(guildId, userId, createChannelID(BigInt(state.channel_id)));
			if (!hasPermission(permissions, Permissions.VIEW_CHANNEL) || !hasPermission(permissions, Permissions.CONNECT)) {
				throw new UnknownVoiceStateError();
			}
		}
		return state;
	}

	async updateSelfVoiceState({
		userId,
		guildId,
		data,
	}: {
		userId: UserID;
		guildId: GuildID;
		data: VoiceStateUpdateSelfRequest;
	}): Promise<void> {
		const {channel, permissions} = await this.loadStageChannel(createChannelID(data.channel_id), userId, guildId);
		const canMute = canManageStageSpeakers(permissions);
		const canRequest = hasPermission(permissions, Permissions.REQUEST_TO_SPEAK);
		let requestTimestamp: string | null | undefined;
		if (data.request_to_speak_timestamp !== undefined) {
			if (data.request_to_speak_timestamp === null) {
				requestTimestamp = null;
			} else {
				if (!canRequest) throw new MissingPermissionsError();
				requestTimestamp = normalizeRequestTimestamp(data.request_to_speak_timestamp);
				await this.assertHandToggleAllowed(channel.id, userId);
			}
		}
		const user = await this.deps.userRepository.findUnique(userId);
		if (!user) throw new UnknownUserError();
		const result = await this.deps.gatewayService.voiceStageUpdate({
			guildId,
			channelId: channel.id,
			targetId: userId,
			actorId: userId,
			...(data.suppress !== undefined ? {suppress: data.suppress} : {}),
			...(requestTimestamp !== undefined ? {requestTimestamp} : {}),
			actorCanMute: canMute,
			actorCanRequest: canRequest,
			actorIsModerator: isStageModerator(permissions),
			targetIsBot: user.isBot,
		});
		await this.afterTransition(channel, guildId, userId, result.transition, data.silent === true);
	}

	async updateUserVoiceState({
		userId,
		guildId,
		targetId,
		data,
	}: {
		userId: UserID;
		guildId: GuildID;
		targetId: UserID;
		data: VoiceStateUpdateUserRequest;
	}): Promise<void> {
		const {channel, permissions} = await this.loadStageChannel(createChannelID(data.channel_id), userId, guildId);
		if (!canManageStageSpeakers(permissions)) throw new MissingPermissionsError();
		const target = await this.deps.userRepository.findUnique(targetId);
		if (!target) throw new UnknownUserError();
		const result = await this.deps.gatewayService.voiceStageUpdate({
			guildId,
			channelId: channel.id,
			targetId,
			actorId: userId,
			...(data.suppress !== undefined ? {suppress: data.suppress} : {}),
			actorCanMute: true,
			actorCanRequest: hasPermission(permissions, Permissions.REQUEST_TO_SPEAK),
			actorIsModerator: isStageModerator(permissions),
			targetIsBot: target.isBot,
		});
		await this.afterTransition(channel, guildId, targetId, result.transition);
	}

	scheduleRelaySync(guildId: GuildID, channelId: ChannelID): void {
		scheduleStageRelaySync({
			guildId,
			channelId,
			gatewayService: this.deps.gatewayService,
			assigner: this.deps.roomAssigner,
			relayClient: this.deps.relayClient,
		});
	}

	private runsOnFluxerVoice(guildId: GuildID, channelId: ChannelID): Promise<boolean> {
		return Promise.resolve(this.deps.fluxerVoice?.runs(guildId, channelId) ?? false).catch((error) => {
			Logger.warn(
				{error, channelId: channelId.toString()},
				'Could not determine the engine of a stage, taking LiveKit',
			);
			return false;
		});
	}

	private async syncLiveKitRelay(guildId: GuildID, channelId: ChannelID): Promise<void> {
		if (await this.runsOnFluxerVoice(guildId, channelId)) return;
		this.scheduleRelaySync(guildId, channelId);
	}

	private async afterTransition(
		channel: Channel,
		guildId: GuildID,
		targetId: UserID,
		transition: StageVoiceTransition,
		silent = false,
	): Promise<void> {
		switch (transition) {
			case StageVoiceTransitions.ACCEPT:
				await this.syncLiveKitRelay(guildId, channel.id);
				if (silent && (await this.runsOnFluxerVoice(guildId, channel.id))) return;
				await this.deps.messages.postSpeaker(channel, targetId);
				return;
			case StageVoiceTransitions.PROMOTE:
				await this.syncLiveKitRelay(guildId, channel.id);
				await this.deps.messages.postSpeaker(channel, targetId);
				return;
			case StageVoiceTransitions.RAISE:
				if (await this.runsOnFluxerVoice(guildId, channel.id)) {
					await this.deps.messages.postRaiseHand(channel, targetId);
				}
				return;
			case StageVoiceTransitions.DEMOTE:
				await this.syncLiveKitRelay(guildId, channel.id);
				return;
			default:
				return;
		}
	}

	private async assertVoiceStateLookupAllowed(guildId: GuildID, userId: UserID): Promise<void> {
		const guildPermissions = await this.deps.gatewayService.getUserPermissions({guildId, userId});
		if (canManageStageSpeakers(guildPermissions) || hasPermission(guildPermissions, Permissions.MOVE_MEMBERS)) {
			return;
		}
		const result = await this.deps.kv.checkLeakyBucketLimit(
			`stage:voice_state_lookup:${guildId}:${userId}`,
			VOICE_STATE_LOOKUP_LIMIT,
			VOICE_STATE_LOOKUP_WINDOW_MS,
			1,
		);
		if (result.allowed) return;
		const retryAfter = Math.max(1, Math.ceil(result.retryAfterMs / 1000));
		throw new RateLimitError({
			retryAfter,
			limit: VOICE_STATE_LOOKUP_LIMIT,
			resetTime: new Date(Date.now() + retryAfter * 1000),
		});
	}

	private async assertHandToggleAllowed(channelId: ChannelID, userId: UserID): Promise<void> {
		const allowed = await this.deps.kv.setnx(
			`stage:hand_toggle:${channelId}:${userId}`,
			'1',
			HAND_TOGGLE_INTERVAL_SECONDS,
		);
		if (allowed) return;
		throw new RateLimitError({
			retryAfter: HAND_TOGGLE_INTERVAL_SECONDS,
			limit: 1,
			resetTime: new Date(Date.now() + HAND_TOGGLE_INTERVAL_SECONDS * 1000),
		});
	}

	private async loadStageChannel(
		channelId: ChannelID,
		userId: UserID,
		expectedGuildId?: GuildID,
	): Promise<{channel: Channel; guildId: GuildID; permissions: bigint; memberCount: number}> {
		const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
		if (!channel?.guildId) throw new UnknownChannelError();
		if (expectedGuildId !== undefined && channel.guildId !== expectedGuildId) throw new UnknownChannelError();
		const permissions = await this.permissionsOf(channel.guildId, userId, channel.id);
		if (!hasPermission(permissions, Permissions.VIEW_CHANNEL)) throw new UnknownChannelError();
		if (channel.type !== ChannelTypes.GUILD_STAGE_VOICE) throw new ChannelMustBeStageError();
		const guild = await this.deps.guildRepository.findUnique(channel.guildId);
		if (!guild) throw new UnknownChannelError();
		assertGuildHasStageChannels(guild.features);
		return {channel, guildId: channel.guildId, permissions, memberCount: guild.memberCount};
	}

	private async permissionsOf(guildId: GuildID, userId: UserID, channelId: ChannelID): Promise<bigint> {
		return this.deps.gatewayService.getUserPermissions({guildId, userId, channelId});
	}
}

function hasPermission(permissions: bigint, permission: bigint): boolean {
	return (
		(permissions & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR || (permissions & permission) === permission
	);
}

function normalizeRequestTimestamp(value: string): string {
	const requested = Date.parse(value);
	const now = Date.now();
	if (!Number.isFinite(requested) || requested > now + STAGE_LIMITS.REQUEST_TO_SPEAK_FUTURE_MS) {
		throw new RequestToSpeakTimestampInvalidError();
	}
	return new Date(Math.max(now, requested)).toISOString();
}
