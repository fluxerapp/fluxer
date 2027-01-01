// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {
	type ChannelID,
	createInviteCode,
	createUserID,
	type GuildID,
	type InviteCode,
	type RoleID,
	type UserID,
	vanityCodeToInviteCode,
} from '@app/api/BrandedTypes';
import type {ChannelService} from '@app/api/channel/services/ChannelService';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import {THREAD_CHANNEL_TYPES, type ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {GuildService} from '@app/api/guild/services/GuildService';
import {enqueueEndGuildVisitsForCode} from '@app/api/guild/visits/GuildVisitLifecycle';
import {emitGuildJoinRefused, emitInviteCreated, emitInviteDeleted} from '@app/api/infrastructure/events/DomainEvents';
import type {InviteRepository} from '@app/api/invite/InviteRepository';
import {assertCanAttachInviteRoles, dedupeRoleIds, resolveInviteJoinRoleIds} from '@app/api/invite/InviteRoleAccess';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import {Invite} from '@app/api/models/Invite';
import {assertAccountNotLimited} from '@app/api/user/AccountLimit';
import {assertTierAllows, NO_TIER_CONTEXT, type TierContext} from '@app/api/user/AccountTier';
import * as RandomUtils from '@app/api/utils/RandomUtils';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {ChannelTypes, InviteTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures, GuildOperations, JoinSourceTypes} from '@fluxer/constants/src/GuildConstants';
import {MAX_GUILD_INVITES} from '@fluxer/constants/src/LimitConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InvalidChannelTypeError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeError';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {InternalServerError} from '@fluxer/errors/src/domains/core/InternalServerError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {MaxGuildInvitesError} from '@fluxer/errors/src/domains/guild/MaxGuildInvitesError';
import {InvitesDisabledError} from '@fluxer/errors/src/domains/invite/InvitesDisabledError';
import {TemporaryInviteRequiresPresenceError} from '@fluxer/errors/src/domains/invite/TemporaryInviteRequiresPresenceError';
import {UnknownInviteError} from '@fluxer/errors/src/domains/invite/UnknownInviteError';
import type {
	GroupDmInviteMetadataResponse,
	GuildInviteMetadataResponse,
} from '@fluxer/schema/src/domains/invite/InviteSchemas';

const INVITE_USE_RESERVATION_EXTRA_ATTEMPTS = 8;
const INVITE_CODE_ATTEMPTS = 5;

interface GetChannelInvitesParams {
	userId: UserID;
	viewer: ThreadViewer;
	channelId: ChannelID;
}

interface GetGuildInvitesParams {
	userId: UserID;
	guildId: GuildID;
}

interface CreateInviteParams {
	inviterId: UserID;
	viewer: ThreadViewer;
	channelId: ChannelID;
	maxUses: number;
	maxAge: number;
	unique: boolean;
	temporary?: boolean;
	roleIds?: ReadonlyArray<RoleID>;
}

interface AcceptInviteParams {
	userId: UserID;
	inviteCode: InviteCode;
	requestCache: RequestCache;
	tierContext: TierContext;
	ip?: string | null;
}

interface DeleteInviteParams {
	userId: UserID;
	viewer: ThreadViewer;
	inviteCode: InviteCode;
}

interface SerializedInviteForAudit {
	[key: string]: string | number | boolean | null;
	code: string;
	channel_id: string | null;
	guild_id: string | null;
	inviter_id: string | null;
	uses: number;
	max_uses: number;
	max_age: number;
	temporary: boolean;
	role_ids: string | null;
	created_at: string;
}

interface ReusableInviteCriteria {
	channelId?: ChannelID;
	inviterId: UserID;
	maxUses: number;
	maxAge: number;
	temporary?: boolean;
	roleIds?: ReadonlySet<RoleID>;
	type?: number;
}

export class InviteService {
	constructor(
		private readonly apiContext: ApiContext,
		private inviteRepository: InviteRepository,
		private guildService: GuildService,
		private channelService: ChannelService,
		private readonly guildAuditLogService: GuildAuditLogService,
		private readonly limitConfigService: LimitConfigService,
		private readonly guildRepository: GuildRepository,
	) {}

	async findInvite(inviteCode: InviteCode): Promise<Invite | null> {
		return this.findInviteWithLowercaseFallback(inviteCode);
	}

	async getInvite(inviteCode: InviteCode): Promise<Invite> {
		const invite = await this.findInviteWithLowercaseFallback(inviteCode);
		if (invite) {
			return invite;
		}
		throw new UnknownInviteError();
	}

	async getChannelInvites({userId, viewer, channelId}: GetChannelInvitesParams): Promise<Array<Invite>> {
		const channel = await this.channelService.channelData.operations.getChannel({userId, viewer, channelId});
		if (!channel.guildId) {
			if (channel.type !== ChannelTypes.GROUP_DM) throw new UnknownChannelError();
			if (channel.ownerId !== userId) {
				throw new MissingPermissionsError();
			}
			return (await this.inviteRepository.listChannelInvites(channelId)).sort(
				(a, b) => b.createdAt.getTime() - a.createdAt.getTime(),
			);
		}
		const {checkPermission, guildData} = await this.guildService.getGuildAuthenticated({
			userId,
			guildId: channel.guildId,
		});
		await checkPermission(Permissions.MANAGE_CHANNELS);
		const invites = await this.inviteRepository.listChannelInvites(channelId);
		return invites
			.filter((invite) => invite.code !== guildData.vanity_url_code)
			.sort((a, b) => b.createdAt.getTime() - a.createdAt.getTime());
	}

	async getGuildInvites({userId, guildId}: GetGuildInvitesParams): Promise<Array<Invite>> {
		const {checkPermission, guildData} = await this.guildService.getGuildAuthenticated({
			userId,
			guildId,
		});
		await checkPermission(Permissions.MANAGE_GUILD);
		const invites = await this.inviteRepository.listGuildInvites(guildId);
		return invites
			.filter((invite) => invite.code !== guildData.vanity_url_code)
			.sort((a, b) => b.createdAt.getTime() - a.createdAt.getTime());
	}

	async createInvite(
		{inviterId, viewer, channelId, maxUses, maxAge, unique, temporary = false, roleIds}: CreateInviteParams,
		auditLogReason?: string | null,
	): Promise<{
		invite: Invite;
		isNew: boolean;
	}> {
		const inviter = await this.apiContext.services.users.findUnique(inviterId);
		if (inviter) assertTierAllows(inviter, TierGatedActions.INVITE_CREATE, NO_TIER_CONTEXT);
		const channel = await this.channelService.channelData.operations.getChannel({
			userId: inviterId,
			viewer,
			channelId,
		});
		if (THREAD_CHANNEL_TYPES.has(channel.type)) {
			throw new InvalidChannelTypeError();
		}
		const requestedRoleIds = dedupeRoleIds(roleIds);
		if (!channel.guildId) {
			if (requestedRoleIds.length > 0) {
				throw InputValidationError.fromCode('role_ids', ValidationErrorCodes.INVALID_ROLE_ID);
			}
			if (!unique) {
				const channelInvites = await this.inviteRepository.listChannelInvites(channelId);
				const existingInvite = this.findReusableInvite(channelInvites, {
					channelId,
					inviterId,
					maxUses,
					maxAge,
					temporary,
					type: InviteTypes.GROUP_DM,
				});
				if (existingInvite) {
					return {invite: existingInvite, isNew: false};
				}
			}
			const newInvite = await this.createInviteWithRandomCode({
				type: InviteTypes.GROUP_DM,
				guild_id: null,
				channel_id: channelId,
				inviter_id: inviterId,
				uses: 0,
				max_uses: maxUses,
				max_age: maxAge,
				temporary,
			});
			return {invite: newInvite, isNew: true};
		}
		if (temporary && requestedRoleIds.length > 0) {
			throw InputValidationError.fromCode('role_ids', ValidationErrorCodes.INVALID_ROLE_ID);
		}
		const {guildData} = await this.guildService.getGuildAuthenticated({
			userId: inviterId,
			guildId: channel.guildId,
		});
		if ((guildData.disabled_operations & GuildOperations.INSTANT_INVITES) !== 0) {
			throw new FeatureTemporarilyDisabledError();
		}
		const hasPermission = await this.apiContext.services.gateway.checkPermission({
			guildId: channel.guildId,
			userId: inviterId,
			permission: Permissions.CREATE_INSTANT_INVITE,
			channelId,
		});
		if (!hasPermission) {
			throw new MissingPermissionsError();
		}
		const requestedRoleSet: ReadonlySet<RoleID> = new Set(requestedRoleIds);
		if (requestedRoleIds.length > 0) {
			await assertCanAttachInviteRoles(
				{guildRepository: this.guildRepository, gateway: this.apiContext.services.gateway},
				{
					guildId: channel.guildId,
					inviterId,
					ownerId: createUserID(BigInt(guildData.owner_id)),
					roleIds: requestedRoleIds,
				},
			);
		}
		const existingInvites = await this.inviteRepository.listGuildInvites(channel.guildId);
		if (!unique) {
			const existingInvite = this.findReusableInvite(existingInvites, {
				channelId,
				inviterId,
				maxUses,
				maxAge,
				temporary,
				roleIds: requestedRoleSet,
			});
			if (existingInvite) {
				return {invite: existingInvite, isNew: false};
			}
		}
		const inviteLimit = this.resolveInviteLimit(guildData.features);
		if (existingInvites.length >= inviteLimit) {
			throw new MaxGuildInvitesError(inviteLimit);
		}
		const newInvite = await this.createInviteWithRandomCode({
			type: InviteTypes.GUILD,
			guild_id: channel.guildId,
			channel_id: channelId,
			inviter_id: inviterId,
			uses: 0,
			max_uses: maxUses,
			max_age: maxAge,
			temporary,
			role_ids: requestedRoleSet,
		});
		if (newInvite.guildId) {
			await this.logGuildInviteAction({
				invite: newInvite,
				userId: inviterId,
				action: 'create',
				auditLogReason,
			});
			emitInviteCreated(newInvite);
		}
		return {invite: newInvite, isNew: true};
	}

	async acceptInvite({userId, inviteCode, requestCache, tierContext, ip}: AcceptInviteParams): Promise<Invite> {
		const invite = await this.findInviteWithLowercaseFallback(inviteCode);
		if (!invite) throw new UnknownInviteError();
		if (invite.maxUses > 0 && invite.uses >= invite.maxUses) {
			if (invite.type === InviteTypes.GUILD && invite.guildId) {
				const guild = await this.guildService.data.operations.getGuildSystem(invite.guildId);
				const vanityCode = guild.vanityUrlCode ? vanityCodeToInviteCode(guild.vanityUrlCode) : null;
				if (invite.code !== vanityCode) {
					await this.inviteRepository.delete(invite.code);
					await enqueueEndGuildVisitsForCode(invite.guildId, invite.code);
				}
			} else if (invite.type === InviteTypes.GROUP_DM) {
				await this.inviteRepository.delete(invite.code);
			}
			throw new UnknownInviteError();
		}
		if (invite.type === InviteTypes.GROUP_DM) {
			if (!invite.channelId) throw new UnknownInviteError();
			const user = await this.apiContext.services.users.findUnique(userId);
			if (user) assertTierAllows(user, TierGatedActions.GROUP_DM, tierContext);
			const channel = await this.channelService.channelData.operations.getChannelSystem(invite.channelId);
			if (!channel) throw new UnknownInviteError();
			if (channel.recipientIds.has(userId)) {
				return invite;
			}
			if (user) assertAccountNotLimited(user);
			const channelId = invite.channelId;
			const reservedInvite = await this.reserveInviteUse(invite);
			await this.withReservedInviteUse(reservedInvite, () =>
				this.channelService.groupDms.addRecipientViaInvite({
					channelId,
					recipientId: userId,
					inviterId: invite.inviterId,
					requestCache,
				}),
			);
			return this.completeInviteUse(reservedInvite, {deleteWhenExhausted: true});
		}
		if (!invite.guildId) throw new UnknownInviteError();
		const guild = await this.guildService.data.operations.getGuildSystem(invite.guildId);
		if ((guild.disabledOperations & GuildOperations.INSTANT_INVITES) !== 0) {
			throw new FeatureTemporarilyDisabledError();
		}
		const vanityCode = guild.vanityUrlCode ? vanityCodeToInviteCode(guild.vanityUrlCode) : null;
		const isVanityInvite = invite.code === vanityCode;
		const existingMember = await this.apiContext.services.gateway.hasGuildMember({
			guildId: invite.guildId,
			userId,
		});
		if (guild.features.has(GuildFeatures.INVITES_DISABLED)) {
			if (!existingMember) {
				emitGuildJoinRefused({guildId: guild.id, userId, joinSource: isVanityInvite ? 'vanity' : 'invite'});
			}
			throw new InvitesDisabledError();
		}
		if (existingMember) {
			return invite;
		}
		if (await this.guildService.members.restoreGatewayMember({guildId: invite.guildId, userId, requestCache})) {
			return invite;
		}
		await this.guildService.moderation.checkUserBanStatus({userId, guildId: invite.guildId, ip});
		if (invite.temporary) {
			const hasPresence = await this.apiContext.services.gateway.hasActivePresence(userId);
			if (!hasPresence) {
				throw new TemporaryInviteRequiresPresenceError();
			}
		}
		const guildId = invite.guildId;
		const joinRoleIds =
			isVanityInvite || invite.temporary
				? []
				: await resolveInviteJoinRoleIds(
						{guildRepository: this.guildRepository, gateway: this.apiContext.services.gateway},
						{guildId, inviterId: invite.inviterId, roleIds: invite.roleIds, ownerId: guild.ownerId},
					);
		if (joinRoleIds.length !== invite.roleIds.size) {
			Logger.info(
				{
					inviteCode: invite.code,
					guildId: guildId.toString(),
					granted: joinRoleIds.length,
					configured: invite.roleIds.size,
				},
				'Skipped some invite roles on join',
			);
		}
		const reservedInvite = await this.reserveInviteUse(invite);
		await this.withReservedInviteUse(reservedInvite, () =>
			this.guildService.members.addUserToGuild({
				userId,
				guildId,
				sendJoinMessage: true,
				requestCache,
				isTemporary: invite.temporary,
				joinSourceType: isVanityInvite ? JoinSourceTypes.VANITY_URL : JoinSourceTypes.INSTANT_INVITE,
				sourceInviteCode: isVanityInvite ? undefined : invite.code,
				inviterId: isVanityInvite ? undefined : (invite.inviterId ?? undefined),
				tierContext,
				ip,
				roleIds: joinRoleIds,
			}),
		);
		if (invite.temporary) {
			await this.apiContext.services.gateway.addTemporaryGuild({userId, guildId});
		}
		return this.completeInviteUse(reservedInvite, {deleteWhenExhausted: !isVanityInvite});
	}

	private async createInviteWithRandomCode(
		params: Omit<Parameters<InviteRepository['create']>[0], 'code'>,
	): Promise<Invite> {
		for (let attempt = 0; attempt < INVITE_CODE_ATTEMPTS; attempt++) {
			const invite = await this.inviteRepository.create({
				...params,
				code: createInviteCode(RandomUtils.randomString(8)),
			});
			if (invite) return invite;
		}
		throw new InternalServerError({code: APIErrorCodes.INTERNAL_SERVER_ERROR});
	}

	private findReusableInvite(invites: Array<Invite>, criteria: ReusableInviteCriteria): Invite | undefined {
		return invites.find((invite) => {
			if (criteria.channelId !== undefined && invite.channelId !== criteria.channelId) return false;
			if (invite.inviterId !== criteria.inviterId) return false;
			if (invite.maxUses !== criteria.maxUses) return false;
			if (invite.maxAge !== criteria.maxAge) return false;
			if (criteria.temporary !== undefined && invite.temporary !== criteria.temporary) return false;
			if (criteria.type !== undefined && invite.type !== criteria.type) return false;
			if (criteria.roleIds !== undefined && !this.hasSameRoleIds(invite.roleIds, criteria.roleIds)) return false;
			return true;
		});
	}

	private hasSameRoleIds(a: ReadonlySet<RoleID>, b: ReadonlySet<RoleID>): boolean {
		if (a.size !== b.size) return false;
		for (const roleId of a) {
			if (!b.has(roleId)) return false;
		}
		return true;
	}

	private async reserveInviteUse(invite: Invite): Promise<Invite> {
		if (invite.maxUses <= 0) return invite;
		let current: Invite | null = invite;
		for (let attempt = 0; attempt <= invite.maxUses + INVITE_USE_RESERVATION_EXTRA_ATTEMPTS; attempt++) {
			if (!current || current.uses >= current.maxUses) break;
			const reservedUses = current.uses + 1;
			if (await this.inviteRepository.compareAndSetInviteUses(current, reservedUses)) {
				return this.cloneInviteWithUses(current, reservedUses);
			}
			current = await this.inviteRepository.findUnique(invite.code);
		}
		throw new UnknownInviteError();
	}

	private async withReservedInviteUse(reservedInvite: Invite, join: () => Promise<unknown>): Promise<void> {
		try {
			await join();
		} catch (error) {
			await this.releaseInviteUse(reservedInvite);
			throw error;
		}
	}

	private async releaseInviteUse(reservedInvite: Invite): Promise<void> {
		if (reservedInvite.maxUses <= 0) return;
		try {
			let current = await this.inviteRepository.findUnique(reservedInvite.code);
			for (let attempt = 0; attempt <= reservedInvite.maxUses + INVITE_USE_RESERVATION_EXTRA_ATTEMPTS; attempt++) {
				if (!current || current.uses <= 0) return;
				if (await this.inviteRepository.compareAndSetInviteUses(current, current.uses - 1)) return;
				current = await this.inviteRepository.findUnique(reservedInvite.code);
			}
		} catch (error) {
			Logger.error({error, inviteCode: reservedInvite.code}, 'Failed to release reserved invite use');
		}
	}

	private async completeInviteUse(invite: Invite, params: {deleteWhenExhausted: boolean}): Promise<Invite> {
		if (invite.maxUses <= 0) {
			const newUses = invite.uses + 1;
			await this.inviteRepository.updateInviteUses(invite.code, newUses, invite);
			return this.cloneInviteWithUses(invite, newUses);
		}
		if (params.deleteWhenExhausted && invite.uses >= invite.maxUses) {
			await this.inviteRepository.delete(invite.code);
			if (invite.guildId) await enqueueEndGuildVisitsForCode(invite.guildId, invite.code);
		}
		return invite;
	}

	private async findInviteWithLowercaseFallback(inviteCode: InviteCode): Promise<Invite | null> {
		const invite = await this.inviteRepository.findUnique(inviteCode);
		if (invite) {
			return invite;
		}
		const lowercaseInviteCode = createInviteCode(inviteCode.toLowerCase());
		if (lowercaseInviteCode === inviteCode) {
			return null;
		}
		return this.inviteRepository.findUnique(lowercaseInviteCode);
	}

	private cloneInviteWithUses(invite: Invite, uses: number): Invite {
		const row = invite.toRow();
		return new Invite({
			...row,
			uses,
		});
	}

	private resolveInviteLimit(guildFeatures?: Iterable<string> | null): number {
		const limit = MAX_GUILD_INVITES;
		const ctx = createLimitMatchContext({guildFeatures});
		return resolveLimitSafe(this.limitConfigService.getConfigSnapshot(), ctx, 'max_guild_invites', limit, 'guild');
	}

	async deleteInvite({userId, viewer, inviteCode}: DeleteInviteParams, auditLogReason?: string | null): Promise<void> {
		const invite = await this.findInviteWithLowercaseFallback(inviteCode);
		if (!invite) throw new UnknownInviteError();
		if (invite.type === InviteTypes.GROUP_DM) {
			if (!invite.channelId) throw new UnknownInviteError();
			const channel = await this.channelService.channelData.operations.getChannel({
				userId,
				viewer,
				channelId: invite.channelId,
			});
			if (!channel.recipientIds.has(userId)) {
				throw new UnknownInviteError();
			}
			if (channel.ownerId !== userId) {
				throw new MissingPermissionsError();
			}
			await this.inviteRepository.delete(invite.code);
			return;
		}
		if (!invite.guildId) throw new UnknownInviteError();
		const {checkPermission, guildData} = await this.guildService.getGuildAuthenticated({
			userId,
			guildId: invite.guildId,
		});
		if (invite.code === guildData.vanity_url_code) {
			throw new UnknownInviteError();
		}
		const isInviteCreator = invite.inviterId === userId;
		if (!isInviteCreator) {
			await checkPermission(Permissions.MANAGE_GUILD);
		}
		await this.removeGuildInvite(invite, invite.guildId, userId, auditLogReason ?? null);
	}

	async deleteInviteAsSystem(
		inviteCode: InviteCode,
	): Promise<{invite: Invite; targetType: 'guild' | 'channel'; targetId: GuildID | ChannelID}> {
		const invite = await this.findInviteWithLowercaseFallback(inviteCode);
		if (!invite) throw new UnknownInviteError();
		if (invite.type === InviteTypes.GROUP_DM) {
			if (!invite.channelId) throw new UnknownInviteError();
			await this.inviteRepository.delete(invite.code);
			await this.dispatchInviteDelete(invite);
			return {invite, targetType: 'channel', targetId: invite.channelId};
		}
		if (!invite.guildId) throw new UnknownInviteError();
		const guild = await this.guildService.data.operations.getGuildSystem(invite.guildId);
		if (guild.vanityUrlCode && invite.code === vanityCodeToInviteCode(guild.vanityUrlCode)) {
			throw new UnknownInviteError();
		}
		await this.removeGuildInvite(invite, invite.guildId, SYSTEM_USER_ID, null);
		await this.dispatchInviteDelete(invite);
		return {invite, targetType: 'guild', targetId: invite.guildId};
	}

	private async removeGuildInvite(
		invite: Invite,
		guildId: GuildID,
		actorId: UserID,
		auditLogReason: string | null,
	): Promise<void> {
		await this.inviteRepository.delete(invite.code);
		await enqueueEndGuildVisitsForCode(guildId, invite.code);
		await this.logGuildInviteAction({
			invite,
			userId: actorId,
			action: 'delete',
			auditLogReason,
		});
		emitInviteDeleted(invite);
	}

	async dispatchInviteCreate(
		invite: Invite,
		inviteData: GuildInviteMetadataResponse | GroupDmInviteMetadataResponse,
	): Promise<void> {
		if (invite.guildId && invite.type === InviteTypes.GUILD) {
			await this.apiContext.services.gateway.dispatchGuild({
				guildId: invite.guildId,
				event: 'INVITE_CREATE',
				data: inviteData,
			});
		} else if (invite.channelId) {
			const channel = await this.channelService.channelData.operations.getChannelSystem(invite.channelId);
			if (channel) {
				for (const recipientId of channel.recipientIds) {
					await this.apiContext.services.gateway.dispatchPresence({
						userId: recipientId,
						event: 'INVITE_CREATE',
						data: inviteData,
					});
				}
			}
		}
	}

	async dispatchInviteDelete(invite: Invite): Promise<void> {
		const data = {
			code: invite.code,
			channel_id: invite.channelId?.toString(),
			guild_id: invite.guildId?.toString(),
		};
		if (invite.guildId && invite.type === InviteTypes.GUILD) {
			await this.apiContext.services.gateway.dispatchGuild({
				guildId: invite.guildId,
				event: 'INVITE_DELETE',
				data,
			});
		} else if (invite.channelId) {
			const channel = await this.channelService.channelData.operations.getChannelSystem(invite.channelId);
			if (channel) {
				for (const recipientId of channel.recipientIds) {
					await this.apiContext.services.gateway.dispatchPresence({
						userId: recipientId,
						event: 'INVITE_DELETE',
						data,
					});
				}
			}
		}
	}

	private async logGuildInviteAction(params: {
		invite: Invite;
		userId: UserID;
		action: 'create' | 'delete';
		auditLogReason?: string | null;
	}): Promise<void> {
		if (!params.invite.guildId) {
			return;
		}
		const metadata: Record<string, string> = {
			max_uses: params.invite.maxUses.toString(),
			max_age: params.invite.maxAge.toString(),
			temporary: params.invite.temporary ? 'true' : 'false',
		};
		if (params.invite.channelId) {
			metadata['channel_id'] = params.invite.channelId.toString();
		}
		if (params.invite.roleIds.size > 0) {
			metadata['role_ids'] = Array.from(params.invite.roleIds, (roleId) => roleId.toString()).join(',');
		}
		if (params.invite.inviterId) {
			metadata['inviter_id'] = params.invite.inviterId.toString();
		}
		const snapshot = this.serializeInviteForAudit(params.invite);
		const changes =
			params.action === 'create'
				? this.guildAuditLogService.computeChanges(null, snapshot)
				: this.guildAuditLogService.computeChanges(snapshot, null);
		const builder = this.guildAuditLogService
			.createBuilder(params.invite.guildId, params.userId)
			.withReason(params.auditLogReason ?? null)
			.withMetadata(metadata)
			.withChanges(changes ?? null)
			.withAction(
				params.action === 'create' ? AuditLogActionType.INVITE_CREATE : AuditLogActionType.INVITE_DELETE,
				params.invite.code,
			);
		try {
			await builder.commit();
		} catch (error) {
			Logger.error(
				{
					error,
					guildId: params.invite.guildId.toString(),
					userId: params.userId.toString(),
					action: params.action === 'create' ? 'guild_invite_create' : 'guild_invite_delete',
					targetId: params.invite.code,
				},
				'Failed to record guild invite audit log',
			);
		}
	}

	private serializeInviteForAudit(invite: Invite): SerializedInviteForAudit {
		const roleIds = Array.from(invite.roleIds, (roleId) => roleId.toString()).join(',');
		return {
			code: invite.code,
			channel_id: invite.channelId?.toString() ?? null,
			guild_id: invite.guildId?.toString() ?? null,
			inviter_id: invite.inviterId?.toString() ?? null,
			uses: invite.uses,
			max_uses: invite.maxUses,
			max_age: invite.maxAge,
			temporary: invite.temporary,
			role_ids: roleIds || null,
			created_at: invite.createdAt.toISOString(),
		};
	}
}
