// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {createGuildID, createUserID, type GuildID, type UserID} from '@app/api/BrandedTypes';
import type {EnforcementDecisionRow} from '@app/api/database/types/EnforcementTypes';
import type {EnforcementActor} from '@app/api/enforcement/EnforcementActor';
import {
	decisionAuditMetadata,
	type EnforcementDecisionService,
	type EnforcementProfileField,
} from '@app/api/enforcement/EnforcementDecisionService';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {GuildService} from '@app/api/guild/services/GuildService';
import {emitAdminAction} from '@app/api/infrastructure/events/DomainEvents';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {GuildMember} from '@app/api/models/GuildMember';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {JoinSourceTypes} from '@fluxer/constants/src/GuildConstants';
import {UnknownGuildMemberError} from '@fluxer/errors/src/domains/guild/UnknownGuildMemberError';
import type {
	AdminGuildMemberClearFieldsRequest,
	BanGuildMemberRequest,
	ForceAddUserToGuildRequest,
	GuildMemberProfileField,
	KickGuildMemberRequest,
	UnbanGuildMemberRequest,
} from '@fluxer/schema/src/domains/admin/AdminGuildSchemas';
import type {SuccessResponse} from '@fluxer/schema/src/domains/common/CommonParamSchemas';

interface AdminGuildMembershipServiceDeps {
	userRepository: UserRepository;
	guildRepository: GuildRepository;
	guildService: GuildService;
	auditService: AdminAuditService;
	enforcement: EnforcementDecisionService;
}

function memberProfileValues(
	member: GuildMember,
	fields: ReadonlyArray<GuildMemberProfileField>,
): Map<EnforcementProfileField, string> {
	const current: Record<GuildMemberProfileField, string | null> = {
		nick: member.nickname,
		avatar: member.avatarHash,
		banner: member.bannerHash,
		bio: member.bio,
		pronouns: member.pronouns,
	};
	return new Map(fields.flatMap((field) => (current[field] ? [[`guild_${field}`, current[field]] as const] : [])));
}

export class AdminGuildMembershipService {
	constructor(private readonly deps: AdminGuildMembershipServiceDeps) {}

	async forceAddUserToGuild({
		data,
		requestCache,
		adminUserId,
		auditLogReason,
		sendJoinMessage = true,
		respectBans = false,
	}: {
		data: ForceAddUserToGuildRequest;
		requestCache: RequestCache;
		adminUserId: UserID;
		auditLogReason: string | null;
		sendJoinMessage?: boolean;
		respectBans?: boolean;
	}): Promise<SuccessResponse> {
		const {userRepository, guildService, auditService} = this.deps;
		const userId = createUserID(data.user_id);
		const guildId = createGuildID(data.guild_id);
		await userRepository.findUniqueAssert(userId);
		await guildService.members.addUserToGuild({
			userId,
			guildId,
			sendJoinMessage,
			skipBanCheck: !respectBans,
			skipAccountLimitCheck: !respectBans,
			joinSourceType: JoinSourceTypes.ADMIN_FORCE_ADD,
			requestCache,
			initiatorId: adminUserId,
		});
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'user',
			targetId: BigInt(userId),
			action: 'force_add_to_guild',
			auditLogReason,
			metadata: new Map([['guild_id', String(guildId)]]),
		});
		return {success: true};
	}

	async clearMemberFields(
		guildId: GuildID,
		userId: UserID,
		{fields, basis}: AdminGuildMemberClearFieldsRequest,
		actor: EnforcementActor,
		requestCache: RequestCache,
	): Promise<void> {
		const {userRepository, guildRepository, guildService, auditService, enforcement} = this.deps;
		const member = await guildRepository.getMember(guildId, userId);
		if (!member) throw new UnknownGuildMemberError();
		const user = await userRepository.findUniqueAssert(userId);
		const resetFields = [...new Set(fields)];
		const clear = () =>
			guildService.members.clearMemberProfileAsSystem({guildId, targetId: userId, fields: resetFields, requestCache});
		let decision: EnforcementDecisionRow | null = null;
		if (basis.type === 'enforcement') {
			({decision} = await enforcement.record(
				{
					subject: {type: 'user', user},
					kind: 'profile_reset',
					input: basis.decision,
					profileReset: {
						fields: resetFields.map((field) => `guild_${field}` as const),
						values: memberProfileValues(member, resetFields),
					},
					actor,
				},
				clear,
			));
		} else {
			await clear();
		}
		await auditService.createAuditLog({
			adminUserId: actor.adminUserId,
			targetType: 'guild_member',
			targetId: userId,
			action: 'clear_member_fields',
			auditLogReason: actor.internalNote,
			metadata: new Map([
				['guild_id', guildId.toString()],
				['user_id', userId.toString()],
				['fields', resetFields.join(',')],
				['basis', basis.type],
				...(decision ? decisionAuditMetadata(decision) : []),
			]),
		});
	}

	async banMember(data: BanGuildMemberRequest, adminUserId: UserID, auditLogReason: string | null) {
		const {guildService, auditService} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const targetId = createUserID(data.user_id);
		await guildService.moderation.banMemberAsSystem({
			guildId,
			targetId,
			deleteMessageDays: data.delete_message_days,
			deleteMessageSeconds: data.delete_message_seconds,
			reason: data.reason,
			banDurationSeconds: data.ban_duration_seconds,
		});
		const metadata = new Map([
			['guild_id', guildId.toString()],
			['user_id', targetId.toString()],
			['delete_message_days', data.delete_message_days.toString()],
			['acl', AdminACLs.GUILD_BAN_MEMBER],
		]);
		if (data.reason) {
			metadata.set('reason', data.reason);
		}
		if (data.ban_duration_seconds != null) {
			metadata.set('ban_duration_seconds', data.ban_duration_seconds.toString());
		}
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild_member',
			targetId,
			action: 'ban_member',
			auditLogReason,
			metadata,
		});
	}

	async unbanMember(data: UnbanGuildMemberRequest, adminUserId: UserID, auditLogReason: string | null) {
		const {guildService, auditService} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const targetId = createUserID(data.user_id);
		await guildService.moderation.unbanMemberAsSystem({guildId, targetId});
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild_member',
			targetId,
			action: 'unban_member',
			auditLogReason,
			metadata: new Map([
				['guild_id', guildId.toString()],
				['user_id', targetId.toString()],
				['acl', AdminACLs.GUILD_BAN_MEMBER],
			]),
		});
	}

	async kickMember(data: KickGuildMemberRequest, adminUserId: UserID, auditLogReason: string | null) {
		const {guildService, auditService} = this.deps;
		const guildId = createGuildID(data.guild_id);
		const targetId = createUserID(data.user_id);
		await guildService.members.removeMemberAsSystem({targetId, guildId});
		const metadata = new Map([
			['guild_id', guildId.toString()],
			['user_id', targetId.toString()],
			['acl', AdminACLs.GUILD_KICK_MEMBER],
		]);
		await auditService.createAuditLog({
			adminUserId,
			targetType: 'guild_member',
			targetId,
			action: 'kick_member',
			auditLogReason,
			metadata,
		});
		emitAdminAction(adminUserId, targetId, 'kick_member');
	}
}
