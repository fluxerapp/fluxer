// SPDX-License-Identifier: AGPL-3.0-or-later

import {createRoleID, type GuildID, guildIdToRoleId, type RoleID, type UserID} from '@app/api/BrandedTypes';
import {selfAssignableRolesActive} from '@app/api/experiment/SelfAssignableRolesGate';
import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import {mapGuildSelfAssignableRoleSectionToResponse} from '@app/api/guild/GuildModel';
import {type GuildUpdateLocks, withGuildUpdateLock} from '@app/api/guild/GuildUpdateLock';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {GuildDataHelpers} from '@app/api/guild/services/data/GuildDataHelpers';
import type {GuildMemberService} from '@app/api/guild/services/GuildMemberService';
import {getGuildAuth} from '@app/api/guild/services/GuildMfaEnforcement';
import {contentModerationService} from '@app/api/infrastructure/ContentModerationService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {Guild} from '@app/api/models/Guild';
import type {GuildMember} from '@app/api/models/GuildMember';
import type {GuildRole} from '@app/api/models/GuildRole';
import {
	GuildSelfAssignableRoleSection,
	selfAssignableRoleSectionsToRow,
} from '@app/api/models/GuildSelfAssignableRoleSection';
import {assertAccountNotLimited} from '@app/api/user/AccountLimit';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {serializeGuildForAudit} from '@app/api/utils/AuditSerializationUtils';
import {checkGuildVerificationWithGuildModel} from '@app/api/utils/GuildVerificationUtils';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {SELF_ASSIGNABLE_ROLE_SECTION_AUDIT_KEYS} from '@fluxer/constants/src/GuildConstants';
import {
	canUseSelfAssignableRoleSection,
	guildOffersSelfAssignableRoles,
	widensSelfAssignableRoleAccess,
} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {
	InputValidationError,
	type LocalizedValidationError,
} from '@fluxer/errors/src/domains/core/InputValidationError';
import {SelfAssignableRolesUnavailableError} from '@fluxer/errors/src/domains/guild/SelfAssignableRolesUnavailableError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {CommunicationDisabledError} from '@fluxer/errors/src/domains/moderation/CommunicationDisabledError';
import type {GuildSelfAssignableRoleSectionsUpdateRequest} from '@fluxer/schema/src/domains/guild/GuildRequestSchemas';
import type {GuildSelfAssignableRoleSectionListResponse} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';

const SECTION_AUDIT_KEYS: ReadonlySet<string> = new Set(SELF_ASSIGNABLE_ROLE_SECTION_AUDIT_KEYS);
const MAX_VALIDATION_ERRORS = 25;

interface UsableSection {
	readonly section: GuildSelfAssignableRoleSection;
	readonly guild: Guild;
	readonly member: GuildMember;
}

function findSelfAssignableSection(guild: Guild, roleId: RoleID): GuildSelfAssignableRoleSection | null {
	if (!guildOffersSelfAssignableRoles(guild.features)) return null;
	return guild.selfAssignableRoleSections.find((section) => sectionHasRole(section, roleId)) ?? null;
}

function isTimedOut(member: GuildMember): boolean {
	return member.communicationDisabledUntil != null && member.communicationDisabledUntil.getTime() > Date.now();
}

function sectionHasRole(section: GuildSelfAssignableRoleSection, roleId: RoleID): boolean {
	return section.roles.some((role) => role.roleId === roleId);
}

function sectionReferencesRole(section: GuildSelfAssignableRoleSection, roleId: RoleID): boolean {
	return sectionHasRole(section, roleId) || section.requiredRoleIds.includes(roleId);
}

export async function pruneRoleFromSelfAssignableSections(
	deps: {guildRepository: GuildRepository; helpers: GuildDataHelpers; locks: GuildUpdateLocks},
	guildId: GuildID,
	roleId: RoleID,
): Promise<void> {
	const updatedGuild = await withGuildUpdateLock(deps.locks, guildId, async () => {
		const guild = await deps.guildRepository.findUnique(guildId);
		if (!guild?.selfAssignableRoleSections.some((section) => sectionReferencesRole(section, roleId))) return null;
		const sections = guild.selfAssignableRoleSections.map((section) => section.withoutRole(roleId));
		return deps.guildRepository.upsertPartial(
			guildId,
			{self_assignable_role_sections: selfAssignableRoleSectionsToRow(sections)},
			guild.toRow(),
		);
	});
	if (updatedGuild) await deps.helpers.dispatchGuildUpdate(updatedGuild);
}

export class GuildSelfAssignableRoleService {
	private readonly helpers: GuildDataHelpers;

	constructor(
		private readonly guildRepository: GuildRepository,
		private readonly gatewayService: IGatewayService,
		private readonly userRepository: UserRepository,
		private readonly snowflakeService: ISnowflakeService,
		private readonly guildAuditLogService: GuildAuditLogService,
		private readonly locks: GuildUpdateLocks,
		private readonly members: GuildMemberService,
	) {
		this.helpers = new GuildDataHelpers(gatewayService, guildAuditLogService, userRepository);
	}

	async updateSections(
		params: {
			userId: UserID;
			guildId: GuildID;
			data: GuildSelfAssignableRoleSectionsUpdateRequest;
			requestCache: RequestCache;
		},
		auditLogReason?: string | null,
	): Promise<GuildSelfAssignableRoleSectionListResponse> {
		const {userId, guildId, data, requestCache} = params;
		const {checkPermission, guildData} = await getGuildAuth(this.gatewayService, this.userRepository, {
			userId,
			guildId,
		});
		await checkPermission(Permissions.MANAGE_GUILD);
		await checkPermission(Permissions.MANAGE_ROLES);
		const actor = await this.userRepository.findUniqueAssert(userId);
		const isOwner = guildData.owner_id === userId.toString();
		const modCtx = {userId, guildId, channelId: null, messageId: null, surface: 'profile_field' as const};
		for (const section of data.sections) {
			for (const role of section.roles) contentModerationService.scanText(role.description, modCtx);
			contentModerationService.scanText(section.content, modCtx);
		}
		const {previousSnapshot, updatedGuild} = await withGuildUpdateLock(this.locks, guildId, async () => {
			requestCache.guilds.delete(guildId);
			const currentGuild = await this.guildRepository.findUnique(guildId);
			if (!currentGuild) throw new UnknownGuildError();
			if (!(await selfAssignableRolesActive(actor, currentGuild.features))) {
				throw new SelfAssignableRolesUnavailableError();
			}
			const roles = await this.guildRepository.listRoles(guildId);
			const rolesById = new Map(roles.map((role) => [role.id, role]));
			const errors = [
				...this.validateRequestedRoleIds(guildId, data, rolesById),
				...this.validateRequiredRoleIds(guildId, data, new Set(rolesById.keys()), currentGuild),
			];
			if (!isOwner) {
				errors.push(...(await this.ensureCanOpenRoles({guildId, userId, currentGuild, data, rolesById})));
			}
			if (errors.length > 0) throw InputValidationError.fromCodes(errors.slice(0, MAX_VALIDATION_ERRORS));
			const sections = await this.buildSections(currentGuild, data);
			const snapshot = serializeGuildForAudit(currentGuild);
			const updated = await this.guildRepository.upsertPartial(
				guildId,
				{self_assignable_role_sections: selfAssignableRoleSectionsToRow(sections)},
				currentGuild.toRow(),
			);
			return {previousSnapshot: snapshot, updatedGuild: updated};
		});
		await this.helpers.dispatchGuildUpdate(updatedGuild);
		const changes = this.helpers.computeGuildChanges(previousSnapshot, updatedGuild, SECTION_AUDIT_KEYS);
		if (changes.length > 0) {
			await this.guildAuditLogService.record({
				guildId,
				userId,
				action: AuditLogActionType.GUILD_UPDATE,
				targetId: guildId,
				auditLogReason: auditLogReason ?? null,
				changes,
			});
		}
		return updatedGuild.selfAssignableRoleSections.map(mapGuildSelfAssignableRoleSectionToResponse);
	}

	async addRoleToSelf(
		params: {userId: UserID; guildId: GuildID; roleId: RoleID; requestCache: RequestCache},
		auditLogReason?: string | null,
	): Promise<void> {
		const {userId, guildId, roleId, requestCache} = params;
		const usable = await this.findUsableSection(params);
		if (usable && canUseSelfAssignableRoleSection(usable.section.requiredRoleIds, usable.member.roleIds)) {
			const {section, guild, member} = usable;
			if (isTimedOut(member)) throw new CommunicationDisabledError();
			const user = await this.userRepository.findUniqueAssert(userId);
			assertAccountNotLimited(user);
			checkGuildVerificationWithGuildModel({user, guild, member});
			await this.members.selfAddMemberRole(
				{
					userId,
					guildId,
					roleId,
					requestCache,
					section: {roleIds: section.roles.map((role) => role.roleId), maxRoles: section.maxRoles},
				},
				null,
			);
			return;
		}
		await this.members.addMemberRole({userId, targetId: userId, guildId, roleId, requestCache}, auditLogReason);
	}

	async removeRoleFromSelf(
		params: {userId: UserID; guildId: GuildID; roleId: RoleID; requestCache: RequestCache},
		auditLogReason?: string | null,
	): Promise<void> {
		const {userId, guildId, roleId, requestCache} = params;
		if (await this.findUsableSection(params)) {
			await this.members.selfRemoveMemberRole({userId, guildId, roleId, requestCache}, null);
			return;
		}
		await this.members.removeMemberRole({userId, targetId: userId, guildId, roleId, requestCache}, auditLogReason);
	}

	private async findUsableSection(params: {
		userId: UserID;
		guildId: GuildID;
		roleId: RoleID;
	}): Promise<UsableSection | null> {
		const {userId, guildId, roleId} = params;
		if (roleId === guildIdToRoleId(guildId)) return null;
		const [guild, role, member] = await Promise.all([
			this.guildRepository.findUnique(guildId),
			this.guildRepository.getRole(roleId, guildId),
			this.guildRepository.getMember(guildId, userId),
		]);
		if (!guild || !role || !member) return null;
		const section = findSelfAssignableSection(guild, roleId);
		if (!section) return null;
		return {section, guild, member};
	}

	private validateRequestedRoleIds(
		guildId: GuildID,
		data: GuildSelfAssignableRoleSectionsUpdateRequest,
		roles: ReadonlyMap<RoleID, GuildRole>,
	): Array<LocalizedValidationError> {
		const everyoneRoleId = guildIdToRoleId(guildId);
		const seen = new Set<RoleID>();
		const errors: Array<LocalizedValidationError> = [];
		data.sections.forEach((section, sectionIndex) => {
			section.roles.forEach((entry, roleIndex) => {
				const roleId = createRoleID(entry.id);
				const path = `sections.${sectionIndex}.roles.${roleIndex}.id`;
				const role = roles.get(roleId);
				if (roleId === everyoneRoleId || role == null) {
					errors.push({path, code: ValidationErrorCodes.INVALID_ROLE_ID, variables: {roleId: roleId.toString()}});
					return;
				}
				if (role.isManaged) {
					errors.push({path, code: ValidationErrorCodes.SELF_ASSIGNABLE_ROLE_MANAGED, variables: {role: role.name}});
					return;
				}
				if (seen.has(roleId)) {
					errors.push({path, code: ValidationErrorCodes.DUPLICATE_SELF_ASSIGNABLE_ROLE, variables: {role: role.name}});
				}
				seen.add(roleId);
			});
		});
		return errors;
	}

	private validateRequiredRoleIds(
		guildId: GuildID,
		data: GuildSelfAssignableRoleSectionsUpdateRequest,
		existingRoleIds: ReadonlySet<RoleID>,
		currentGuild: Guild,
	): Array<LocalizedValidationError> {
		const everyoneRoleId = guildIdToRoleId(guildId);
		const storedRequired = new Map(
			currentGuild.selfAssignableRoleSections.map((section) => [section.id, new Set(section.requiredRoleIds)]),
		);
		const errors: Array<LocalizedValidationError> = [];
		data.sections.forEach((section, sectionIndex) => {
			const stored = section.id == null ? undefined : storedRequired.get(section.id);
			(section.required_role_ids ?? []).forEach((rawRoleId, roleIndex) => {
				const roleId = createRoleID(rawRoleId);
				const known = existingRoleIds.has(roleId) || stored?.has(roleId) === true;
				if (roleId === everyoneRoleId || !known) {
					errors.push({
						path: `sections.${sectionIndex}.required_role_ids.${roleIndex}`,
						code: ValidationErrorCodes.INVALID_ROLE_ID,
						variables: {roleId: roleId.toString()},
					});
				}
			});
		});
		return errors;
	}

	private async ensureCanOpenRoles(params: {
		guildId: GuildID;
		userId: UserID;
		currentGuild: Guild;
		data: GuildSelfAssignableRoleSectionsUpdateRequest;
		rolesById: ReadonlyMap<RoleID, GuildRole>;
	}): Promise<Array<LocalizedValidationError>> {
		const {guildId, userId, currentGuild, data, rolesById} = params;
		const currentRequirements = new Map<RoleID, ReadonlyArray<RoleID>>();
		for (const section of currentGuild.selfAssignableRoleSections) {
			for (const role of section.roles) {
				currentRequirements.set(role.roleId, section.requiredRoleIds);
			}
		}
		const opened: Array<{readonly roleId: RoleID; readonly path: string}> = [];
		data.sections.forEach((section, sectionIndex) => {
			const requiredRoleIds = (section.required_role_ids ?? []).map((roleId) => createRoleID(roleId));
			section.roles.forEach((role, roleIndex) => {
				const roleId = createRoleID(role.id);
				if (!rolesById.has(roleId)) return;
				const previous = currentRequirements.get(roleId);
				if (previous === undefined) {
					opened.push({roleId, path: `sections.${sectionIndex}.roles.${roleIndex}.id`});
				} else if (widensSelfAssignableRoleAccess(previous, requiredRoleIds)) {
					opened.push({roleId, path: `sections.${sectionIndex}.required_role_ids`});
				}
			});
		});
		const results = await Promise.all(
			opened.map(({roleId}) => this.gatewayService.canManageRole({guildId, userId, roleId})),
		);
		return opened
			.filter((_, index) => !results[index])
			.map(({roleId, path}) => ({
				path,
				code: ValidationErrorCodes.SELF_ASSIGNABLE_ROLE_ABOVE_EDITOR,
				variables: {role: rolesById.get(roleId)?.name ?? roleId.toString()},
			}));
	}

	private async buildSections(
		currentGuild: Guild,
		data: GuildSelfAssignableRoleSectionsUpdateRequest,
	): Promise<Array<GuildSelfAssignableRoleSection>> {
		const existingSectionIds = new Set(currentGuild.selfAssignableRoleSections.map((section) => section.id));
		const usedSectionIds = new Set<bigint>();
		const sections: Array<GuildSelfAssignableRoleSection> = [];
		for (const section of data.sections) {
			let sectionId = section.id ?? null;
			if (sectionId == null || !existingSectionIds.has(sectionId) || usedSectionIds.has(sectionId)) {
				sectionId = await this.snowflakeService.generate();
			}
			usedSectionIds.add(sectionId);
			sections.push(
				new GuildSelfAssignableRoleSection({
					section_id: sectionId,
					content: section.content,
					roles: section.roles.map((role) => ({role_id: createRoleID(role.id), description: role.description})),
					max_roles: section.max_roles ?? null,
					required_role_ids: [...new Set((section.required_role_ids ?? []).map((roleId) => createRoleID(roleId)))],
				}),
			);
		}
		return sections;
	}
}
