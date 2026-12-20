// SPDX-License-Identifier: AGPL-3.0-or-later

import {StatusSlate} from '@app/features/app/components/dialogs/shared/StatusSlate';
import {
	ADD_SECTION_DESCRIPTOR,
	EDIT_SECTIONS_DESCRIPTOR,
	NO_ROLES_TO_PICK_DESCRIPTOR,
	NO_SECTIONS_FOR_EDITORS_DESCRIPTOR,
	NO_SECTIONS_TITLE_DESCRIPTOR,
	NOTHING_TO_PICK_TITLE_DESCRIPTOR,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import {SelfAssignableRoleSectionBody} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleSectionBody';
import {SelfAssignableRoleSectionsEditor} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleSectionsEditor';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {SelfAssignableRolesProfileCard} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesProfileCard';
import {readApiError} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesShared';
import {SelfAssignableRolesVerificationNotice} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesVerificationNotice';
import {
	formatSectionReference,
	getSectionName,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableSectionName';
import type {GuildSelfAssignableRoleSection} from '@app/features/guild/models/Guild';
import Guilds from '@app/features/guild/state/Guilds';
import GuildVerification, {VerificationFailureReason} from '@app/features/guild/state/GuildVerification';
import SelfAssignableRoleEditor from '@app/features/guild/state/SelfAssignableRoleEditor';
import {
	canEditSelfAssignableRoles,
	getAvailableSelfAssignableRoleSections,
	getVisibleSelfAssignableRoleSections,
} from '@app/features/guild/utils/SelfAssignableRoles';
import * as GuildMemberCommands from '@app/features/member/commands/GuildMemberCommands';
import GuildMembers from '@app/features/member/state/GuildMembers';
import MemberPendingEdits from '@app/features/member/state/MemberPendingEdits';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import Users from '@app/features/user/state/Users';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {
	canUseSelfAssignableRoleSection,
	evaluateSelfAssignableRolePick,
} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PencilSimpleIcon, PlusIcon, ShieldIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useId, useRef, useState} from 'react';

const PICK_ROLES_INTRO_DESCRIPTOR = msg({
	message: 'Pick roles for yourself. You can change them at any time.',
	comment: 'Intro text at the top of the Roles page, where members give themselves self-assignable roles.',
});
const MAX_ROLES_ERROR_DESCRIPTOR = msg({
	message: 'You can only have {count} roles from this section. Remove one first.',
	comment: 'Error on the Roles page when the member already has as many roles from a section as it allows.',
});
const TIMED_OUT_ERROR_DESCRIPTOR = msg({
	message: "You can't change your roles while you're timed out.",
	comment: 'Error on the Roles page when the member is timed out.',
});
const ACCOUNT_LIMITED_ERROR_DESCRIPTOR = msg({
	message: "Your account is limited. You can't change your roles right now.",
	comment: 'Error on the Roles page when the member account is limited.',
});
const RATE_LIMITED_ERROR_DESCRIPTOR = msg({
	message: "You're changing roles too quickly. Wait a few seconds and try again.",
	comment: 'Error on the Roles page when the member changes roles too often.',
});
const ROLE_UPDATE_FAILED_DESCRIPTOR = msg({
	message: "Couldn't update {roleName}. Try again.",
	comment: 'Error on the Roles page when picking or removing a role fails. {roleName} is the role name.',
});

interface EditorOpening {
	readonly startWithNewSection: boolean;
	readonly focusSectionKey: string | null;
}

interface SelfAssignableRolesViewProps {
	readonly guildId: string;
	readonly variant?: 'page' | 'modal';
}

export const SelfAssignableRolesView: React.FC<SelfAssignableRolesViewProps> = observer(
	function SelfAssignableRolesView({guildId, variant = 'page'}) {
		const {i18n} = useLingui();
		const guild = Guilds.getGuild(guildId);
		const currentUserId = Users.currentUser?.id ?? null;
		const member = currentUserId ? GuildMembers.getMember(guildId, currentUserId) : null;
		const canEdit = canEditSelfAssignableRoles(guildId);
		const messageStatus = GuildVerification.getVerificationStatus(guildId);
		const verification =
			messageStatus?.reason === VerificationFailureReason.TIMED_OUT
				? messageStatus
				: GuildVerification.getVerificationLevelStatus(guildId);
		const [editing, setEditing] = useState<EditorOpening | null>(() =>
			SelfAssignableRoleEditor.getDraft(guildId) ? {startWithNewSection: false, focusSectionKey: null} : null,
		);
		const openEditor = (focusSectionKey: string | null) => setEditing({startWithNewSection: false, focusSectionKey});
		const editButtonRef = useRef<HTMLButtonElement>(null);
		const addSectionRef = useRef<HTMLButtonElement>(null);
		const verificationNoticeId = useId();
		const [errors, setErrors] = useState<ReadonlyMap<string, string>>(() => new Map());
		const wasEditingRef = useRef(editing != null);
		const memberRoles = member?.roles;
		const openRequested = SelfAssignableRoleEditor.openRequests.has(guildId);
		useEffect(() => {
			if (openRequested && SelfAssignableRoleEditor.takeOpenRequest(guildId) && canEdit) {
				setEditing((current) => current ?? {startWithNewSection: false, focusSectionKey: null});
			}
		}, [openRequested, guildId, canEdit]);
		useEffect(() => {
			if (editing && !canEdit) setEditing(null);
		}, [editing, canEdit]);
		useEffect(() => {
			if (wasEditingRef.current && !editing) (editButtonRef.current ?? addSectionRef.current)?.focus();
			wasEditingRef.current = editing != null;
		}, [editing]);
		if (!guild) return null;
		const hasConfirmedRole = (roleId: string): boolean => memberRoles?.has(roleId) ?? false;
		const wantsRole = (roleId: string): boolean =>
			currentUserId == null
				? hasConfirmedRole(roleId)
				: MemberPendingEdits.value(guildId, currentUserId, `role:${roleId}`, hasConfirmedRole(roleId));
		const sectionHasRole = (section: GuildSelfAssignableRoleSection): ((roleId: string) => boolean) => {
			if (section.maxRoles !== 1) return wantsRole;
			const pendingPick = section.roles.find((role) => wantsRole(role.id) && !hasConfirmedRole(role.id));
			return pendingPick == null ? wantsRole : (roleId) => roleId === pendingPick.id;
		};
		const describeError = (error: unknown, roleId: string, section: GuildSelfAssignableRoleSection): string | null => {
			const details = readApiError(error);
			const roleName = guild.roles[roleId]?.name ?? roleId;
			switch (details.code) {
				case APIErrorCodes.MAX_SELF_ASSIGNED_ROLES:
					return i18n._(MAX_ROLES_ERROR_DESCRIPTOR, {count: section.maxRoles ?? 0});
				case APIErrorCodes.COMMUNICATION_DISABLED:
					return i18n._(TIMED_OUT_ERROR_DESCRIPTOR);
				case APIErrorCodes.ACCOUNT_LIMITED:
					return i18n._(ACCOUNT_LIMITED_ERROR_DESCRIPTOR);
				case APIErrorCodes.GUILD_VERIFICATION_REQUIRED:
					return null;
			}
			if (details.status === 429 || details.code === APIErrorCodes.RATE_LIMITED) {
				return i18n._(RATE_LIMITED_ERROR_DESCRIPTOR);
			}
			return i18n._(ROLE_UPDATE_FAILED_DESCRIPTOR, {roleName});
		};
		const setOwnRole = (roleId: string, wanted: boolean, section: GuildSelfAssignableRoleSection) => {
			if (currentUserId == null) return;
			GuildMemberCommands.setOwnRole(guildId, currentUserId, roleId, wanted, (error) => {
				const message = describeError(error, roleId, section);
				setErrors((current) => {
					const next = new Map(current);
					if (message == null) next.delete(section.id);
					else next.set(section.id, message);
					return next;
				});
			});
		};
		const toggleRole = (roleId: string, section: GuildSelfAssignableRoleSection) => {
			if (currentUserId == null) return;
			if (errors.size > 0) setErrors(new Map());
			const wanted = !sectionHasRole(section)(roleId);
			if (wanted && section.maxRoles === 1) {
				for (const other of section.roles) {
					if (other.id !== roleId && wantsRole(other.id) && !hasConfirmedRole(other.id)) {
						setOwnRole(other.id, false, section);
					}
				}
			}
			setOwnRole(roleId, wanted, section);
		};
		const removePick = (section: GuildSelfAssignableRoleSection) => {
			if (errors.size > 0) setErrors(new Map());
			const hasRole = sectionHasRole(section);
			for (const role of section.roles) {
				if (hasRole(role.id)) setOwnRole(role.id, false, section);
			}
		};
		const sections = canEdit
			? getAvailableSelfAssignableRoleSections(guild)
			: getVisibleSelfAssignableRoleSections(guild, memberRoles ?? new Set<string>());
		if (!editing && sections.length === 0) {
			return (
				<div className={styles.page} data-flx="guild.self-assignable-roles.view.root">
					<div className={styles.emptyPage} data-flx="guild.self-assignable-roles.view.empty">
						<StatusSlate
							Icon={ShieldIcon}
							title={i18n._(canEdit ? NO_SECTIONS_TITLE_DESCRIPTOR : NOTHING_TO_PICK_TITLE_DESCRIPTOR)}
							description={i18n._(canEdit ? NO_SECTIONS_FOR_EDITORS_DESCRIPTOR : NO_ROLES_TO_PICK_DESCRIPTOR)}
							data-flx="guild.self-assignable-roles.self-assignable-roles-view.status-slate"
						/>
						{canEdit && (
							<Button
								ref={addSectionRef}
								variant="primary"
								leftIcon={
									<PlusIcon
										size={remFromPx(18)}
										weight="bold"
										data-flx="guild.self-assignable-roles.self-assignable-roles-view.plus-icon"
									/>
								}
								onClick={() => setEditing({startWithNewSection: true, focusSectionKey: null})}
								data-flx="guild.self-assignable-roles.view.add-section"
							>
								{i18n._(ADD_SECTION_DESCRIPTOR)}
							</Button>
						)}
					</div>
				</div>
			);
		}
		if (editing) {
			return (
				<div className={styles.page} data-flx="guild.self-assignable-roles.view.root">
					<div
						className={styles.layout}
						data-variant={variant}
						data-mode="edit"
						data-flx="guild.self-assignable-roles.view.layout"
					>
						<div className={styles.main} data-flx="guild.self-assignable-roles.view.main">
							<SelfAssignableRoleSectionsEditor
								guild={guild}
								startWithNewSection={editing.startWithNewSection}
								focusSectionKey={editing.focusSectionKey}
								onClose={() => setEditing(null)}
								data-flx="guild.self-assignable-roles.view.editor"
							/>
						</div>
					</div>
				</div>
			);
		}
		const cards = sections.map(({section, roles: resolvedRoles}, sectionIndex) => {
			const roles = resolvedRoles.filter(({role}) => !role.managed);
			const sectionRoleIds = section.roles.map((role) => role.id);
			const hasRole = sectionHasRole(section);
			const usable = canUseSelfAssignableRoleSection(section.requiredRoleIds, memberRoles);
			return (
				<section key={section.id} className={styles.card} data-flx="guild.self-assignable-roles.view.section">
					<SelfAssignableRoleSectionBody
						guildId={guildId}
						sectionReference={formatSectionReference(
							i18n,
							sectionIndex + 1,
							getSectionName(i18n, guild, section.content),
						)}
						content={section.content}
						roles={roles}
						maxRoles={section.maxRoles}
						requiredRoleCount={section.requiredRoleIds.length}
						requiredRoleNames={section.requiredRoleIds.flatMap((roleId) => {
							const role = guild.roles[roleId];
							return role == null ? [] : [role.name];
						})}
						usable={usable}
						pickingBlockedBy={verification.canAccess ? null : verificationNoticeId}
						showGateNote={canEdit}
						onEditSection={canEdit ? () => openEditor(section.id) : undefined}
						error={errors.get(section.id)}
						hasRole={hasRole}
						canPick={(role) =>
							usable &&
							evaluateSelfAssignableRolePick({sectionRoleIds, maxRoles: section.maxRoles, roleId: role.id, hasRole})
								.allowed
						}
						onToggle={(roleId) => toggleRole(roleId, section)}
						onRemoveAll={() => removePick(section)}
						data-flx="guild.self-assignable-roles.view.section-body"
					/>
				</section>
			);
		});
		const holdsRoles = sections.some(({section, roles}) => {
			const hasRole = sectionHasRole(section);
			return roles.some(({role}) => !role.managed && hasRole(role.id));
		});
		return (
			<div className={styles.page} data-flx="guild.self-assignable-roles.view.root">
				<div
					className={styles.layout}
					data-variant={variant}
					data-mode="view"
					data-flx="guild.self-assignable-roles.view.layout"
				>
					<div className={styles.intro} data-flx="guild.self-assignable-roles.view.intro">
						{(verification.canAccess || canEdit) && (
							<div className={styles.pageHeader} data-flx="guild.self-assignable-roles.view.page-header">
								<p
									className={styles.pageDescription}
									data-flx="guild.self-assignable-roles.self-assignable-roles-view.page-description"
								>
									{verification.canAccess ? i18n._(PICK_ROLES_INTRO_DESCRIPTOR) : null}
								</p>
								{canEdit && (
									<Button
										ref={editButtonRef}
										variant="secondary"
										small={true}
										leftIcon={
											<PencilSimpleIcon
												size={remFromPx(16)}
												weight="fill"
												data-flx="guild.self-assignable-roles.self-assignable-roles-view.pencil-simple-icon"
											/>
										}
										onClick={() => openEditor(null)}
										data-flx="guild.self-assignable-roles.view.edit-sections"
									>
										{i18n._(EDIT_SECTIONS_DESCRIPTOR)}
									</Button>
								)}
							</div>
						)}
						<SelfAssignableRolesVerificationNotice
							status={verification}
							holdsRoles={holdsRoles}
							id={verificationNoticeId}
							data-flx="guild.self-assignable-roles.view.verification-notice"
						/>
					</div>
					<div className={styles.cards} data-flx="guild.self-assignable-roles.view.cards">
						{cards}
					</div>
					<div className={styles.profile} data-flx="guild.self-assignable-roles.view.profile">
						<SelfAssignableRolesProfileCard
							guildId={guildId}
							data-flx="guild.self-assignable-roles.view.profile-card"
						/>
					</div>
				</div>
			</div>
		);
	},
);
