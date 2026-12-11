// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {EDIT_SECTIONS_DESCRIPTOR} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import {SelfAssignableRoleSectionsEditor} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleSectionsEditor';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {SelfAssignableRolesProfileCard} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesProfileCard';
import {SelfAssignableRolesEmptyState} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesShared';
import {SelfAssignableRolesVerificationNotice} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesVerificationNotice';
import type {GuildSelfAssignableRoleSection} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import Guilds from '@app/features/guild/state/Guilds';
import GuildVerification, {VerificationFailureReason} from '@app/features/guild/state/GuildVerification';
import SelfAssignableRoleEditor from '@app/features/guild/state/SelfAssignableRoleEditor';
import {
	canEditSelfAssignableRoles,
	getAvailableSelfAssignableRoleSections,
	getRoleSelfAssignableBlock,
	getSelfAssignableRoleContext,
	getVisibleSelfAssignableRoleSections,
} from '@app/features/guild/utils/SelfAssignableRoles';
import * as GuildMemberCommands from '@app/features/member/commands/GuildMemberCommands';
import GuildMembers from '@app/features/member/state/GuildMembers';
import MemberPendingEdits from '@app/features/member/state/MemberPendingEdits';
import {SafeMarkdown} from '@app/features/messaging/components/markdown';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import markupStyles from '@app/features/theme/styles/Markup.module.css';
import {Button} from '@app/features/ui/button/Button';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import Users from '@app/features/user/state/Users';
import {extractErrorMessage} from '@app/lib/forms';
import {
	canUseSelfAssignableRoleSection,
	evaluateSelfAssignableRolePick,
} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {CheckIcon, PencilSimpleIcon, PlusIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useId, useRef, useState} from 'react';

const PICK_ROLES_INTRO_DESCRIPTOR = msg({
	message: 'Pick roles for yourself. You can change them at any time.',
	comment: 'Intro text at the top of the Roles page, where members give themselves self-assignable roles.',
});
const EMPTY_SECTION_HINT_DESCRIPTOR = msg({
	message: "Members can't see this section until it has a role.",
	comment: 'Shown on the Roles page under a self-assignable role section whose roles were all deleted.',
});
const PICK_ONE_DESCRIPTOR = msg({
	message: 'Pick one',
	comment:
		'Hint on the Roles page above the roles of a self-assignable role section where members can only have one role. Picking another role swaps it.',
});
const PICK_UP_TO_DESCRIPTOR = msg({
	message: 'Pick up to {count}',
	comment:
		'Hint on the Roles page above the roles of a self-assignable role section that limits how many of its roles a member can have. {count} is the limit and is at least 2.',
});
const LOCKED_SECTION_HINT_DESCRIPTOR = msg({
	message: 'Only members with a required role can see this section.',
	comment: 'Shown on the Roles page under a self-assignable role section that only members with certain roles can see.',
});
const NO_SECTIONS_FOR_EDITORS_DESCRIPTOR = msg({
	message: 'Add a section with some text and roles, and members can pick those roles here.',
	comment: 'Empty state of the Roles page for community managers when no self-assignable role sections exist.',
});
const NO_ROLES_TO_PICK_DESCRIPTOR = msg({
	message: 'There are no roles to pick right now.',
	comment: 'Empty state of the Roles page for members when the community has no self-assignable roles.',
});

const SPLIT_ROLE_OPTIONS_AFTER = 6;

type RoleOptionsStyle = React.CSSProperties & {'--role-option-rows': number};

interface RoleToggleProps {
	readonly role: GuildRole;
	readonly description: string;
	readonly layout: 'chip' | 'card';
	readonly single: boolean;
	readonly selected: boolean;
	readonly disabled: boolean;
	readonly onToggle: () => void;
}

const RoleToggle: React.FC<RoleToggleProps> = observer(function RoleToggle({
	role,
	description,
	layout,
	single,
	selected,
	disabled,
	onToggle,
}) {
	const nameId = useId();
	const descriptionId = useId();
	const card = layout === 'card';
	const hasDescription = card && description.length > 0;
	const content = (
		<>
			<span
				className={styles.roleSwatch}
				style={{backgroundColor: getRoleSwatchColor(role)}}
				data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.role-swatch"
			/>
			<span
				className={styles.roleOptionText}
				data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.role-option-text"
			>
				<span
					id={nameId}
					className={styles.roleOptionName}
					data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.role-option-name"
				>
					{role.name}
				</span>
				{hasDescription && (
					<span
						id={descriptionId}
						className={styles.roleOptionDescription}
						data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.role-option-description"
					>
						{description}
					</span>
				)}
			</span>
			<span
				className={clsx(styles.roleMark, !single && styles.roleMarkSquare, selected && styles.roleMarkChecked)}
				aria-hidden={true}
				data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.role-mark"
			>
				<CheckIcon
					weight="bold"
					data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.check-icon"
				/>
			</span>
		</>
	);
	const buttonProps = {
		type: 'button',
		className: clsx(styles.roleOption, card && styles.roleOptionCard, selected && styles.roleOptionSelected),
		'aria-labelledby': hasDescription ? nameId : undefined,
		'aria-describedby': hasDescription ? descriptionId : undefined,
		disabled,
		onClick: onToggle,
	} as const;
	return (
		<FocusRing offset={-2} data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.focus-ring">
			{single ? (
				<button
					{...buttonProps}
					role="radio"
					aria-checked={selected}
					data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.role-card.radio.button"
				>
					{content}
				</button>
			) : (
				<button
					{...buttonProps}
					aria-pressed={selected}
					data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle.role-card.toggle.button"
				>
					{content}
				</button>
			)}
		</FocusRing>
	);
});

interface SelfAssignableRolesViewProps {
	readonly guildId: string;
	readonly variant?: 'page' | 'modal';
}

export const SelfAssignableRolesView: React.FC<SelfAssignableRolesViewProps> = observer(
	function SelfAssignableRolesView({guildId, variant = 'page'}) {
		const {i18n} = useLingui();
		const groupIdPrefix = useId();
		const guild = Guilds.getGuild(guildId);
		const currentUserId = Users.currentUser?.id ?? null;
		const member = currentUserId ? GuildMembers.getMember(guildId, currentUserId) : null;
		const canEdit = canEditSelfAssignableRoles(guildId);
		const messageStatus = GuildVerification.getVerificationStatus(guildId);
		const verification =
			messageStatus?.reason === VerificationFailureReason.TIMED_OUT
				? messageStatus
				: GuildVerification.getVerificationLevelStatus(guildId);
		const [editing, setEditing] = useState<{startWithNewSection: boolean} | null>(() =>
			SelfAssignableRoleEditor.getDraft(guildId) ? {startWithNewSection: false} : null,
		);
		const editButtonRef = useRef<HTMLButtonElement>(null);
		const wasEditingRef = useRef(editing != null);
		const memberRoles = member?.roles;
		const openRequested = SelfAssignableRoleEditor.openRequests.has(guildId);
		useEffect(() => {
			if (openRequested && SelfAssignableRoleEditor.takeOpenRequest(guildId) && canEdit) {
				setEditing((current) => current ?? {startWithNewSection: false});
			}
		}, [openRequested, guildId, canEdit]);
		useEffect(() => {
			if (editing && !canEdit) setEditing(null);
		}, [editing, canEdit]);
		useEffect(() => {
			if (wasEditingRef.current && !editing) editButtonRef.current?.focus();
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
		const showToggleError = (error: unknown) => ToastCommands.error(extractErrorMessage(i18n, error));
		const toggleRole = (roleId: string, section: GuildSelfAssignableRoleSection) => {
			if (currentUserId == null) return;
			const wanted = !sectionHasRole(section)(roleId);
			if (wanted && section.maxRoles === 1) {
				for (const other of section.roles) {
					if (other.id !== roleId && wantsRole(other.id) && !hasConfirmedRole(other.id)) {
						GuildMemberCommands.setOwnRole(guildId, currentUserId, other.id, false, showToggleError);
					}
				}
			}
			GuildMemberCommands.setOwnRole(guildId, currentUserId, roleId, wanted, showToggleError);
		};
		const sections = canEdit
			? getAvailableSelfAssignableRoleSections(guild)
			: getVisibleSelfAssignableRoleSections(guild, memberRoles ?? new Set<string>());
		const roleContext = getSelfAssignableRoleContext(guild);
		let body: React.ReactNode;
		if (editing) {
			body = (
				<SelfAssignableRoleSectionsEditor
					guild={guild}
					startWithNewSection={editing.startWithNewSection}
					onClose={() => setEditing(null)}
					data-flx="guild.self-assignable-roles.self-assignable-roles-view.self-assignable-role-sections-editor"
				/>
			);
		} else if (sections.length === 0) {
			body = (
				<SelfAssignableRolesEmptyState
					message={i18n._(canEdit ? NO_SECTIONS_FOR_EDITORS_DESCRIPTOR : NO_ROLES_TO_PICK_DESCRIPTOR)}
					data-flx="guild.self-assignable-roles.self-assignable-roles-view.self-assignable-roles-empty-state"
				>
					{canEdit && (
						<Button
							small={true}
							leftIcon={
								<PlusIcon
									size={remFromPx(16)}
									weight="bold"
									data-flx="guild.self-assignable-roles.self-assignable-roles-view.plus-icon"
								/>
							}
							onClick={() => setEditing({startWithNewSection: true})}
							data-flx="guild.self-assignable-roles.self-assignable-roles-view.button.set-editing--2"
						>
							<Trans>Add section</Trans>
						</Button>
					)}
				</SelfAssignableRolesEmptyState>
			);
		} else {
			body = sections.map(({section, roles}) => {
				const limit = section.maxRoles != null && section.maxRoles < roles.length ? section.maxRoles : null;
				const single = section.maxRoles === 1;
				const sectionRoleIds = section.roles.map((role) => role.id);
				const hasRole = sectionHasRole(section);
				const usable = canUseSelfAssignableRoleSection(section.requiredRoleIds, memberRoles);
				const canPick = (role: GuildRole) =>
					usable &&
					getRoleSelfAssignableBlock(role, roleContext) == null &&
					evaluateSelfAssignableRolePick({sectionRoleIds, maxRoles: section.maxRoles, roleId: role.id, hasRole})
						.allowed;
				const layout = roles.some(({description}) => description.length > 0) ? 'card' : 'chip';
				const split = layout === 'chip' && roles.length > SPLIT_ROLE_OPTIONS_AFTER;
				const hintId = `${groupIdPrefix}-${section.id}`;
				return (
					<section
						key={section.id}
						className={styles.section}
						data-flx="guild.self-assignable-roles.self-assignable-roles-view.section"
					>
						{section.content.length > 0 && (
							<div
								className={clsx(markupStyles.markup, styles.sectionContent)}
								data-flx="guild.self-assignable-roles.self-assignable-roles-view.section-content"
							>
								<SafeMarkdown
									content={section.content}
									options={{context: MarkdownContext.STANDARD_WITHOUT_JUMBO, guildId}}
									data-flx="guild.self-assignable-roles.self-assignable-roles-view.safe-markdown"
								/>
							</div>
						)}
						{canEdit && section.requiredRoleIds.length > 0 && (
							<p
								className={styles.sectionHint}
								data-flx="guild.self-assignable-roles.self-assignable-roles-view.section-hint"
							>
								{i18n._(LOCKED_SECTION_HINT_DESCRIPTOR)}
							</p>
						)}
						{limit != null && (
							<p
								id={hintId}
								className={styles.sectionHint}
								data-flx="guild.self-assignable-roles.self-assignable-roles-view.section-hint"
							>
								{limit === 1 ? i18n._(PICK_ONE_DESCRIPTOR) : i18n._(PICK_UP_TO_DESCRIPTOR, {count: limit})}
							</p>
						)}
						{roles.length > 0 ? (
							<div
								className={clsx(styles.roleOptions, split && styles.roleOptionsSplit)}
								style={split ? ({'--role-option-rows': Math.ceil(roles.length / 2)} as RoleOptionsStyle) : undefined}
								role={single ? 'radiogroup' : 'group'}
								aria-describedby={limit != null ? hintId : undefined}
								data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-cards"
							>
								{roles.map(({role, description}) => (
									<RoleToggle
										key={role.id}
										role={role}
										description={description}
										layout={layout}
										single={single}
										selected={hasRole(role.id)}
										disabled={!verification.canAccess || !canPick(role)}
										onToggle={() => toggleRole(role.id, section)}
										data-flx="guild.self-assignable-roles.self-assignable-roles-view.role-toggle"
									/>
								))}
							</div>
						) : (
							<p
								className={styles.sectionHint}
								data-flx="guild.self-assignable-roles.self-assignable-roles-view.section-hint"
							>
								{i18n._(EMPTY_SECTION_HINT_DESCRIPTOR)}
							</p>
						)}
					</section>
				);
			});
		}
		const showIntro = !editing && sections.length > 0;
		const showEditButton = canEdit && !editing;
		return (
			<div
				className={styles.layoutContainer}
				data-flx="guild.self-assignable-roles.self-assignable-roles-view.layout-container"
			>
				<div
					className={clsx(styles.layout, variant === 'modal' && styles.layoutInModal)}
					data-flx="guild.self-assignable-roles.self-assignable-roles-view.layout"
				>
					<div
						className={styles.profileColumn}
						data-flx="guild.self-assignable-roles.self-assignable-roles-view.profile-column"
					>
						<SelfAssignableRolesProfileCard
							guildId={guildId}
							data-flx="guild.self-assignable-roles.self-assignable-roles-view.self-assignable-roles-profile-card"
						/>
					</div>
					<div className={styles.view} data-flx="guild.self-assignable-roles.self-assignable-roles-view.view">
						{(showIntro || showEditButton) && (
							<div className={styles.intro} data-flx="guild.self-assignable-roles.self-assignable-roles-view.intro">
								{showIntro && (
									<p
										className={styles.introText}
										data-flx="guild.self-assignable-roles.self-assignable-roles-view.intro-text"
									>
										{i18n._(PICK_ROLES_INTRO_DESCRIPTOR)}
									</p>
								)}
								{showEditButton && (
									<Tooltip
										text={i18n._(EDIT_SECTIONS_DESCRIPTOR)}
										data-flx="guild.self-assignable-roles.self-assignable-roles-view.tooltip"
									>
										<Button
											ref={editButtonRef}
											className={styles.introAction}
											square={true}
											small={true}
											variant="secondary"
											icon={
												<PencilSimpleIcon
													size={remFromPx(16)}
													weight="fill"
													data-flx="guild.self-assignable-roles.self-assignable-roles-view.pencil-simple-icon"
												/>
											}
											aria-label={i18n._(EDIT_SECTIONS_DESCRIPTOR)}
											onClick={() => setEditing({startWithNewSection: false})}
											data-flx="guild.self-assignable-roles.self-assignable-roles-view.button.set-editing"
										/>
									</Tooltip>
								)}
							</div>
						)}
						{!editing && sections.length > 0 && (
							<SelfAssignableRolesVerificationNotice
								status={verification}
								data-flx="guild.self-assignable-roles.self-assignable-roles-view.self-assignable-roles-verification-notice"
							/>
						)}
						{body}
					</div>
				</div>
			</div>
		);
	},
);
