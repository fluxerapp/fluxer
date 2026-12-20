// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import {UnsavedChangesBannerContent} from '@app/features/app/components/dialogs/shared/UnsavedChangesBannerContent';
import * as GuildCommands from '@app/features/guild/commands/GuildCommands';
import {
	accessServerProblemId,
	type CantWidenAccess,
	getAccessProblem,
	getUnsavedDeletedRequiredRoleIds,
	requiredDeletedProblemId,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleAccessField';
import {
	ADD_SECTION_DESCRIPTOR,
	EDIT_SECTIONS_DESCRIPTOR,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import {
	openSelfAssignableRolePickerPopout,
	SelfAssignableRolePickerSheet,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolePicker';
import {
	SelfAssignableRoleSectionCard,
	sectionProblemId,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleSectionCard';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {readApiError} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesShared';
import {
	formatSectionReference,
	getSectionName,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableSectionName';
import type {Guild} from '@app/features/guild/models/Guild';
import Guilds from '@app/features/guild/state/Guilds';
import SelfAssignableRoleEditor, {
	type SelfAssignableRoleDraftSection,
} from '@app/features/guild/state/SelfAssignableRoleEditor';
import {
	getAvailableSelfAssignableRoleSections,
	type SelfAssignableRoleRowReason,
} from '@app/features/guild/utils/SelfAssignableRoles';
import {BACK_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {useRoleHierarchy} from '@app/features/permissions/hooks/useRoleHierarchy';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import FocusRingContext from '@app/features/ui/focus_ring/FocusRingContext';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import {InfoAlert} from '@app/features/ui/info_alert/InfoAlert';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import Users from '@app/features/user/state/Users';
import {extractErrorMessage} from '@app/lib/forms';
import {moveKey} from '@app/lib/list/MoveKey';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {
	MAX_SELF_ASSIGNABLE_ROLE_SECTIONS,
	MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION,
} from '@fluxer/constants/src/GuildConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PlusIcon} from '@phosphor-icons/react';
import isEqual from 'lodash/isEqual';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useContext, useEffect, useId, useMemo, useRef, useState} from 'react';

const MAX_SECTIONS_DESCRIPTOR = msg({
	message: 'You can have up to {count} sections.',
	comment: 'Shown under the disabled Add section button in the self-assignable role editor. {count} is 10.',
});
const REMOVE_ANY_TIME_DESCRIPTOR = msg({
	message: 'Members can remove roles they picked at any time.',
	comment: 'Description under the title of the self-assignable role section editor.',
});
const SECTION_MOVED_DESCRIPTOR = msg({
	message: 'Section {from} moved to position {position} of {total}.',
	comment:
		'Screen reader announcement after moving a self-assignable role section with Move up or Move down. {from}, {position} and {total} are numbers.',
});
const PROBLEM_SUMMARY_DESCRIPTOR = msg({
	message: '{count, plural, one {Fix # problem to save.} other {Fix # problems to save.}}',
	comment:
		'Shown in the unsaved changes bar of the self-assignable role editor when some sections have problems. Save then jumps to the first problem.',
});
const SECTIONS_SAVED_DESCRIPTOR = msg({
	message: 'Sections saved.',
	comment: 'Toast after the self-assignable role sections were saved.',
});
const DISCARD_TITLE_DESCRIPTOR = msg({
	message: 'Discard your changes?',
	comment: 'Title of the dialog shown when leaving the self-assignable role editor with unsaved changes.',
});
const DISCARD_BODY_DESCRIPTOR = msg({
	message: "Your changes to these sections haven't been saved.",
	comment: 'Body of the dialog shown when leaving the self-assignable role editor with unsaved changes.',
});
const KEEP_EDITING_DESCRIPTOR = msg({
	message: 'Keep editing',
	comment: 'Button that closes the discard dialog and returns to the self-assignable role editor.',
});
const DISCARD_DESCRIPTOR = msg({
	message: 'Discard',
	comment: 'Button that throws away unsaved changes in the self-assignable role editor.',
});
const SAVE_MISSING_PERMISSIONS_DESCRIPTOR = msg({
	message: "You don't have permission to save these sections. You need Manage community and Manage roles.",
	comment:
		'Error when saving self-assignable role sections without the right permissions. "Manage community" and "Manage roles" are permission names.',
});
const SAVE_UNAVAILABLE_DESCRIPTOR = msg({
	message: "Members can't pick roles in this community anymore. Your changes weren't saved.",
	comment:
		'Error when saving the sections of the Roles page, where members pick their own roles, after that page was turned off for the community.',
});
const SAVE_RATE_LIMITED_DESCRIPTOR = msg({
	message: "You're saving too often. Wait a minute and try again.",
	comment: 'Error when saving self-assignable role sections too often.',
});
const SAVE_FAILED_DESCRIPTOR = msg({
	message: "Couldn't save your sections. Try again.",
	comment:
		'Error when saving self-assignable role sections fails for a reason that is not shown on a section, for example when the connection drops or the server has an error.',
});
const SAVE_CONTENT_BLOCKED_DESCRIPTOR = msg({
	message: "Some of this text isn't allowed. Change it and try again.",
	comment:
		'Error when saving self-assignable role sections whose text or role descriptions contain blocked words or links.',
});
const SECTION_DELETED_DESCRIPTOR = msg({
	message: 'Section deleted.',
	comment:
		'Shown in place of a self-assignable role section without roles right after it was deleted in the editor, next to an Undo button. Nothing is saved until Save changes.',
});
const SECTION_WITH_ROLES_DELETED_DESCRIPTOR = msg({
	message: 'Deleted the section with {roleList}.',
	comment:
		'Shown in place of a self-assignable role section right after it was deleted in the editor, next to an Undo button. Nothing is saved until Save changes. {roleList} is the names of the roles in the section joined with "and", for example "Gamers and Writers".',
});
const UNDO_DESCRIPTOR = msg({
	message: 'Undo',
	comment: 'Button that brings back a self-assignable role section that was just deleted in the editor.',
});
const STALE_DESCRIPTOR = msg({
	message: 'These sections changed since you started editing. Saving replaces them with your version.',
	comment:
		'Notice in the self-assignable role section editor when someone else saved the sections, or a role in them was deleted, while the current user had unsaved changes.',
});
const RELOAD_DESCRIPTOR = msg({
	message: 'Discard my changes',
	comment:
		'Button in the notice shown when the self-assignable role sections changed while editing. Throws away the unsaved changes and shows the latest sections.',
});
const ROLE_DELETED_DESCRIPTOR = msg({
	message: 'This role was deleted.',
	comment: 'Problem shown under a role in a self-assignable role section that no longer exists.',
});

type DraftSection = SelfAssignableRoleDraftSection;

interface ServerErrors {
	readonly rows: ReadonlyMap<string, ReadonlyMap<string, string>>;
	readonly reasons: ReadonlyMap<string, ReadonlyMap<string, SelfAssignableRoleRowReason>>;
	readonly chips: ReadonlyMap<string, ReadonlyMap<number, string>>;
	readonly general: string | null;
}

const NO_SERVER_ERRORS: ServerErrors = {rows: new Map(), reasons: new Map(), chips: new Map(), general: null};
const EMPTY_ROW_MESSAGES: ReadonlyMap<string, string> = new Map();
const EMPTY_CHIP_MESSAGES: ReadonlyMap<number, string> = new Map();
const EMPTY_ROW_REASONS: ReadonlyMap<string, SelfAssignableRoleRowReason> = new Map();

function createDraft(guild: Guild): Array<DraftSection> {
	return getAvailableSelfAssignableRoleSections(guild).map(({section, roles}) => ({
		key: section.id,
		id: section.id,
		content: section.content,
		roles: roles.map(({role, description}) => ({id: role.id, description})),
		maxRoles: section.maxRoles,
		restricted: section.requiredRoleIds.length > 0,
		requiredRoleIds: section.requiredRoleIds,
	}));
}

function toSectionsPayload(draft: ReadonlyArray<DraftSection>): Array<GuildCommands.SelfAssignableRoleSectionInput> {
	return draft.map((section) => ({
		...(section.id ? {id: section.id} : {}),
		content: section.content.trim(),
		roles: section.roles.map((role) => ({id: role.id, description: role.description.trim()})),
		max_roles: section.maxRoles,
		required_role_ids: section.restricted ? [...section.requiredRoleIds] : [],
	}));
}

function addToMap<K, V>(map: Map<string, Map<K, V>>, key: string, inner: K, value: V): void {
	let entries = map.get(key);
	if (entries == null) {
		entries = new Map();
		map.set(key, entries);
	}
	entries.set(inner, value);
}

function sectionReferences(i18n: I18n, guild: Guild, sections: ReadonlyArray<DraftSection>): Array<string> {
	return sections.map((section, index) =>
		formatSectionReference(i18n, index + 1, getSectionName(i18n, guild, section.content)),
	);
}

interface RoleOrigin {
	readonly key: string;
	readonly position: number;
}

function roleOrigins(sections: ReadonlyArray<DraftSection>, key: string): Map<string, RoleOrigin> {
	const map = new Map<string, RoleOrigin>();
	for (const section of sections) {
		if (section.key === key) continue;
		section.roles.forEach((role, position) => map.set(role.id, {key: section.key, position}));
	}
	return map;
}

function restoreIndex(current: ReadonlyArray<string>, snapshot: ReadonlyArray<string>, roleId: string): number {
	const position = snapshot.indexOf(roleId);
	if (position === -1) return current.length;
	const before = current.findIndex((id) => {
		const index = snapshot.indexOf(id);
		return index === -1 || index > position;
	});
	return before === -1 ? current.length : before;
}

function otherSectionIndexes(sections: ReadonlyArray<DraftSection>, key: string): Map<string, number> {
	const map = new Map<string, number>();
	sections.forEach((section, index) => {
		if (section.key === key) return;
		for (const role of section.roles) map.set(role.id, index);
	});
	return map;
}

interface SelfAssignableRoleSectionsEditorProps {
	readonly guild: Guild;
	readonly startWithNewSection: boolean;
	readonly focusSectionKey: string | null;
	readonly onClose: () => void;
}

interface DeletedSection {
	readonly section: DraftSection;
	readonly index: number;
}

function findScroller(node: HTMLElement | null): HTMLElement | null {
	let scroller = node?.parentElement ?? null;
	while (scroller && !/(auto|scroll)/.test(getComputedStyle(scroller).overflowY)) scroller = scroller.parentElement;
	return scroller;
}

function sameCantWiden(a: CantWidenAccess | null, b: CantWidenAccess | null): boolean {
	return (
		a === b ||
		(a != null &&
			b != null &&
			a.roleName === b.roleName &&
			a.yourRoleName === b.yourRoleName &&
			isEqual(a.allowedRoleIds, b.allowedRoleIds))
	);
}

export const SelfAssignableRoleSectionsEditor: React.FC<SelfAssignableRoleSectionsEditorProps> = observer(
	function SelfAssignableRoleSectionsEditor({guild, startWithNewSection, focusSectionKey, onClose}) {
		const {i18n} = useLingui();
		const isMobile = MobileLayout.enabled;
		const titleId = useId();
		const headingRef = useRef<HTMLHeadingElement>(null);
		const undoRef = useRef<HTMLButtonElement>(null);
		const [storedDraft] = useState(() => SelfAssignableRoleEditor.getDraft(guild.id));
		const nextKeyRef = useRef(storedDraft?.nextKey ?? 0);
		const createSection = useCallback((): DraftSection => {
			nextKeyRef.current += 1;
			return {
				key: `new-${nextKeyRef.current}`,
				id: null,
				content: '',
				roles: [],
				maxRoles: null,
				restricted: false,
				requiredRoleIds: [],
			};
		}, []);
		const [initialDraft, setInitialDraft] = useState<ReadonlyArray<DraftSection>>(
			() => storedDraft?.initial ?? createDraft(guild),
		);
		const [draft, setDraftState] = useState<ReadonlyArray<DraftSection>>(() => {
			if (storedDraft) return storedDraft.sections;
			return startWithNewSection && initialDraft.length === 0 ? [createSection()] : initialDraft;
		});
		const draftRef = useRef(draft);
		draftRef.current = draft;
		const initialRef = useRef(initialDraft);
		initialRef.current = initialDraft;
		const [serverErrors, setServerErrors] = useState<ServerErrors>(NO_SERVER_ERRORS);
		const [stale, setStale] = useState(false);
		const [deleted, setDeleted] = useState<DeletedSection | null>(null);
		const [showProblems, setShowProblems] = useState(false);
		const setDraft = useCallback((update: (current: ReadonlyArray<DraftSection>) => ReadonlyArray<DraftSection>) => {
			setDraftState(update);
			setServerErrors(NO_SERVER_ERRORS);
		}, []);
		const rootRef = useRef<HTMLElement>(null);
		const ringContext = useContext(FocusRingContext);
		const {canManageRole, currentUserHighestRole} = useRoleHierarchy(guild);
		const currentUserId = Users.currentUserId;
		const isOwner = currentUserId != null && guild.isOwner(currentUserId);
		const savedById = useMemo(() => new Map(initialDraft.map((section) => [section.id, section])), [initialDraft]);
		const savedRequiredByRoleId = useMemo(() => {
			const map = new Map<string, ReadonlyArray<string>>();
			for (const section of guild.selfAssignableRoleSections) {
				for (const role of section.roles) map.set(role.id, section.requiredRoleIds);
			}
			return map;
		}, [guild.selfAssignableRoleSections]);
		const [saving, setSaving] = useState(false);
		const focusProblemRef = useRef(false);
		const [, setProblemJump] = useState(0);
		const focusSectionRef = useRef<string | null>(null);
		const [moveAnnouncement, setMoveAnnouncement] = useState('');
		const [picker, setPicker] = useState<{
			readonly key: string;
			readonly mode: 'section' | 'required';
			readonly origins: ReadonlyMap<string, RoleOrigin>;
			readonly snapshot: DraftSection;
		} | null>(null);
		const initialPayload = useMemo(() => toSectionsPayload(initialDraft), [initialDraft]);
		const isDirty = !isEqual(toSectionsPayload(draft), initialPayload);
		const isDirtyRef = useRef(isDirty);
		isDirtyRef.current = isDirty;
		const savedSections = guild.selfAssignableRoleSections;
		const resetRevision = SelfAssignableRoleEditor.getResetRevision(guild.id);
		const resetRevisionRef = useRef(resetRevision);
		useEffect(() => {
			if (saving) return;
			const wasReset = resetRevisionRef.current !== resetRevision;
			resetRevisionRef.current = resetRevision;
			const next = createDraft(guild);
			if (!wasReset) {
				if (isEqual(toSectionsPayload(next), toSectionsPayload(initialRef.current))) return;
				if (isDirtyRef.current) {
					setInitialDraft(next);
					setStale(true);
					return;
				}
			}
			setInitialDraft(next);
			setDraftState(next);
			setServerErrors(NO_SERVER_ERRORS);
			setStale(false);
			setDeleted(null);
		}, [guild, savedSections, resetRevision, saving]);
		useEffect(() => {
			if (isDirty) {
				SelfAssignableRoleEditor.keepDraft(guild.id, {
					initial: initialDraft,
					sections: draft,
					nextKey: nextKeyRef.current,
				});
			} else {
				SelfAssignableRoleEditor.discardDraft(guild.id);
				setStale(false);
			}
		}, [guild.id, isDirty, initialDraft, draft]);
		useEffect(() => {
			const root = rootRef.current;
			if (!root) return;
			const focusSection =
				focusSectionKey == null
					? null
					: root.querySelector<HTMLElement>(
							`[data-self-assignable-section-key="${CSS.escape(focusSectionKey)}"] [data-self-assignable-section-text="true"]`,
						);
			if (focusSection != null) {
				focusSection.focus({preventScroll: true});
				focusSection.scrollIntoView({block: 'center'});
				return;
			}
			findScroller(root)?.scrollTo({top: 0});
			const target =
				root.querySelector<HTMLElement>('[data-self-assignable-section-text="true"]') ??
				root.querySelector<HTMLElement>('[data-flx="guild.self-assignable-roles.editor.add-section"]');
			target?.focus({preventScroll: true});
		}, []);
		useEffect(() => {
			if (deleted != null) undoRef.current?.focus({preventScroll: true});
		}, [deleted]);
		useEffect(() => {
			const key = focusSectionRef.current;
			if (key == null) return;
			focusSectionRef.current = null;
			rootRef.current
				?.querySelector<HTMLElement>(
					`[data-self-assignable-section-key="${CSS.escape(key)}"] [data-self-assignable-section-text="true"]`,
				)
				?.focus();
		}, [draft]);
		const close = () => {
			SelfAssignableRoleEditor.discardDraft(guild.id);
			onClose();
		};
		const requestClose = () => {
			if (saving) return;
			if (!isDirty) {
				close();
				return;
			}
			ModalCommands.push(
				modal(() => (
					<ConfirmModal
						title={i18n._(DISCARD_TITLE_DESCRIPTOR)}
						description={i18n._(DISCARD_BODY_DESCRIPTOR)}
						primaryText={i18n._(DISCARD_DESCRIPTOR)}
						primaryVariant="danger"
						secondaryText={i18n._(KEEP_EDITING_DESCRIPTOR)}
						onPrimary={close}
						data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.discard-confirm"
					/>
				)),
			);
		};
		const updateSection = useCallback(
			(key: string, update: (section: DraftSection) => DraftSection) => {
				setDraft((current) => current.map((section) => (section.key === key ? update(section) : section)));
			},
			[setDraft],
		);
		const setRoleInSection = useCallback(
			(key: string, roleId: string, checked: boolean, snapshot: DraftSection) => {
				updateSection(key, (section) => {
					if (!checked) return {...section, roles: section.roles.filter((role) => role.id !== roleId)};
					if (section.roles.some((role) => role.id === roleId)) return section;
					if (section.roles.length >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION) return section;
					const entry = snapshot.roles.find((role) => role.id === roleId) ?? {id: roleId, description: ''};
					const roles = [...section.roles];
					const index = restoreIndex(
						roles.map((role) => role.id),
						snapshot.roles.map((role) => role.id),
						roleId,
					);
					roles.splice(index, 0, entry);
					return {...section, roles};
				});
			},
			[updateSection],
		);
		const moveRole = useCallback(
			(key: string, roleId: string, position: number | null) => {
				setDraft((current) => {
					const target = current.find((section) => section.key === key);
					if (target == null || target.roles.length >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION) return current;
					return current.map((section) => {
						if (section.key === key) {
							if (section.roles.some((role) => role.id === roleId)) return section;
							const moved = current.flatMap((other) => other.roles).find((role) => role.id === roleId) ?? {
								id: roleId,
								description: '',
							};
							const roles = [...section.roles];
							roles.splice(position ?? roles.length, 0, moved);
							return {...section, roles};
						}
						return {...section, roles: section.roles.filter((role) => role.id !== roleId)};
					});
				});
			},
			[setDraft],
		);
		const moveRoleBack = useCallback(
			(origins: ReadonlyMap<string, RoleOrigin>, roleId: string) => {
				const origin = origins.get(roleId);
				if (origin != null) moveRole(origin.key, roleId, origin.position);
			},
			[moveRole],
		);
		const setRequiredRole = useCallback(
			(key: string, roleId: string, checked: boolean, snapshot: DraftSection) => {
				updateSection(key, (section) => {
					if (!checked) return {...section, requiredRoleIds: section.requiredRoleIds.filter((id) => id !== roleId)};
					if (section.requiredRoleIds.includes(roleId)) return section;
					if (section.requiredRoleIds.length >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION) return section;
					const requiredRoleIds = [...section.requiredRoleIds];
					requiredRoleIds.splice(restoreIndex(requiredRoleIds, snapshot.requiredRoleIds, roleId), 0, roleId);
					return {...section, requiredRoleIds};
				});
			},
			[updateSection],
		);
		const moveSection = useCallback(
			(key: string, offset: number) => {
				const current = draftRef.current;
				const index = current.findIndex((section) => section.key === key);
				const target = index + offset;
				if (index === -1 || target < 0 || target >= current.length) return;
				setDraft((latest) => {
					const byKey = new Map(latest.map((section) => [section.key, section]));
					return moveKey([...byKey.keys()], key, target).map((sectionKey) => byKey.get(sectionKey)!);
				});
				setMoveAnnouncement(
					i18n._(SECTION_MOVED_DESCRIPTOR, {from: index + 1, position: target + 1, total: current.length}),
				);
				window.requestAnimationFrame(() => {
					const trigger = rootRef.current?.querySelector<HTMLElement>(
						`[data-self-assignable-section-key="${CSS.escape(key)}"] [aria-haspopup="menu"]`,
					);
					if (trigger == null) return;
					trigger.focus({preventScroll: true});
					trigger.scrollIntoView({block: 'center'});
					ringContext.invalidate();
				});
			},
			[setDraft, i18n, ringContext],
		);
		const deleteSection = useCallback(
			(key: string) => {
				const index = draftRef.current.findIndex((section) => section.key === key);
				const section = draftRef.current[index];
				if (section == null) return;
				setDraft((current) => current.filter((candidate) => candidate.key !== key));
				setDeleted({section, index});
			},
			[setDraft],
		);
		const undoable =
			deleted != null &&
			!deleted.section.roles.some(({id}) => draft.some((section) => section.roles.some((role) => role.id === id)));
		const undoDelete = () => {
			if (deleted == null || !undoable) return;
			setDraft((current) => {
				if (current.length >= MAX_SELF_ASSIGNABLE_ROLE_SECTIONS) return current;
				const next = [...current];
				next.splice(Math.min(deleted.index, next.length), 0, deleted.section);
				return next;
			});
			focusSectionRef.current = deleted.section.key;
			setDeleted(null);
		};
		const allowedRequiredRef = useRef<(section: DraftSection) => ReadonlyArray<string> | null>(() => null);
		const openPicker = useCallback(
			(key: string, target: HTMLElement, mode: 'section' | 'required') => {
				const sections = draftRef.current;
				const origins = roleOrigins(sections, key);
				const section = sections.find((candidate) => candidate.key === key);
				if (section == null) return;
				if (MobileLayout.enabled) {
					setPicker({key, mode, origins, snapshot: section});
					return;
				}
				openSelfAssignableRolePickerPopout(target, {
					guildId: guild.id,
					sectionReferences: sectionReferences(i18n, guild, sections),
					mode,
					selectedRoleIds: mode === 'section' ? section.roles.map((role) => role.id) : section.requiredRoleIds,
					sectionRoleIds: section.roles.map((role) => role.id),
					otherSectionIndexByRoleId: mode === 'section' ? otherSectionIndexes(sections, key) : new Map(),
					savedRequiredByRoleId,
					targetRequiredRoleIds: section.restricted ? section.requiredRoleIds : [],
					allowedRequiredRoleIds: mode === 'required' ? allowedRequiredRef.current(section) : null,
					onToggle: (roleId, checked) =>
						mode === 'section'
							? setRoleInSection(key, roleId, checked, section)
							: setRequiredRole(key, roleId, checked, section),
					onMoveHere: (roleId) => moveRole(key, roleId, null),
					onMoveBack: (roleId) => moveRoleBack(origins, roleId),
				});
			},
			[guild, i18n, savedRequiredByRoleId, setRoleInSection, setRequiredRole, moveRole, moveRoleBack],
		);
		const rowReasons = (section: DraftSection): ReadonlyMap<string, SelfAssignableRoleRowReason> =>
			serverErrors.reasons.get(section.key) ?? EMPTY_ROW_REASONS;
		const cantWidenCache = useRef(new Map<string, CantWidenAccess | null>());
		const cantWiden = (section: DraftSection): CantWidenAccess | null => {
			let next: CantWidenAccess | null = null;
			if (!isOwner) {
				let blockedName: string | null = null;
				let allowed: ReadonlyArray<string> | null = null;
				for (const {id} of section.roles) {
					const role = guild.roles[id];
					const previous = savedRequiredByRoleId.get(id);
					if (role == null || previous == null || previous.length === 0 || canManageRole(role)) continue;
					blockedName ??= role.name;
					allowed = allowed == null ? previous : allowed.filter((roleId) => previous.includes(roleId));
				}
				if (blockedName != null && allowed != null) {
					const yourRole = currentUserHighestRole == null ? null : guild.roles[currentUserHighestRole.id];
					next = {
						roleName: blockedName,
						yourRoleName: yourRole?.name ?? guild.roles[guild.id]?.name ?? '',
						allowedRoleIds: allowed,
					};
				}
			}
			const previous = cantWidenCache.current.get(section.key) ?? null;
			if (sameCantWiden(previous, next)) return previous;
			cantWidenCache.current.set(section.key, next);
			return next;
		};
		const problemIds: Array<string> = [];
		let quietProblemCount = 0;
		for (const section of draft) {
			const reasons = rowReasons(section);
			const serverRows = serverErrors.rows.get(section.key);
			for (const {id} of section.roles) {
				if (guild.roles[id] == null || reasons.has(id) || serverRows?.has(id)) {
					problemIds.push(sectionProblemId(section.key, `role-${id}`));
				}
			}
			if (section.roles.length === 0) {
				problemIds.push(sectionProblemId(section.key, 'empty'));
				if (section.id == null) quietProblemCount += 1;
			}
			if (getAccessProblem(section.restricted, section.requiredRoleIds)) {
				problemIds.push(sectionProblemId(section.key, 'access'));
				quietProblemCount += 1;
			}
			const savedRequired = section.id == null ? [] : (savedById.get(section.id)?.requiredRoleIds ?? []);
			if (
				getUnsavedDeletedRequiredRoleIds(guild, section.restricted, section.requiredRoleIds, savedRequired).length > 0
			) {
				problemIds.push(requiredDeletedProblemId(sectionProblemId(section.key, 'access')));
			}
			for (const key of serverErrors.chips.get(section.key)?.keys() ?? []) {
				problemIds.push(accessServerProblemId(sectionProblemId(section.key, 'access'), key));
			}
		}
		const problemCount = problemIds.length;
		const shownProblemCount = showProblems ? problemCount : problemCount - quietProblemCount;
		const showFirstProblem = () => {
			setShowProblems(true);
			const first = problemIds[0];
			if (first == null) return;
			const node = document.getElementById(first);
			if (node == null) return;
			const scroller = findScroller(rootRef.current);
			if (scroller != null) {
				const box = scroller.getBoundingClientRect();
				const target = node.getBoundingClientRect();
				scroller.scrollTo({
					top: scroller.scrollTop + target.top - box.top - (box.height - target.height) / 2,
					behavior: 'smooth',
				});
			}
			node.focus({preventScroll: true});
		};
		const resetDraft = () => {
			if (saving) return;
			setDraftState(initialDraft);
			setServerErrors(NO_SERVER_ERRORS);
			setStale(false);
			setDeleted(null);
			setShowProblems(false);
		};
		const handleSave = async () => {
			setSaving(true);
			setServerErrors(NO_SERVER_ERRORS);
			const submitted = draft;
			try {
				const saved = await GuildCommands.updateSelfAssignableRoleSections(guild.id, toSectionsPayload(submitted));
				Guilds.handleSelfAssignableRoleSectionsUpdate(guild.id, saved);
				ToastCommands.createToast({type: 'success', children: i18n._(SECTIONS_SAVED_DESCRIPTOR)});
				close();
			} catch (error) {
				const next = mapSaveError(error, submitted);
				focusProblemRef.current = next.general == null;
				setServerErrors(next);
			} finally {
				setSaving(false);
			}
		};
		useEffect(() => {
			if (!focusProblemRef.current || saving) return;
			focusProblemRef.current = false;
			showFirstProblem();
		});
		const mapSaveError = (error: unknown, submitted: ReadonlyArray<DraftSection>): ServerErrors => {
			const details = readApiError(error);
			if (details.status === 429 || details.code === APIErrorCodes.RATE_LIMITED) {
				return {...NO_SERVER_ERRORS, general: i18n._(SAVE_RATE_LIMITED_DESCRIPTOR)};
			}
			if (details.code === APIErrorCodes.MISSING_PERMISSIONS) {
				return {...NO_SERVER_ERRORS, general: i18n._(SAVE_MISSING_PERMISSIONS_DESCRIPTOR)};
			}
			if (details.code === APIErrorCodes.SELF_ASSIGNABLE_ROLES_UNAVAILABLE) {
				return {...NO_SERVER_ERRORS, general: i18n._(SAVE_UNAVAILABLE_DESCRIPTOR)};
			}
			if (details.code === APIErrorCodes.CONTENT_BLOCKED) {
				return {...NO_SERVER_ERRORS, general: i18n._(SAVE_CONTENT_BLOCKED_DESCRIPTOR)};
			}
			if (details.code !== APIErrorCodes.INVALID_FORM_BODY || details.errors.length === 0) {
				const failed = details.status == null || details.status >= 500;
				return {
					...NO_SERVER_ERRORS,
					general: failed ? i18n._(SAVE_FAILED_DESCRIPTOR) : extractErrorMessage(i18n, error),
				};
			}
			const rows = new Map<string, Map<string, string>>();
			const reasons = new Map<string, Map<string, SelfAssignableRoleRowReason>>();
			const chips = new Map<string, Map<number, string>>();
			const unmapped: Array<string> = [];
			for (const entry of details.errors) {
				const roleMatch = /^sections\.(\d+)\.roles\.(\d+)\.id$/.exec(entry.path);
				const chipMatch = /^sections\.(\d+)\.required_role_ids(?:\.(\d+))?$/.exec(entry.path);
				if (roleMatch) {
					const section = submitted[Number(roleMatch[1])];
					const roleId = section?.roles[Number(roleMatch[2])]?.id;
					if (section == null || roleId == null) {
						unmapped.push(entry.message);
						continue;
					}
					if (entry.code === ValidationErrorCodes.SELF_ASSIGNABLE_ROLE_ABOVE_EDITOR) {
						addToMap(reasons, section.key, roleId, {
							kind: 'NOT_MANAGEABLE',
							editorTopRoleId: currentUserHighestRole?.id ?? null,
						});
					}
					addToMap(
						rows,
						section.key,
						roleId,
						entry.code === ValidationErrorCodes.INVALID_ROLE_ID ? i18n._(ROLE_DELETED_DESCRIPTOR) : entry.message,
					);
					continue;
				}
				if (chipMatch) {
					const section = submitted[Number(chipMatch[1])];
					if (section == null) {
						unmapped.push(entry.message);
						continue;
					}
					const sectionChips = chips.get(section.key);
					const pathOnlyKey = -1 - [...(sectionChips?.keys() ?? [])].filter((key) => key < 0).length;
					addToMap(chips, section.key, chipMatch[2] == null ? pathOnlyKey : Number(chipMatch[2]), entry.message);
					continue;
				}
				unmapped.push(entry.message);
			}
			return {rows, reasons, chips, general: unmapped.length > 0 ? [...new Set(unmapped)].join(' ') : null};
		};
		const allowedRequired = (section: DraftSection): ReadonlyArray<string> | null =>
			cantWiden(section)?.allowedRoleIds ?? null;
		allowedRequiredRef.current = allowedRequired;
		const pickerSection = draft.find((section) => section.key === picker?.key) ?? null;
		const atMaxSections = draft.length >= MAX_SELF_ASSIGNABLE_ROLE_SECTIONS;
		const addSectionButton = (
			<Button
				variant={draft.length === 0 ? 'primary' : 'secondary'}
				small={draft.length > 0}
				leftIcon={
					<PlusIcon
						size={remFromPx(16)}
						weight="bold"
						data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.plus-icon"
					/>
				}
				disabled={saving || atMaxSections}
				onClick={() => setDraft((current) => [...current, createSection()])}
				data-flx="guild.self-assignable-roles.editor.add-section"
			>
				{i18n._(ADD_SECTION_DESCRIPTOR)}
			</Button>
		);
		const deletedRoleNames =
			deleted?.section.roles.flatMap(({id}) => {
				const role = guild.roles[id];
				return role == null ? [] : [role.name];
			}) ?? [];
		const deletedLine =
			deleted == null || !undoable ? null : (
				<div key="deleted" className={styles.deletedSection} data-flx="guild.self-assignable-roles.editor.deleted">
					<SettingNote
						tone="plain"
						action={
							<Button
								ref={undoRef}
								variant="secondary"
								small={true}
								disabled={atMaxSections}
								onClick={undoDelete}
								data-flx="guild.self-assignable-roles.editor.undo-delete"
							>
								{i18n._(UNDO_DESCRIPTOR)}
							</Button>
						}
						data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.setting-note"
					>
						{deletedRoleNames.length > 0
							? i18n._(SECTION_WITH_ROLES_DELETED_DESCRIPTOR, {
									roleList: new Intl.ListFormat(i18n.locale, {style: 'long', type: 'conjunction'}).format(
										deletedRoleNames,
									),
								})
							: i18n._(SECTION_DELETED_DESCRIPTOR)}
					</SettingNote>
				</div>
			);
		const cards: Array<React.ReactNode> = draft.map((section, index) => (
			<SelfAssignableRoleSectionCard
				key={section.key}
				guild={guild}
				section={section}
				savedSection={section.id == null ? null : (savedById.get(section.id) ?? null)}
				index={index}
				sectionCount={draft.length}
				rowReasons={rowReasons(section)}
				rowServerMessages={serverErrors.rows.get(section.key) ?? EMPTY_ROW_MESSAGES}
				chipServerMessages={serverErrors.chips.get(section.key) ?? EMPTY_CHIP_MESSAGES}
				cantWiden={cantWiden(section)}
				canManageRole={canManageRole}
				saving={saving}
				showProblems={showProblems}
				onUpdate={updateSection}
				onMove={moveSection}
				onDelete={deleteSection}
				onOpenPicker={openPicker}
				data-flx="guild.self-assignable-roles.editor.section-card"
			/>
		));
		if (deletedLine != null) cards.splice(Math.min(deleted?.index ?? 0, cards.length), 0, deletedLine);
		let summary: string | null = null;
		if (serverErrors.general != null) summary = serverErrors.general;
		else if (shownProblemCount > 0) summary = i18n._(PROBLEM_SUMMARY_DESCRIPTOR, {count: shownProblemCount});
		return (
			<section
				ref={rootRef}
				className={styles.editor}
				aria-labelledby={titleId}
				data-flx="guild.self-assignable-roles.editor"
			>
				<header className={styles.editorHeader} data-flx="guild.self-assignable-roles.editor.header">
					<Button
						variant="secondary"
						small={true}
						leftIcon={
							<ArrowLeftIcon
								size={remFromPx(16)}
								weight="bold"
								data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.arrow-left-icon"
							/>
						}
						onClick={requestClose}
						disabled={saving}
						data-flx="guild.self-assignable-roles.editor.back"
					>
						{i18n._(BACK_DESCRIPTOR)}
					</Button>
					<div className={styles.editorTitleBlock} data-flx="guild.self-assignable-roles.editor.title-block">
						<h2
							ref={headingRef}
							id={titleId}
							tabIndex={-1}
							className={styles.editorTitle}
							data-flx="guild.self-assignable-roles.editor.title"
						>
							{i18n._(EDIT_SECTIONS_DESCRIPTOR)}
						</h2>
						<p className={styles.editorMeta} data-flx="guild.self-assignable-roles.editor.description">
							{i18n._(REMOVE_ANY_TIME_DESCRIPTOR)}
						</p>
					</div>
				</header>
				{stale && isDirty && (
					<div className={styles.staleNotice} data-flx="guild.self-assignable-roles.editor.stale">
						<InfoAlert data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.info-alert">
							{i18n._(STALE_DESCRIPTOR)}
						</InfoAlert>
						<Button
							variant="secondary"
							small={true}
							onClick={resetDraft}
							data-flx="guild.self-assignable-roles.editor.reload"
						>
							{i18n._(RELOAD_DESCRIPTOR)}
						</Button>
					</div>
				)}
				<fieldset
					className={styles.editorFieldset}
					disabled={saving}
					data-flx="guild.self-assignable-roles.editor.fieldset"
				>
					{draft.length === 0 ? (
						<>
							{deletedLine}
							<div className={styles.editorEmpty} data-flx="guild.self-assignable-roles.editor.empty">
								{addSectionButton}
							</div>
						</>
					) : (
						<>
							{cards}
							<div className={styles.addSection} data-flx="guild.self-assignable-roles.editor.add-section-wrap">
								{addSectionButton}
								{atMaxSections && (
									<SettingNote
										tone="plain"
										data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.setting-note--2"
									>
										{i18n._(MAX_SECTIONS_DESCRIPTOR, {count: MAX_SELF_ASSIGNABLE_ROLE_SECTIONS})}
									</SettingNote>
								)}
							</div>
						</>
					)}
				</fieldset>
				<span
					className={styles.srOnly}
					role="status"
					aria-live="polite"
					data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.sr-only"
				>
					{serverErrors.general ?? moveAnnouncement}
				</span>
				{isDirty && (
					<div className={styles.saveBar} data-flx="guild.self-assignable-roles.editor.save-bar">
						<UnsavedChangesBannerContent
							tabData={{
								onReset: resetDraft,
								onSave: () => {
									if (problemCount === 0) {
										void handleSave();
										return;
									}
									focusProblemRef.current = true;
									setShowProblems(true);
									setProblemJump((count) => count + 1);
								},
								isSubmitting: saving,
								bannerText: summary ?? undefined,
							}}
							textClassName={styles.saveBarText}
							actionsClassName={styles.saveBarActions}
							dataFlx={{
								text: 'guild.self-assignable-roles.editor.save-bar.text',
								actions: 'guild.self-assignable-roles.editor.save-bar.actions',
								resetButton: 'guild.self-assignable-roles.editor.save-bar.reset',
								saveButton: 'guild.self-assignable-roles.editor.save-bar.save',
							}}
							data-flx="guild.self-assignable-roles.self-assignable-role-sections-editor.unsaved-changes-banner-content"
						/>
					</div>
				)}
				{isMobile && pickerSection != null && picker != null && (
					<SelfAssignableRolePickerSheet
						key={`${pickerSection.key}-${picker.mode}`}
						isOpen={true}
						guildId={guild.id}
						sectionReferences={sectionReferences(i18n, guild, draft)}
						mode={picker.mode}
						selectedRoleIds={
							picker.mode === 'section' ? pickerSection.roles.map((role) => role.id) : pickerSection.requiredRoleIds
						}
						sectionRoleIds={pickerSection.roles.map((role) => role.id)}
						otherSectionIndexByRoleId={
							picker.mode === 'section' ? otherSectionIndexes(draft, pickerSection.key) : new Map<string, number>()
						}
						savedRequiredByRoleId={savedRequiredByRoleId}
						targetRequiredRoleIds={pickerSection.restricted ? pickerSection.requiredRoleIds : []}
						allowedRequiredRoleIds={picker.mode === 'required' ? allowedRequired(pickerSection) : null}
						onToggle={(roleId, checked) =>
							picker.mode === 'section'
								? setRoleInSection(pickerSection.key, roleId, checked, picker.snapshot)
								: setRequiredRole(pickerSection.key, roleId, checked, picker.snapshot)
						}
						onMoveHere={(roleId) => moveRole(pickerSection.key, roleId, null)}
						onMoveBack={(roleId) => moveRoleBack(picker.origins, roleId)}
						onClose={() => setPicker(null)}
						data-flx="guild.self-assignable-roles.editor.picker-sheet"
					/>
				)}
			</section>
		);
	},
);
