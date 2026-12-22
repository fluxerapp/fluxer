// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {Button} from '@app/features/ui/button/Button';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {msg} from '@lingui/core/macro';
import {Plural, Trans, useLingui} from '@lingui/react/macro';
import {MinusIcon, PlusIcon} from '@phosphor-icons/react';
import type React from 'react';
import {useState} from 'react';

const ALLOW_MULTIPLE_DESCRIPTOR = msg({
	message: 'Allow more than one role',
	comment:
		'Switch in a self-assignable role section. When on, members can pick more than one role from the section. When off, members can have one role from the section and picking another replaces it.',
});
const ONE_ROLE_BEHAVIOUR_DESCRIPTOR = msg({
	message: 'Members can have one role from this section. Picking another replaces it.',
	comment: 'Help text under the "Allow more than one role" switch when it is off.',
});
const ANY_NUMBER_BEHAVIOUR_DESCRIPTOR = msg({
	message: 'Members can pick as many roles from this section as they like.',
	comment: 'Help text under the "Allow more than one role" switch when it is on and there is no limit.',
});
const UP_TO_BEHAVIOUR_DESCRIPTOR = msg({
	message: 'Members can have up to {count} roles from this section. To pick another, they remove one first.',
	comment:
		'Help text under the "Allow more than one role" switch when a limit is set in Advanced. {count} is the limit and is at least 2.',
});
const SWITCHED_TO_ONE_DESCRIPTOR = msg({
	message: 'Members who already have several keep them. Their next pick replaces all of them.',
	comment: 'Note shown after turning off "Allow more than one role" on a saved self-assignable role section.',
});
const LIMIT_LABEL_DESCRIPTOR = msg({
	message: 'Limit how many they can pick',
	comment:
		'Switch in the Advanced settings of a self-assignable role section. When on, members can have up to a set number of roles from the section.',
});
const ADD_MORE_ROLES_DESCRIPTOR = msg({
	message: '{needed, plural, one {Add # more role to set a limit.} other {Add # more roles to set a limit.}}',
	comment:
		'Help text under the disabled "Limit how many they can pick" switch of a self-assignable role section with fewer than 3 roles. A limit needs at least 3 roles. {needed} is how many more roles the section needs, from 1 to 3.',
});
const FEWER_ROLES_DESCRIPTOR = msg({
	message: 'Fewer roles',
	comment: 'Accessible label of the minus button that lowers the role limit of a self-assignable role section.',
});
const MORE_ROLES_DESCRIPTOR = msg({
	message: 'More roles',
	comment: 'Accessible label of the plus button that raises the role limit of a self-assignable role section.',
});
const LIMIT_INPUT_DESCRIPTOR = msg({
	message: 'Most roles a member can pick from this section',
	comment: 'Accessible label of the number box that sets the role limit of a self-assignable role section.',
});
const STALE_LIMIT_DESCRIPTOR = msg({
	message: 'The limit is {count} and this section has {roleCount} roles. Members can pick all of them.',
	comment:
		'Note shown when the role limit of a self-assignable role section is not lower than its number of roles. {count} is the limit and {roleCount} the number of roles.',
});
const SET_LIMIT_DESCRIPTOR = msg({
	message: 'Set limit to {count}',
	comment: 'Button that lowers the role limit of a self-assignable role section to {count}.',
});
const LOWERED_LIMIT_DESCRIPTOR = msg({
	message: "Members who already have more keep them. They can't pick another until they're under the limit.",
	comment: 'Note shown after lowering the role limit of a saved self-assignable role section.',
});

const MIN_ROLES_FOR_LIMIT = 3;

export function hasRoleLimit(maxRoles: number | null): maxRoles is number {
	return maxRoles != null && maxRoles > 1;
}

interface SelfAssignableRoleMultipleFieldProps {
	readonly roleCount: number;
	readonly maxRoles: number | null;
	readonly savedMaxRoles: number | null | undefined;
	readonly disabled: boolean;
	readonly onToggle: (multiple: boolean) => void;
}

function RoleLimitStepper({
	value,
	min,
	max,
	disabled,
	onChange,
}: {
	readonly value: number;
	readonly min: number;
	readonly max: number;
	readonly disabled: boolean;
	readonly onChange: (value: number) => void;
}) {
	const {i18n} = useLingui();
	const [draft, setDraft] = useState<string | null>(null);
	const change = (next: number) => {
		const clamped = Math.min(max, Math.max(min, next));
		if (clamped !== value) onChange(clamped);
	};
	return (
		<span
			className={styles.stepper}
			role="group"
			aria-label={i18n._(LIMIT_INPUT_DESCRIPTOR)}
			data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.role-limit-stepper.stepper"
		>
			<Button
				square={true}
				compact={true}
				variant="ghost"
				icon={
					<MinusIcon
						weight="bold"
						data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.role-limit-stepper.minus-icon"
					/>
				}
				aria-label={i18n._(FEWER_ROLES_DESCRIPTOR)}
				disabled={disabled || value <= min}
				onClick={() => change(value - 1)}
				data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.role-limit-stepper.button.change"
			/>
			<input
				className={styles.stepperValue}
				type="text"
				inputMode="numeric"
				maxLength={String(max).length}
				aria-label={i18n._(LIMIT_INPUT_DESCRIPTOR)}
				value={draft ?? String(value)}
				onChange={(event) => {
					const digits = event.target.value.replace(/\D/g, '');
					setDraft(digits);
					if (digits !== '') {
						const parsed = Number.parseInt(digits, 10);
						if (parsed >= min && parsed <= max) onChange(parsed);
					}
				}}
				onBlur={() => {
					if (draft != null && draft !== '') change(Number.parseInt(draft, 10));
					setDraft(null);
				}}
				onKeyDown={(event) => {
					if (event.key !== 'ArrowUp' && event.key !== 'ArrowDown') return;
					event.preventDefault();
					setDraft(null);
					change(value + (event.key === 'ArrowUp' ? 1 : -1));
				}}
				data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.role-limit-stepper.stepper-value.set-draft.text"
			/>
			<Button
				square={true}
				compact={true}
				variant="ghost"
				icon={
					<PlusIcon
						weight="bold"
						data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.role-limit-stepper.plus-icon"
					/>
				}
				aria-label={i18n._(MORE_ROLES_DESCRIPTOR)}
				disabled={disabled || value >= max}
				onClick={() => change(value + 1)}
				data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.role-limit-stepper.button.change--2"
			/>
		</span>
	);
}

export const SelfAssignableRoleMultipleField: React.FC<SelfAssignableRoleMultipleFieldProps> = ({
	roleCount,
	maxRoles,
	savedMaxRoles,
	disabled,
	onToggle,
}) => {
	const {i18n} = useLingui();
	const multiple = maxRoles !== 1;
	let behaviour: string;
	if (!multiple) behaviour = i18n._(ONE_ROLE_BEHAVIOUR_DESCRIPTOR);
	else if (hasRoleLimit(maxRoles) && maxRoles < roleCount) {
		behaviour = i18n._(UP_TO_BEHAVIOUR_DESCRIPTOR, {count: maxRoles});
	} else behaviour = i18n._(ANY_NUMBER_BEHAVIOUR_DESCRIPTOR);
	const switchedToOne = savedMaxRoles !== undefined && savedMaxRoles !== 1 && maxRoles === 1;
	return (
		<div
			className={styles.switchField}
			data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.self-assignable-role-multiple-field.switch-field"
		>
			<Switch
				label={i18n._(ALLOW_MULTIPLE_DESCRIPTOR)}
				description={behaviour}
				value={multiple}
				disabled={disabled}
				onChange={onToggle}
				data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.self-assignable-role-multiple-field.switch.toggle"
			/>
			{switchedToOne && (
				<SettingNote
					tone="plain"
					data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.self-assignable-role-multiple-field.setting-note"
				>
					{i18n._(SWITCHED_TO_ONE_DESCRIPTOR)}
				</SettingNote>
			)}
		</div>
	);
};

interface SelfAssignableRoleLimitFieldProps {
	readonly roleCount: number;
	readonly maxRoles: number | null;
	readonly savedMaxRoles: number | null | undefined;
	readonly disabled: boolean;
	readonly onToggle: (limited: boolean) => void;
	readonly onChange: (maxRoles: number) => void;
}

export const SelfAssignableRoleLimitField: React.FC<SelfAssignableRoleLimitFieldProps> = ({
	roleCount,
	maxRoles,
	savedMaxRoles,
	disabled,
	onToggle,
	onChange,
}) => {
	const {i18n} = useLingui();
	const limited = hasRoleLimit(maxRoles);
	const tooFew = roleCount < MIN_ROLES_FOR_LIMIT;
	const highest = Math.max(2, roleCount - 1);
	const count = limited ? maxRoles : 2;
	const stale = limited && maxRoles >= roleCount;
	const saved = savedMaxRoles !== undefined;
	const lowered = limited && saved && savedMaxRoles !== 1 && (savedMaxRoles == null || maxRoles < savedMaxRoles);
	const blocked = tooFew && !limited;
	return (
		<div
			className={styles.switchField}
			data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.switch-field"
		>
			<Switch
				label={i18n._(LIMIT_LABEL_DESCRIPTOR)}
				description={blocked ? i18n._(ADD_MORE_ROLES_DESCRIPTOR, {needed: MIN_ROLES_FOR_LIMIT - roleCount}) : undefined}
				value={limited}
				disabled={disabled || blocked}
				onChange={onToggle}
				data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.switch.toggle"
			/>
			{limited && (
				<div
					className={styles.stepperRow}
					data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.stepper-row"
				>
					<Trans comment="Row under the Limit how many they can pick switch of a self-assignable role section. The number box with minus and plus buttons comes first, so it reads 3 roles. Keep the number box at the start of the row.">
						<RoleLimitStepper
							value={count}
							min={2}
							max={highest}
							disabled={disabled}
							onChange={onChange}
							data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.role-limit-stepper.change"
						/>
						<span data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.span">
							<Plural
								value={count}
								one="role"
								other="roles"
								data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.plural"
							/>
						</span>
					</Trans>
				</div>
			)}
			{stale && (
				<SettingNote
					tone="plain"
					action={
						roleCount - 1 >= 2 ? (
							<Button
								variant="secondary"
								small={true}
								onClick={() => onChange(roleCount - 1)}
								data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.button.change"
							>
								{i18n._(SET_LIMIT_DESCRIPTOR, {count: roleCount - 1})}
							</Button>
						) : undefined
					}
					data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.setting-note"
				>
					{i18n._(STALE_LIMIT_DESCRIPTOR, {roleCount, count: maxRoles})}
				</SettingNote>
			)}
			{lowered && (
				<SettingNote
					tone="plain"
					data-flx="guild.self-assignable-roles.self-assignable-role-limit-field.setting-note--2"
				>
					{i18n._(LOWERED_LIMIT_DESCRIPTOR)}
				</SettingNote>
			)}
		</div>
	);
};
