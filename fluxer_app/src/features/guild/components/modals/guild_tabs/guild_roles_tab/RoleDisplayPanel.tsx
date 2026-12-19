// SPDX-License-Identifier: AGPL-3.0-or-later

import {DEFAULT_ROLE_COLOR_HEX} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import {RoleIconFieldRedesign} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleIconFieldRedesign';
import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {RolePreviewMessage} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RolePreviewMessage';
import {SelfAssignableRoleNotices} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/SelfAssignableRoleNotices';
import type {RoleUpdate} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import {ColorPickerField} from '@app/features/ui/components/form/ColorPickerField';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {getNextTabIndex, getTabNavigationDirection} from '@app/features/ui/tabs/TabKeyboardNavigation';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useId, useRef} from 'react';

const PRESET_COLOR_DESCRIPTOR = msg({
	message: 'Color {hex}',
	comment: 'Accessible label of a preset role color swatch. {hex} is a color code such as #4641D9.',
});
const TYPE_A_COLOR_DESCRIPTOR = msg({
	message: 'Type a color (hex, rgb(), hsl(), or name) or use the picker.',
	comment:
		'Helper text under the role colour input with the accepted colour formats. The token names "hex", "rgb()", "hsl()" are CSS-standard and should not be translated.',
});

const DEFAULT_ROLE_COLOR = 0x99aab5;

const PRESET_COLORS: ReadonlyArray<number> = [
	0x6366f1, 0x3b82f6, 0x06b6d4, 0x10b981, 0x84cc16, 0xeab308, 0xf97316, 0xef4444, 0xec4899, 0xa855f7, 0x64748b,
];

function toHex(color: number): string {
	return `#${(color >>> 0).toString(16).padStart(6, '0').slice(-6)}`.toUpperCase();
}

function prefersDarkMark(color: number): boolean {
	const channel = (shift: number) => {
		const value = ((color >>> shift) & 0xff) / 255;
		return value <= 0.04045 ? value / 12.92 : ((value + 0.055) / 1.055) ** 2.4;
	};
	return 0.2126 * channel(16) + 0.7152 * channel(8) + 0.0722 * channel(0) > 0.4;
}

function RoleColorSwatches({
	value,
	disabled,
	labelledBy,
	onChange,
}: {
	readonly value: number;
	readonly disabled: boolean;
	readonly labelledBy: string;
	readonly onChange: (color: number) => void;
}) {
	const {i18n} = useLingui();
	const choices: ReadonlyArray<number> = [0, ...PRESET_COLORS];
	const refs = useRef<Array<HTMLButtonElement | null>>([]);
	const focusIndex = Math.max(0, choices.indexOf(value));
	const handleKeyDown = (event: React.KeyboardEvent<HTMLButtonElement>, index: number) => {
		let direction = getTabNavigationDirection(event.key, 'both');
		if (direction == null) return;
		if (
			getComputedStyle(event.currentTarget).direction === 'rtl' &&
			(event.key === 'ArrowLeft' || event.key === 'ArrowRight')
		) {
			direction = direction === 'next' ? 'previous' : 'next';
		}
		const next = getNextTabIndex(index, choices.length, direction);
		const color = next != null ? choices[next] : undefined;
		if (next == null || color === undefined) return;
		event.preventDefault();
		refs.current[next]?.focus();
		if (!disabled) onChange(color);
	};
	return (
		<div
			role="radiogroup"
			aria-labelledby={labelledBy}
			className={styles.swatches}
			data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.role-color-swatches.swatches"
		>
			{choices.map((color, index) => {
				const selected = value === color;
				return (
					<FocusRing
						key={color}
						offset={2}
						data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.role-color-swatches.focus-ring"
					>
						<button
							ref={(node) => {
								refs.current[index] = node;
							}}
							type="button"
							role="radio"
							aria-checked={selected}
							aria-label={
								color === 0 ? i18n._(M.ROLE_COLOR_DEFAULT) : i18n._(PRESET_COLOR_DESCRIPTOR, {hex: toHex(color)})
							}
							aria-disabled={disabled || undefined}
							tabIndex={index === focusIndex ? 0 : -1}
							className={styles.swatch}
							style={{
								background: color === 0 ? DEFAULT_ROLE_COLOR_HEX : toHex(color),
								color: color === 0 || prefersDarkMark(color) ? '#000000' : '#FFFFFF',
							}}
							onClick={() => {
								if (!disabled) onChange(color);
							}}
							onKeyDown={(event) => handleKeyDown(event, index)}
							data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.role-color-swatches.swatch.key-down.button"
						>
							{selected && (
								<CheckIcon
									weight="bold"
									aria-hidden={true}
									data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.role-color-swatches.check-icon"
								/>
							)}
						</button>
					</FocusRing>
				);
			})}
		</div>
	);
}

interface RoleDisplayPanelProps {
	readonly guild: Guild;
	readonly role: GuildRole;
	readonly roleWithUpdates: GuildRole;
	readonly editable: boolean;
	readonly nameFocusPending: boolean;
	readonly onNameFocused: () => void;
	readonly onRoleUpdate: (roleId: string, updates: Partial<RoleUpdate>) => void;
}

export const RoleDisplayPanel = observer(function RoleDisplayPanel({
	guild,
	role,
	roleWithUpdates,
	editable,
	nameFocusPending,
	onNameFocused,
	onRoleUpdate,
}: RoleDisplayPanelProps) {
	const {i18n} = useLingui();
	const colorLabelId = useId();
	const nameRef = useRef<HTMLInputElement>(null);
	const disabled = !editable;
	const nameError = roleWithUpdates.name.trim() === '' ? i18n._(M.ROLE_NAME_REQUIRED) : null;
	useEffect(() => {
		if (!nameFocusPending) return;
		nameRef.current?.focus();
		nameRef.current?.select();
		onNameFocused();
	}, [nameFocusPending, onNameFocused]);
	return (
		<div className={styles.panel} data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.panel">
			<SelfAssignableRoleNotices
				guild={guild}
				role={role}
				roleWithUpdates={roleWithUpdates}
				data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.self-assignable-role-notices"
			/>
			<div className={styles.displayRow} data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.display-row">
				<div className={styles.nameField} data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.name-field">
					<Input
						ref={nameRef}
						type="text"
						label={i18n._(M.ROLE_NAME)}
						value={roleWithUpdates.name}
						onChange={(event) => onRoleUpdate(role.id, {name: event.target.value})}
						disabled={disabled}
						className={styles.disabledInput}
						maxLength={100}
						error={nameError}
						data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.input.role-update.text"
					/>
				</div>
				<div className={styles.colorField} data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.color-field">
					<ColorPickerField
						label={i18n._(M.ROLE_COLOR)}
						description={i18n._(TYPE_A_COLOR_DESCRIPTOR)}
						value={roleWithUpdates.color}
						defaultValue={DEFAULT_ROLE_COLOR}
						isDefaultValue={roleWithUpdates.color === 0}
						onReset={() => onRoleUpdate(role.id, {color: 0})}
						onChange={(color) => onRoleUpdate(role.id, {color: color >>> 0})}
						disabled={disabled}
						data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.color-picker-field.role-update"
					/>
					<span
						id={colorLabelId}
						className={styles.srOnly}
						data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.sr-only"
					>
						{i18n._(M.ROLE_COLOR)}
					</span>
					<RoleColorSwatches
						value={roleWithUpdates.color}
						disabled={disabled}
						labelledBy={colorLabelId}
						onChange={(color) => onRoleUpdate(role.id, {color})}
						data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.role-color-swatches.role-update"
					/>
				</div>
			</div>
			<RoleIconFieldRedesign
				key={role.id}
				role={roleWithUpdates}
				disabled={disabled}
				showUsagePreview={false}
				onChange={(updates) => onRoleUpdate(role.id, updates)}
				data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.role-icon-field.role-update"
			/>
			<div className={styles.previewField} data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.preview-field">
				<p className={styles.fieldLabel} data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.field-label">
					{i18n._(M.SECTION_PREVIEW)}
				</p>
				<RolePreviewMessage
					role={roleWithUpdates}
					data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.role-preview-message"
				/>
			</div>
			<div
				className={styles.sectionSubtitle}
				data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.section-subtitle--2"
			>
				{i18n._(M.SECTION_MEMBER_LIST)}
			</div>
			<div
				className={styles.settingsGroup}
				data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.settings-group"
			>
				<Switch
					label={i18n._(M.HOIST_LABEL)}
					description={i18n._(M.HOIST_HINT)}
					value={roleWithUpdates.hoist}
					onChange={(hoist) => onRoleUpdate(role.id, {hoist})}
					disabled={disabled}
					data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.switch.role-update"
				/>
				<Switch
					label={i18n._(M.MENTIONABLE_LABEL)}
					description={i18n._(M.MENTIONABLE_HINT, {
						permission: PermissionUtils.formatPermissionLabel(i18n, Permissions.MENTION_EVERYONE),
					})}
					value={roleWithUpdates.mentionable}
					onChange={(mentionable) => onRoleUpdate(role.id, {mentionable})}
					disabled={disabled}
					data-flx="guild.guild-tabs.guild-roles-tab.role-display-panel.switch.role-update--2"
				/>
			</div>
		</div>
	);
});
