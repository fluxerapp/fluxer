// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	getPermissionState,
	type PermissionState,
} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import styles from '@app/features/app/components/dialogs/shared/PermissionComponentsRedesign.module.css';
import PermissionLayout from '@app/features/permissions/state/PermissionLayout';
import type * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Switch as UISwitch} from '@app/features/ui/components/form/FormSwitch';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon, MinusIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {Fragment, useId, useRef} from 'react';

const DENY_DESCRIPTOR = msg({
	message: 'Deny',
	comment: 'Short label in the settings dialog permission components. Keep the tone plain and specific.',
});
const NEUTRAL_INHERIT_DESCRIPTOR = msg({
	message: 'Neutral (inherit)',
	comment: 'Short label in the settings dialog permission components.',
});
const ALLOW_DESCRIPTOR = msg({
	message: 'Allow',
	comment: 'Short label in the settings dialog permission components.',
});

const STATE_ORDER: ReadonlyArray<PermissionState> = ['DENY', 'NEUTRAL', 'ALLOW'];

const PermissionStateButtons: React.FC<{
	currentState?: PermissionState;
	onStateChange: (state: PermissionState) => void;
	disabled: boolean;
	showActiveState?: boolean;
	labels?: Readonly<Record<PermissionState, string>>;
	blockedStates?: ReadonlySet<PermissionState>;
	ariaLabelledBy?: string;
	ariaDescribedBy?: string;
}> = observer(
	({
		currentState,
		onStateChange,
		disabled,
		showActiveState = true,
		labels,
		blockedStates,
		ariaLabelledBy,
		ariaDescribedBy,
	}) => {
		const {i18n} = useLingui();
		const names: Record<PermissionState, string> = labels ?? {
			DENY: i18n._(DENY_DESCRIPTOR),
			NEUTRAL: i18n._(NEUTRAL_INHERIT_DESCRIPTOR),
			ALLOW: i18n._(ALLOW_DESCRIPTOR),
		};
		const activeState = showActiveState ? currentState : undefined;
		const tabStopState = activeState ?? 'NEUTRAL';
		const buttonRefs = useRef<Partial<Record<PermissionState, HTMLButtonElement | null>>>({});
		const handleKeyDown = (event: React.KeyboardEvent<HTMLButtonElement>, state: PermissionState) => {
			const rtl = getComputedStyle(event.currentTarget).direction === 'rtl';
			let delta = 0;
			if (event.key === 'ArrowRight' || event.key === 'ArrowDown') delta = 1;
			else if (event.key === 'ArrowLeft' || event.key === 'ArrowUp') delta = -1;
			else return;
			if (rtl && (event.key === 'ArrowLeft' || event.key === 'ArrowRight')) delta = -delta;
			event.preventDefault();
			const index = STATE_ORDER.indexOf(state);
			const next = STATE_ORDER[(index + delta + STATE_ORDER.length) % STATE_ORDER.length];
			buttonRefs.current[next]?.focus();
			if (!disabled && !blockedStates?.has(next)) onStateChange(next);
		};
		const icons: Record<PermissionState, React.ReactNode> = {
			DENY: (
				<XIcon
					weight="bold"
					size={remFromPx(16)}
					className={styles.stateIconDeny}
					data-flx="app.permission-components.permission-state-buttons.x-icon"
				/>
			),
			NEUTRAL: (
				<MinusIcon
					weight="bold"
					size={remFromPx(16)}
					data-flx="app.permission-components.permission-state-buttons.minus-icon"
				/>
			),
			ALLOW: (
				<CheckIcon
					weight="bold"
					size={remFromPx(16)}
					className={styles.stateIconAllow}
					data-flx="app.permission-components.permission-state-buttons.state-icon-allow"
				/>
			),
		};
		return (
			<div
				className={clsx(styles.stateButtonsContainer, labels != null && styles.stateButtonsLabelled)}
				data-flx="app.permission-components.permission-state-buttons.state-buttons-container"
				role="radiogroup"
				aria-labelledby={ariaLabelledBy}
				aria-describedby={ariaDescribedBy}
				aria-disabled={disabled || undefined}
			>
				{STATE_ORDER.map((state, index) => {
					const active = activeState === state;
					const unavailable = disabled || (blockedStates?.has(state) ?? false);
					return (
						<Fragment key={state}>
							{index > 0 && (
								<div
									className={styles.stateDivider}
									aria-hidden={true}
									data-flx="app.permission-components.permission-state-buttons.state-divider"
								/>
							)}
							<button
								ref={(node) => {
									buttonRefs.current[state] = node;
								}}
								type="button"
								role="radio"
								aria-checked={active}
								aria-label={labels == null ? names[state] : undefined}
								tabIndex={state === tabStopState ? 0 : -1}
								data-flx={`app.permission-components.permission-state-buttons.${state.toLowerCase()}.button`}
								className={clsx(
									styles.stateButton,
									labels != null && styles.stateButtonWithLabel,
									unavailable ? styles.stateButtonDisabled : styles.stateButtonEnabled,
									active && state === 'DENY' && styles.stateButtonDeny,
									active && state === 'NEUTRAL' && styles.stateButtonNeutral,
									active && state === 'ALLOW' && styles.stateButtonAllow,
									!active && styles.stateButtonInactive,
								)}
								onClick={() => !unavailable && onStateChange(state)}
								onKeyDown={(event) => handleKeyDown(event, state)}
								disabled={disabled}
								aria-disabled={unavailable || undefined}
							>
								{icons[state]}
								{labels != null && (
									<span
										className={styles.stateButtonLabel}
										data-flx="app.permission-components.permission-state-buttons.state-button-label"
									>
										{names[state]}
									</span>
								)}
							</button>
						</Fragment>
					);
				})}
			</div>
		);
	},
);
const PermissionOverwriteToggle: React.FC<{
	title: string;
	description?: string;
	permission: bigint;
	allow: bigint;
	deny: bigint;
	onChange: (state: PermissionState) => void;
	disabled: boolean;
	disabledReason?: string;
	warning?: string;
	extra?: React.ReactNode;
	stateLabels?: Readonly<Record<PermissionState, string>>;
	blockedStates?: ReadonlySet<PermissionState>;
}> = observer(
	({
		title,
		description,
		permission,
		allow,
		deny,
		onChange,
		disabled,
		disabledReason,
		warning,
		extra,
		stateLabels,
		blockedStates,
	}) => {
		const titleId = useId();
		const extraId = useId();
		const state = getPermissionState(permission, allow, deny);
		const buttons = (
			<PermissionStateButtons
				currentState={state}
				onStateChange={onChange}
				disabled={disabled}
				labels={stateLabels}
				blockedStates={blockedStates}
				ariaLabelledBy={titleId}
				ariaDescribedBy={extra != null ? extraId : undefined}
				data-flx="app.permission-components.permission-overwrite-toggle.permission-state-buttons"
			/>
		);
		const showDescription = PermissionLayout.isComfy;
		const tooltipText = (disabled && disabledReason) || warning;
		return (
			<div
				className={clsx(styles.overwriteToggle, PermissionLayout.isDense && styles.overwriteToggleDense)}
				data-flx="app.permission-components.permission-overwrite-toggle.overwrite-toggle"
			>
				<div
					className={styles.overwriteToggleContent}
					data-flx="app.permission-components.permission-overwrite-toggle.overwrite-toggle-content"
				>
					<div
						id={titleId}
						className={clsx(
							styles.overwriteToggleTitle,
							disabled ? styles.overwriteToggleTitleDisabled : styles.overwriteToggleTitleEnabled,
						)}
						data-flx="app.permission-components.permission-overwrite-toggle.overwrite-toggle-title"
					>
						{title}
					</div>
					{showDescription && description && (
						<p
							className={styles.overwriteToggleDescription}
							data-flx="app.permission-components.permission-overwrite-toggle.overwrite-toggle-description"
						>
							{description}
						</p>
					)}
					{extra != null && (
						<div
							id={extraId}
							className={styles.permissionExtra}
							data-flx="app.permission-components.permission-overwrite-toggle.permission-extra"
						>
							{extra}
						</div>
					)}
				</div>
				<div
					className={styles.overwriteToggleActions}
					data-flx="app.permission-components.permission-overwrite-toggle.overwrite-toggle-actions"
				>
					{tooltipText ? (
						<Tooltip text={tooltipText} data-flx="app.permission-components.permission-overwrite-toggle.tooltip">
							<div
								className={styles.tooltipTriggerInline}
								data-flx="app.permission-components.permission-overwrite-toggle.tooltip-trigger-inline"
							>
								{buttons}
							</div>
						</Tooltip>
					) : (
						buttons
					)}
				</div>
			</div>
		);
	},
);

function CategoryHeader({title, meta, className}: {title: string; meta?: React.ReactNode; className: string}) {
	return (
		<div className={styles.categoryHeader} data-flx="app.permission-components.category-header.category-header">
			<h3 className={className} data-flx="app.permission-components.category-header.h3">
				{title}
			</h3>
			{meta != null && (
				<span className={styles.categoryMeta} data-flx="app.permission-components.category-header.category-meta">
					{meta}
				</span>
			)}
		</div>
	);
}

export const PermissionOverwriteCategory: React.FC<{
	spec: PermissionUtils.PermissionSpec;
	allow: bigint;
	deny: bigint;
	onPermissionChange: (permission: bigint, state: PermissionState) => void;
	disabled: boolean;
	getPermissionDisabledReason?: (permission: bigint) => string | undefined;
	getPermissionWarning?: (permission: bigint) => string | undefined;
	getPermissionExtra?: (permission: bigint, state: PermissionState) => React.ReactNode;
	getBlockedStates?: (permission: bigint) => ReadonlySet<PermissionState> | undefined;
	isPermissionDisabled?: (permission: bigint) => boolean;
	stateLabels?: Readonly<Record<PermissionState, string>>;
	meta?: React.ReactNode;
	isFirst?: boolean;
}> = observer(
	({
		spec,
		allow,
		deny,
		onPermissionChange,
		disabled,
		getPermissionDisabledReason,
		getPermissionWarning,
		getPermissionExtra,
		getBlockedStates,
		isPermissionDisabled,
		stateLabels,
		meta,
		isFirst,
	}) => {
		return (
			<div
				className={styles.categoryContainer}
				data-flx="app.permission-components.permission-overwrite-category.category-container"
			>
				{!isFirst && (
					<div
						className={styles.categoryDivider}
						data-flx="app.permission-components.permission-overwrite-category.category-divider"
					/>
				)}
				<CategoryHeader
					title={spec.title}
					meta={meta}
					className={styles.categoryTitle}
					data-flx="app.permission-components.permission-overwrite-category.category-title"
				/>
				<div
					className={clsx(
						styles.categoryPermissions,
						PermissionLayout.isDense && styles.categoryPermissionsDense,
						PermissionLayout.isGrid && styles.categoryPermissionsGrid,
					)}
					data-flx="app.permission-components.permission-overwrite-category.category-permissions"
				>
					{spec.permissions.map((perm) => {
						const permDisabledReason = getPermissionDisabledReason?.(perm.flag);
						const permState = getPermissionState(perm.flag, allow, deny);
						return (
							<PermissionOverwriteToggle
								key={perm.flag.toString()}
								title={perm.title}
								description={perm.description}
								permission={perm.flag}
								allow={allow}
								deny={deny}
								onChange={(state) => onPermissionChange(perm.flag, state)}
								disabled={disabled || permDisabledReason !== undefined || (isPermissionDisabled?.(perm.flag) ?? false)}
								disabledReason={permDisabledReason}
								warning={getPermissionWarning?.(perm.flag)}
								extra={getPermissionExtra?.(perm.flag, permState)}
								stateLabels={stateLabels}
								blockedStates={getBlockedStates?.(perm.flag)}
								data-flx="app.permission-components.permission-overwrite-category.permission-overwrite-toggle.permission-change"
							/>
						);
					})}
				</div>
			</div>
		);
	},
);
const PermissionRoleToggle: React.FC<{
	title: string;
	description?: string;
	permission: bigint;
	rolePermissions: bigint;
	onToggle: (permission: bigint) => void;
	disabled: boolean;
	disabledReason?: string;
	warning?: string;
	extra?: React.ReactNode;
}> = observer(
	({title, description, permission, rolePermissions, onToggle, disabled, disabledReason, warning, extra}) => {
		const extraId = useId();
		const enabled = (rolePermissions & permission) === permission;
		const showDescription = PermissionLayout.isComfy;
		const switchEl = (
			<UISwitch
				label={title}
				description={showDescription ? description : undefined}
				value={enabled}
				onChange={() => onToggle(permission)}
				disabled={disabled}
				compact={PermissionLayout.isDense}
				ariaDescribedBy={extra != null ? extraId : undefined}
				data-flx="app.permission-components.permission-role-toggle.ui-switch.toggle"
			/>
		);
		const tooltipText = (disabled && disabledReason) || warning;
		return (
			<div
				className={clsx(styles.roleToggle, PermissionLayout.isDense && styles.roleToggleDense)}
				data-flx="app.permission-components.permission-role-toggle.role-toggle"
			>
				{tooltipText ? (
					<Tooltip text={tooltipText} data-flx="app.permission-components.permission-role-toggle.tooltip">
						<div
							className={styles.tooltipTriggerBlock}
							data-flx="app.permission-components.permission-role-toggle.tooltip-trigger-block"
						>
							{switchEl}
						</div>
					</Tooltip>
				) : (
					switchEl
				)}
				{extra != null && (
					<div
						id={extraId}
						className={styles.permissionExtra}
						data-flx="app.permission-components.permission-role-toggle.permission-extra"
					>
						{extra}
					</div>
				)}
			</div>
		);
	},
);
export const PermissionRoleCategory: React.FC<{
	spec: PermissionUtils.PermissionSpec;
	rolePermissions: bigint;
	onPermissionToggle: (permission: bigint) => void;
	disabled: boolean;
	isPermissionDisabled?: (permission: bigint) => boolean;
	getPermissionDisabledReason?: (permission: bigint) => string | undefined;
	getPermissionWarning?: (permission: bigint) => string | undefined;
	getPermissionExtra?: (permission: bigint, enabled: boolean) => React.ReactNode;
	meta?: React.ReactNode;
	isFirst?: boolean;
}> = observer(
	({
		spec,
		rolePermissions,
		onPermissionToggle,
		disabled,
		isPermissionDisabled,
		getPermissionDisabledReason,
		getPermissionWarning,
		getPermissionExtra,
		meta,
		isFirst,
	}) => {
		return (
			<div
				className={styles.roleCategoryContainer}
				data-flx="app.permission-components.permission-role-category.role-category-container"
			>
				{!isFirst && (
					<div
						className={styles.roleCategoryDivider}
						data-flx="app.permission-components.permission-role-category.role-category-divider"
					/>
				)}
				<CategoryHeader
					title={spec.title}
					meta={meta}
					className={styles.roleCategoryTitle}
					data-flx="app.permission-components.permission-role-category.role-category-title"
				/>
				<div
					className={clsx(
						styles.roleCategoryPermissions,
						PermissionLayout.isDense && styles.roleCategoryPermissionsDense,
						PermissionLayout.isGrid && styles.roleCategoryPermissionsGrid,
					)}
					data-flx="app.permission-components.permission-role-category.role-category-permissions"
				>
					{spec.permissions.map((perm) => {
						const permDisabledReason = getPermissionDisabledReason?.(perm.flag);
						const permEnabled = (rolePermissions & perm.flag) === perm.flag;
						return (
							<PermissionRoleToggle
								key={perm.flag.toString()}
								title={perm.title}
								description={perm.description}
								permission={perm.flag}
								rolePermissions={rolePermissions}
								onToggle={onPermissionToggle}
								disabled={disabled || permDisabledReason !== undefined || (isPermissionDisabled?.(perm.flag) ?? false)}
								disabledReason={permDisabledReason}
								warning={getPermissionWarning?.(perm.flag)}
								extra={getPermissionExtra?.(perm.flag, permEnabled)}
								data-flx="app.permission-components.permission-role-category.permission-role-toggle"
							/>
						);
					})}
				</div>
			</div>
		);
	},
);
