// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {usesUniqueUsernames, usesUsernameSignIn} from '@app/features/app/utils/AccountIdentityFeatures';
import type {NewAccountProfile} from '@app/features/auth/commands/AccountEntryCommands';
import FormField from '@app/features/auth/flow/AuthFormField';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {
	ENTER_A_USERNAME_DESCRIPTOR,
	MAX_USERNAME_LENGTH,
	ONLY_LETTERS_NUMBERS_AND_UNDERSCORES_DESCRIPTOR,
	USERNAME_AVAILABLE_DESCRIPTOR,
	USERNAME_MUST_BE_CHARACTERS_OR_LESS_DESCRIPTOR,
	USERNAME_PATTERN,
	USERNAME_TAKEN_DESCRIPTOR,
} from '@app/features/auth/flow/AuthRegisterFormCore';
import {AuthActions, AuthStep, type AuthStepDirection} from '@app/features/auth/flow/AuthStep';
import {NAME_LENGTH_DESCRIPTOR, NAME_NOT_ALLOWED_DESCRIPTOR} from '@app/features/auth/flow/InstantAccountForm';
import styles from '@app/features/auth/flow/identifier_first/AuthIdentifierFirstStep.module.css';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {
	DISPLAY_NAME_HINT_DESCRIPTOR,
	describeUsernameHint,
	PROFILE_STEP_HEADING_DESCRIPTOR,
	PROFILE_STEP_HINT_DESCRIPTOR,
} from '@app/features/auth/flow/SignUpProfileCopy';
import {getAuthErrorMessage} from '@app/features/auth/hooks/useAuthForm';
import {useUsernameAvailability} from '@app/features/auth/hooks/useUsernameAvailability';
import {
	BACK_DESCRIPTOR,
	DISPLAY_NAME_OPTIONAL_DESCRIPTOR,
	NEXT_DESCRIPTOR,
	USERNAME_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {failureCode, failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import {useUsernameSuggestions} from '@app/features/user/hooks/useUsernameSuggestions';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {makeAutoObservable} from 'mobx';
import {observer} from 'mobx-react-lite';
import {type ReactNode, useEffect, useId, useMemo, useRef, useState} from 'react';

interface ProfileErrors {
	readonly globalName: string | null;
	readonly username: string | null;
	readonly other: string | null;
}

const NO_PROFILE_ERRORS: ProfileErrors = {globalName: null, username: null, other: null};

export class IdentifierProfileDraft {
	globalName = '';
	username = '';
	usernameEdited = false;
	confirmed = false;
	errors: ProfileErrors = NO_PROFILE_ERRORS;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	get profile(): NewAccountProfile {
		return {globalName: this.globalName.trim(), username: this.username.trim()};
	}

	setGlobalName(value: string): void {
		this.globalName = value;
		this.errors = {...this.errors, globalName: null, other: null};
	}

	setUsername(value: string): void {
		this.username = value;
		this.usernameEdited = true;
		this.errors = {...this.errors, username: null, other: null};
	}

	suggestUsername(value: string): void {
		if (!this.usernameEdited) this.username = value;
	}

	setConfirmed(value: boolean): void {
		this.confirmed = value;
		if (value) this.errors = NO_PROFILE_ERRORS;
	}

	rejectWith(error: unknown, i18n: I18n): void {
		this.confirmed = false;
		this.errors = profileErrors(error, i18n);
	}
}

export function isProfileRejection(error: unknown): boolean {
	const faults = failureValidationErrors(error) ?? [];
	return (
		faults.some((fault) => fault.path === 'username' || fault.path === 'global_name') ||
		failureCode(error) === APIErrorCodes.CONTENT_BLOCKED
	);
}

function profileErrors(error: unknown, i18n: I18n): ProfileErrors {
	const faults = failureValidationErrors(error) ?? [];
	const nameFault = faults.find((fault) => fault.path === 'global_name');
	const usernameFault = faults.find((fault) => fault.path === 'username');
	if (nameFault === undefined && usernameFault === undefined) {
		if (failureCode(error) === APIErrorCodes.CONTENT_BLOCKED) {
			return {...NO_PROFILE_ERRORS, username: i18n._(NAME_NOT_ALLOWED_DESCRIPTOR)};
		}
		return {...NO_PROFILE_ERRORS, other: getAuthErrorMessage(error, i18n)};
	}
	let globalName: string | null = null;
	if (nameFault !== undefined) {
		const tooLong = nameFault.code === ValidationErrorCodes.GLOBAL_NAME_LENGTH_INVALID;
		globalName = i18n._(tooLong ? NAME_LENGTH_DESCRIPTOR : NAME_NOT_ALLOWED_DESCRIPTOR);
	}
	let username: string | null = null;
	if (usernameFault !== undefined) {
		username =
			usernameFault.code === ValidationErrorCodes.USERNAME_ALREADY_TAKEN
				? i18n._(USERNAME_TAKEN_DESCRIPTOR)
				: usernameFault.message || i18n._(NAME_NOT_ALLOWED_DESCRIPTOR);
	}
	return {globalName, username, other: null};
}

interface AuthIdentifierProfileStepProps {
	readonly draft: IdentifierProfileDraft;
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
	readonly chip: ReactNode;
	readonly progress: {readonly current: number; readonly total: number};
	readonly direction: AuthStepDirection;
	readonly onBack: () => void;
	readonly submitting: boolean;
	readonly rateLimitNotice: string | null;
	readonly status: ReactNode;
	readonly onContinue: () => void;
	readonly 'data-flx'?: string;
}

export const AuthIdentifierProfileStep = observer(function AuthIdentifierProfileStep({
	draft,
	runtimeSnapshot,
	chip,
	progress,
	direction,
	onBack,
	submitting,
	rateLimitNotice,
	status,
	onContinue,
	'data-flx': dataFlx = 'auth.flow.identifier-first.profile-step',
}: AuthIdentifierProfileStepProps) {
	const {i18n} = useLingui();
	const fieldId = useId();
	const usernameRef = useRef<HTMLInputElement | null>(null);
	const [usernameTouched, setUsernameTouched] = useState(false);
	const target = useMemo(() => instanceTargetFromSnapshot(runtimeSnapshot), [runtimeSnapshot]);
	const uniqueUsernames = usesUniqueUsernames(runtimeSnapshot.features);
	const usernameSignIn = usesUsernameSignIn(runtimeSnapshot.features);
	const globalName = draft.globalName.trim();
	const username = draft.username.trim();
	const usernameTooLong = username.length > MAX_USERNAME_LENGTH;
	const usernameFormatValid = !usernameTooLong && USERNAME_PATTERN.test(username);
	const {suggestions} = useUsernameSuggestions({
		globalName,
		username: draft.usernameEdited ? draft.username : '',
		target,
	});
	const firstSuggestion = suggestions[0];
	useEffect(() => {
		if (firstSuggestion !== undefined) draft.suggestUsername(firstSuggestion);
	}, [draft, firstSuggestion]);
	const availability = useUsernameAvailability(target, username, uniqueUsernames && usernameFormatValid);

	const formatError = (): string | null => {
		if (username.length === 0) return i18n._(ENTER_A_USERNAME_DESCRIPTOR);
		if (usernameTooLong) {
			return i18n._(USERNAME_MUST_BE_CHARACTERS_OR_LESS_DESCRIPTOR, {maxUsernameLength: MAX_USERNAME_LENGTH});
		}
		if (!usernameFormatValid) return i18n._(ONLY_LETTERS_NUMBERS_AND_UNDERSCORES_DESCRIPTOR);
		return null;
	};

	let usernameError: string | null = draft.errors.username;
	if (usernameError === null && usernameTouched) usernameError = formatError();
	if (usernameError === null && uniqueUsernames && availability === 'taken') {
		usernameError = i18n._(USERNAME_TAKEN_DESCRIPTOR);
	}

	let usernameHint: string;
	if (uniqueUsernames && availability === 'available') {
		usernameHint = i18n._(USERNAME_AVAILABLE_DESCRIPTOR);
	} else {
		usernameHint = describeUsernameHint(i18n, username, uniqueUsernames);
	}
	const settledAnnouncement =
		uniqueUsernames && availability === 'available' && usernameError === null
			? i18n._(USERNAME_AVAILABLE_DESCRIPTOR)
			: '';

	return (
		<AuthStep
			title={i18n._(PROFILE_STEP_HEADING_DESCRIPTOR)}
			subtitle={i18n._(PROFILE_STEP_HINT_DESCRIPTOR)}
			progress={progress}
			chip={chip}
			direction={direction}
			single
			data-flx={dataFlx}
		>
			<form
				onSubmit={(event) => {
					event.preventDefault();
					if (submitting) return;
					setUsernameTouched(true);
					const blocked =
						draft.errors.globalName !== null ||
						draft.errors.username !== null ||
						formatError() !== null ||
						(uniqueUsernames && availability === 'taken');
					if (blocked) {
						if (draft.errors.globalName === null) usernameRef.current?.focus();
						return;
					}
					if (rateLimitNotice !== null) return;
					draft.setConfirmed(true);
					onContinue();
				}}
				noValidate
				data-flx={`${dataFlx}.form`}
			>
				<div className={sharedStyles.fieldStack} data-flx={`${dataFlx}.global-name-group`}>
					<FormField
						id={`${fieldId}-global-name`}
						name="global_name"
						type="text"
						autoComplete="nickname"
						autoCapitalize="words"
						spellCheck={false}
						autoFocus
						data-step-focus="true"
						dir="auto"
						label={i18n._(DISPLAY_NAME_OPTIONAL_DESCRIPTOR)}
						value={draft.globalName}
						onChange={draft.setGlobalName}
						aria-describedby={draft.errors.globalName === null ? `${fieldId}-global-name-hint` : undefined}
						error={draft.errors.globalName ?? undefined}
						data-flx={`${dataFlx}.global-name`}
					/>
					{draft.errors.globalName === null ? (
						<p
							id={`${fieldId}-global-name-hint`}
							className={sharedStyles.fieldHint}
							dir="auto"
							data-flx={`${dataFlx}.global-name-hint`}
						>
							{i18n._(DISPLAY_NAME_HINT_DESCRIPTOR)}
						</p>
					) : null}
				</div>
				<div className={sharedStyles.fieldStack} data-flx={`${dataFlx}.username-group`}>
					<FormField
						id={`${fieldId}-username`}
						name="username"
						type="text"
						autoComplete={usernameSignIn ? 'username' : 'off'}
						autoCapitalize="none"
						autoCorrect="off"
						spellCheck={false}
						required
						label={i18n._(USERNAME_DESCRIPTOR)}
						value={draft.username}
						onChange={draft.setUsername}
						onBlur={() => {
							if (username.length > 0) setUsernameTouched(true);
						}}
						aria-describedby={usernameError === null ? `${fieldId}-username-help` : undefined}
						error={usernameError ?? undefined}
						inputRef={usernameRef}
						data-flx={`${dataFlx}.username`}
					/>
					{usernameError === null ? (
						<p
							id={`${fieldId}-username-help`}
							className={sharedStyles.fieldHint}
							dir="auto"
							data-flx={`${dataFlx}.username-help`}
						>
							{usernameHint}
						</p>
					) : null}
					<span className={sharedStyles.visuallyHidden} role="status" data-flx={`${dataFlx}.username-status`}>
						{settledAnnouncement}
					</span>
				</div>
				{draft.errors.other === null ? null : (
					<p className={clsx(styles.hint, styles.hintError)} role="alert" dir="auto" data-flx={`${dataFlx}.error`}>
						{draft.errors.other}
					</p>
				)}
				{status}
				<AuthActions
					primary={
						<Button
							type="submit"
							submitting={submitting}
							disabled={rateLimitNotice !== null}
							data-flx={`${dataFlx}.button.continue`}
						>
							{i18n._(NEXT_DESCRIPTOR)}
						</Button>
					}
					secondary={
						<QuietButton onClick={onBack} data-flx={`${dataFlx}.button.back`}>
							{i18n._(BACK_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx={`${dataFlx}.actions`}
				/>
			</form>
		</AuthStep>
	);
});
