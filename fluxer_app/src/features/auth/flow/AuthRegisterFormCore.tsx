// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import Accessibility from '@app/features/accessibility/state/Accessibility';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {usesUniqueUsernames} from '@app/features/app/utils/AccountIdentityFeatures';
import {EMAIL_FORMAT_DESCRIPTOR, ENTER_YOUR_EMAIL_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AGE_BLOCKED_BODY_DESCRIPTOR, AgeBlockedNotice} from '@app/features/auth/components/AgeBlockedNotice';
import FormField from '@app/features/auth/flow/AuthFormField';
import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import styles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {
	AccountChip,
	AuthActions,
	AuthStep,
	AuthStepDirection,
	type AuthStepIdentity,
} from '@app/features/auth/flow/AuthStep';
import {BIRTHDAY_STEP_DESCRIPTOR, BirthdayFields, birthdaySubtitle} from '@app/features/auth/flow/BirthdayFields';
import {
	CHECK_YOUR_DATE_OF_BIRTH_DESCRIPTOR,
	DateOfBirthField,
	ENTER_YOUR_DATE_OF_BIRTH_DESCRIPTOR,
} from '@app/features/auth/flow/DateOfBirthField';
import {DateOfBirthReadback} from '@app/features/auth/flow/DateOfBirthReadback';
import {
	asksDateOfBirthAtSignUp,
	isPlausibleDateOfBirthInput,
	readBackDateOfBirth,
} from '@app/features/auth/flow/DateOfBirthRules';
import {looksLikeEmail} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {
	describePasswordRejection,
	PASSWORD_RULES_ATTRIBUTE,
	PASSWORD_TOO_LONG_DESCRIPTOR,
	PASSWORD_TOO_SHORT_DESCRIPTOR,
	PasswordRules,
	passwordLength,
	passwordMeetsLengthRules,
} from '@app/features/auth/flow/PasswordRules';
import {pendingApprovalMessage} from '@app/features/auth/flow/PendingApprovalMessage';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {type RegisterFormFields, readRegistrationUrlCode} from '@app/features/auth/flow/RegisterFormFields';
import {
	getRegistrationLegalConsentConfig,
	RegistrationLegalNotice,
} from '@app/features/auth/flow/RegistrationLegalNotice';
import {
	DISPLAY_NAME_HINT_DESCRIPTOR,
	describeUsernameHint,
	PROFILE_STEP_HEADING_DESCRIPTOR,
	PROFILE_STEP_HINT_DESCRIPTOR,
} from '@app/features/auth/flow/SignUpProfileCopy';
import {type MissingField, shouldDisableSubmit} from '@app/features/auth/flow/SubmitTooltip';
import {useAuthForm} from '@app/features/auth/hooks/useAuthForm';
import {useUsernameAvailability} from '@app/features/auth/hooks/useUsernameAvailability';
import {isAgeBlocked} from '@app/features/auth/state/AccountEntryStorage';
import {
	type AuthRegisterFormDraft,
	EMPTY_AUTH_REGISTER_FORM_DRAFT,
	useAuthRegisterDraftContext,
} from '@app/features/auth/state/AuthRegisterDraftContext';
import {
	BACK_DESCRIPTOR,
	DISPLAY_NAME_OPTIONAL_DESCRIPTOR,
	EMAIL_DESCRIPTOR,
	NEXT_DESCRIPTOR,
	PASSWORD_DESCRIPTOR,
	PASSWORDS_DO_NOT_MATCH_DESCRIPTOR,
	USERNAME_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import {createRecoveryKitWithPasswordAndOpen} from '@app/features/user/commands/RecoveryKitCommands';
import {useUsernameSuggestions} from '@app/features/user/hooks/useUsernameSuggestions';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import type {ThemeType} from '@fluxer/constants/src/UserConstants';
import {PASSWORD_MAX_LENGTH, PASSWORD_MIN_LENGTH} from '@fluxer/schema/src/primitives/UserValidators';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {AnimatePresence, motion} from 'framer-motion';
import {observer} from 'mobx-react-lite';
import {useCallback, useEffect, useId, useMemo, useRef, useState} from 'react';

const CONFIRM_PASSWORD_DESCRIPTOR = msg({
	message: 'Confirm password',
	comment: 'Short label in the authentication auth register form core. Keep the tone plain and specific.',
});
const DATE_OF_BIRTH_DESCRIPTOR = msg({
	message: 'Date of birth',
	comment: 'Short label in the authentication auth register form core. Keep the tone plain and specific.',
});
const DATE_OF_BIRTH_WITHOUT_USERNAME_DESCRIPTOR = msg({
	message: 'Date of birth',
	comment: 'Short label in the authentication auth minimal register form core. Keep the tone plain and specific.',
});
export const USERNAME_MUST_BE_CHARACTERS_OR_LESS_DESCRIPTOR = msg({
	message: 'Username must be {maxUsernameLength} characters or fewer.',
	comment: 'Registration form validation error when the username exceeds the maximum length. Limit is interpolated.',
});
export const ONLY_LETTERS_NUMBERS_AND_UNDERSCORES_DESCRIPTOR = msg({
	message: 'Only letters, numbers, and underscores',
	comment: 'Short label in the authentication auth register form core. Keep the tone plain and specific.',
});
const USERNAME_OPTIONAL_DESCRIPTOR = msg({
	message: 'Username (optional)',
	comment: 'Short label in the authentication auth register form core. Keep the tone plain and specific.',
});
const LEAVE_BLANK_FOR_A_RANDOM_USERNAME_DESCRIPTOR = msg({
	message: 'Leave blank for a random username',
	comment: 'Short label in the authentication auth register form core. Keep the tone plain and specific.',
});
const USERNAME_SIGN_IN_HINT_DESCRIPTOR = msg({
	message: 'You sign in with this username. Pick one you will remember.',
	comment: 'Helper text under the required username field when the instance uses usernames to sign in.',
});
export const USERNAME_TAKEN_DESCRIPTOR = msg({
	message: 'This username is already taken.',
	comment: 'Registration form message when the chosen username belongs to someone else.',
});
export const USERNAME_AVAILABLE_DESCRIPTOR = msg({
	message: 'This username is available',
	comment: 'Registration form message when the chosen username is free to use.',
});
export const ENTER_A_USERNAME_DESCRIPTOR = msg({
	message: 'Enter a username.',
	comment: 'Error under the username field at sign-up when it was left empty.',
});
const ENTER_A_PASSWORD_DESCRIPTOR = msg({
	message: 'Enter a password.',
	comment: 'Error under the password field at sign-up when it was left empty.',
});
export const MAX_USERNAME_LENGTH = 32;
export const USERNAME_PATTERN = /^[a-zA-Z0-9_]+$/;

interface AuthRegisterFormCoreProps {
	fields?: RegisterFormFields;
	submitLabel: React.ReactNode;
	redirectPath: string;
	runtimeSnapshot: RuntimeConfigSnapshot;
	onRegister?: (response: AuthenticationCommands.TokenResponse) => Promise<void>;
	onAuthenticated?: () => void;
	inviteCode?: string;
	extraContent?: React.ReactNode;
	showLegalConsent?: boolean;
	theme?: ThemeType;
	offerRecoveryKit?: boolean;
	setupToken?: string;
	onSetupTokenRejected?: (message: string) => void;
	hideDisplayName?: boolean;
	formId?: string;
	renderSubmit?: (state: {
		disabled: boolean;
		submitting: boolean;
		missingFields: Array<MissingField>;
	}) => React.ReactNode;
	onPasswordRegistered?: (password: string) => void;
	stepped?: boolean;
	firstStepSecondaryAction?: React.ReactNode;
	identity?: AuthStepIdentity | null;
}

type RegisterStepKey = 'email' | 'profile' | 'birthday' | 'password';

const FIELD_STEP: Readonly<Record<string, RegisterStepKey>> = {
	email: 'email',
	global_name: 'profile',
	username: 'profile',
	date_of_birth: 'birthday',
	password: 'password',
	confirm_password: 'password',
};

const CREATE_AN_ACCOUNT_STEP_DESCRIPTOR = msg({
	message: 'Create an account',
	comment: 'Heading of the first sign-up step, where people type their email.',
});
const CREATE_AN_ACCOUNT_STEP_HINT_DESCRIPTOR = msg({
	message: "We'll email you to confirm it.",
	comment: 'Text under the heading of the first sign-up step, where people type their email.',
});
const CREATE_A_PASSWORD_STEP_DESCRIPTOR = msg({
	message: 'Create a password',
	comment: 'Heading of the sign-up step where people pick a password.',
});
const CREATE_A_PASSWORD_STEP_HINT_DESCRIPTOR = msg({
	message: "You'll use it to sign in to {productName}.",
	comment:
		'Text under the heading of the sign-up step where a new person picks a password. productName is the app name.',
});
const STEP_TITLES: Readonly<Record<RegisterStepKey, MessageDescriptor>> = {
	email: CREATE_AN_ACCOUNT_STEP_DESCRIPTOR,
	profile: PROFILE_STEP_HEADING_DESCRIPTOR,
	birthday: BIRTHDAY_STEP_DESCRIPTOR,
	password: CREATE_A_PASSWORD_STEP_DESCRIPTOR,
};

export const AuthRegisterFormCore = observer(function AuthRegisterFormCore({
	fields = {},
	submitLabel,
	redirectPath,
	runtimeSnapshot,
	onRegister,
	onAuthenticated,
	inviteCode,
	extraContent,
	showLegalConsent = true,
	theme,
	offerRecoveryKit = false,
	setupToken,
	onSetupTokenRejected,
	hideDisplayName = false,
	formId,
	renderSubmit,
	onPasswordRegistered,
	stepped = false,
	firstStepSecondaryAction = null,
	identity = null,
}: AuthRegisterFormCoreProps) {
	const {i18n} = useLingui();
	const {
		showEmail = false,
		showPassword = false,
		showPasswordConfirmation = false,
		showUsername = true,
		showUsernameValidation = false,
		requireUsername: requireUsernameField = false,
	} = fields;
	const requireUsername = requireUsernameField || (stepped && showUsername);
	const flx = showUsername ? 'auth.flow.auth-register-form-core' : 'auth.flow.auth-minimal-register-form-core';
	let firstFieldName: string;
	if (showEmail) {
		firstFieldName = 'email';
	} else if (requireUsername || hideDisplayName) {
		firstFieldName = 'username';
	} else {
		firstFieldName = 'global_name';
	}
	const location = useLocation();
	const draftKey = `register:${location.pathname}${location.search}`;
	const registrationUrlCode = useMemo(
		() => readRegistrationUrlCode(new URLSearchParams(location.search)),
		[location.search],
	);
	const registrationTarget = useMemo(() => instanceTargetFromSnapshot(runtimeSnapshot), [runtimeSnapshot]);
	const isPublicRegistrationClosed = runtimeSnapshot.registration.mode === 'closed' && !registrationUrlCode;
	const [ageBlocked] = useState(() => isAgeBlocked());
	const collectDateOfBirth = asksDateOfBirthAtSignUp(runtimeSnapshot);
	const {getRegisterFormDraft, setRegisterFormDraft, clearRegisterFormDraft} = useAuthRegisterDraftContext();
	const emailId = useId();
	const globalNameId = useId();
	const usernameId = useId();
	const usernameHelperId = useId();
	const passwordId = useId();
	const confirmPasswordId = useId();
	const passwordRulesId = useId();
	const generatedFormId = useId();
	const formElementId = formId ?? `register-${generatedFormId.replace(/:/g, '')}`;
	const initialDraft = useMemo<AuthRegisterFormDraft>(() => {
		const persistedDraft = getRegisterFormDraft(draftKey);
		if (!persistedDraft) {
			return EMPTY_AUTH_REGISTER_FORM_DRAFT;
		}
		return {
			...persistedDraft,
			formValues: {...persistedDraft.formValues},
		};
	}, [draftKey, getRegisterFormDraft]);
	const draftRef = useRef<AuthRegisterFormDraft>({
		...initialDraft,
		formValues: {...initialDraft.formValues},
	});
	const [selectedMonth, setSelectedMonthState] = useState(initialDraft.selectedMonth);
	const [selectedDay, setSelectedDayState] = useState(initialDraft.selectedDay);
	const [selectedYear, setSelectedYearState] = useState(initialDraft.selectedYear);
	const [pendingApprovalUserId, setPendingApprovalUserId] = useState<string | null>(null);
	const [dateOfBirthConfirmed, setDateOfBirthConfirmed] = useState(false);
	const [stepIndex, setStepIndex] = useState(0);
	const [stepDirection, setStepDirection] = useState<AuthStepDirection>(AuthStepDirection.FORWARD);
	const [showDateOfBirthReadback, setShowDateOfBirthReadback] = useState(false);
	const setDateOfBirthChanged = useCallback(() => {
		setDateOfBirthConfirmed(false);
		setShowDateOfBirthReadback(false);
	}, []);
	const legalConsentConfig = getRegistrationLegalConsentConfig(runtimeSnapshot, showLegalConsent);
	const initialValues: Record<string, string> = {
		global_name: initialDraft.formValues.global_name ?? '',
	};
	if (showUsername) initialValues.username = initialDraft.formValues.username ?? '';
	if (showEmail) initialValues.email = initialDraft.formValues.email ?? '';
	if (showPassword) initialValues.password = initialDraft.formValues.password ?? '';
	if (showPassword && showPasswordConfirmation) {
		initialValues.confirm_password = initialDraft.formValues.confirm_password ?? '';
	}
	const persistDraft = useCallback(
		(partialDraft: Partial<AuthRegisterFormDraft>) => {
			const currentDraft = draftRef.current;
			const nextDraft: AuthRegisterFormDraft = {
				...currentDraft,
				...partialDraft,
				formValues: partialDraft.formValues ? {...partialDraft.formValues} : currentDraft.formValues,
			};
			draftRef.current = nextDraft;
			setRegisterFormDraft(draftKey, nextDraft);
		},
		[draftKey, setRegisterFormDraft],
	);
	const handleMonthChange = useCallback(
		(month: string) => {
			setDateOfBirthChanged();
			setSelectedMonthState(month);
			persistDraft({selectedMonth: month});
		},
		[persistDraft, setDateOfBirthChanged],
	);
	const handleDayChange = useCallback(
		(day: string) => {
			setDateOfBirthChanged();
			setSelectedDayState(day);
			persistDraft({selectedDay: day});
		},
		[persistDraft, setDateOfBirthChanged],
	);
	const handleYearChange = useCallback(
		(year: string) => {
			setDateOfBirthChanged();
			setSelectedYearState(year);
			persistDraft({selectedYear: year});
		},
		[persistDraft, setDateOfBirthChanged],
	);
	const handleRegisterSubmit = async (values: Record<string, string>) => {
		if (showPasswordConfirmation && showPassword && values.password !== values.confirm_password) {
			form.setError('confirm_password', i18n._(PASSWORDS_DO_NOT_MATCH_DESCRIPTOR));
			return false;
		}
		if (isPublicRegistrationClosed || isAgeBlocked()) {
			return false;
		}
		setPendingApprovalUserId(null);
		const dateOfBirth =
			collectDateOfBirth && selectedYear && selectedMonth && selectedDay
				? `${selectedYear}-${selectedMonth.padStart(2, '0')}-${selectedDay.padStart(2, '0')}`
				: undefined;
		let response: Awaited<ReturnType<typeof AuthenticationCommands.register>>;
		try {
			response = await AuthenticationCommands.register(
				{
					global_name: values.global_name || undefined,
					username: (requireUsername ? values.username.trim() : values.username) || undefined,
					email: showEmail ? values.email : undefined,
					password: showPassword ? values.password : undefined,
					date_of_birth: dateOfBirth,
					consent: true,
					invite_code: inviteCode,
					registration_url_code: registrationUrlCode,
					theme,
					setup_token: setupToken || undefined,
				},
				registrationTarget,
			);
		} catch (error) {
			const violations = failureValidationErrors(error) ?? [];
			const setupTokenViolation = violations.find((violation) => violation.path === 'setup_token');
			if (!setupTokenViolation) {
				const passwordRejection = violations.length === 1 ? describePasswordRejection(error, i18n) : null;
				if (passwordRejection === null) throw error;
				form.setError('password', passwordRejection);
				document.getElementById(passwordId)?.focus();
				return false;
			}
			if (onSetupTokenRejected) {
				onSetupTokenRejected(setupTokenViolation.message);
			} else {
				form.setError(firstFieldName, setupTokenViolation.message);
			}
			return false;
		}
		if (AuthenticationCommands.isRegistrationPendingApprovalResponse(response)) {
			clearRegisterFormDraft(draftKey);
			setPendingApprovalUserId(response.user_id);
			return false;
		}
		if (onRegister) {
			await onRegister(response);
		} else {
			const userData = AuthenticationCommands.authResponseUserToUserData(response.user);
			await AuthenticationCommands.completeLogin({
				token: response.token,
				userId: response.user_id,
				...(userData ? {userData} : {}),
				runtimeSnapshot,
			});
		}
		if (showPassword && values.password) {
			onPasswordRegistered?.(values.password);
		}
		if (offerRecoveryKit && showPassword && values.password) {
			void createRecoveryKitWithPasswordAndOpen({
				userId: response.user_id,
				password: values.password,
				username: response.user?.username,
				discriminator: response.user?.discriminator,
			});
		}
		onAuthenticated?.();
		clearRegisterFormDraft(draftKey);
		if (!onRegister && response.entry) {
			RouterUtils.replaceWith(Routes.guildChannel(response.entry.guild_id));
			return false;
		}
		return undefined;
	};
	const {
		form,
		isLoading,
		fieldErrors,
		error: formError,
	} = useAuthForm({
		initialValues,
		onSubmit: handleRegisterSubmit,
		redirectPath,
		rateLimitAsFormError: true,
	});
	const setDraftedFormValue = useCallback(
		(fieldName: string, value: string) => {
			form.setValue(fieldName, value);
			const nextFormValues = {
				...draftRef.current.formValues,
				[fieldName]: value,
			};
			persistDraft({formValues: nextFormValues});
		},
		[form, persistDraft],
	);
	const {suggestions} = useUsernameSuggestions({
		globalName: form.getValue('global_name'),
		username: form.getValue('username'),
		target: registrationTarget,
		enabled: showUsername,
	});
	const missingFields = useMemo(() => {
		const missing: Array<MissingField> = [];
		if (showEmail && !form.getValue('email')) {
			missing.push({key: 'email', label: i18n._(EMAIL_DESCRIPTOR)});
		}
		if (requireUsername && !form.getValue('username')?.trim()) {
			missing.push({key: 'username', label: i18n._(USERNAME_DESCRIPTOR)});
		}
		if (showPassword && !form.getValue('password')) {
			missing.push({key: 'password', label: i18n._(PASSWORD_DESCRIPTOR)});
		}
		if (showPassword && showPasswordConfirmation && !form.getValue('confirm_password')) {
			missing.push({key: 'confirm_password', label: i18n._(CONFIRM_PASSWORD_DESCRIPTOR)});
		}
		if (collectDateOfBirth && (!selectedMonth || !selectedDay || !selectedYear)) {
			missing.push({
				key: 'date_of_birth',
				label: i18n._(showUsername ? DATE_OF_BIRTH_DESCRIPTOR : DATE_OF_BIRTH_WITHOUT_USERNAME_DESCRIPTOR),
			});
		}
		return missing;
	}, [
		form,
		selectedMonth,
		selectedDay,
		selectedYear,
		showEmail,
		requireUsername,
		showPassword,
		showPasswordConfirmation,
		showUsername,
		collectDateOfBirth,
		i18n.locale,
	]);
	type HelperTextState =
		| {type: 'error'; message: string}
		| {type: 'hint'; message: string}
		| {type: 'suggestion'; username: string}
		| null;
	const usernameValue = form.getValue('username');
	const trimmedUsername = usernameValue?.trim() || '';
	const usernameFormatValid = trimmedUsername.length <= MAX_USERNAME_LENGTH && USERNAME_PATTERN.test(trimmedUsername);
	const uniqueUsernames = usesUniqueUsernames(runtimeSnapshot.features);
	const usernameAvailability = useUsernameAvailability(
		registrationTarget,
		trimmedUsername,
		showUsername && uniqueUsernames && trimmedUsername.length > 0 && usernameFormatValid,
	);
	const helperTextState = useMemo<HelperTextState>(() => {
		if ((showUsernameValidation || requireUsername) && trimmedUsername.length > 0) {
			if (trimmedUsername.length > MAX_USERNAME_LENGTH) {
				return {
					type: 'error',
					message: i18n._(USERNAME_MUST_BE_CHARACTERS_OR_LESS_DESCRIPTOR, {maxUsernameLength: MAX_USERNAME_LENGTH}),
				};
			}
			if (!USERNAME_PATTERN.test(trimmedUsername)) {
				return {type: 'error', message: i18n._(ONLY_LETTERS_NUMBERS_AND_UNDERSCORES_DESCRIPTOR)};
			}
		}
		if (uniqueUsernames && usernameAvailability === 'taken') {
			return {type: 'error', message: i18n._(USERNAME_TAKEN_DESCRIPTOR)};
		}
		if (uniqueUsernames && usernameAvailability === 'available') {
			return {type: 'hint', message: i18n._(USERNAME_AVAILABLE_DESCRIPTOR)};
		}
		if (trimmedUsername.length === 0 && suggestions.length === 1) {
			return {type: 'suggestion', username: suggestions[0]};
		}
		if (requireUsername && !showEmail) {
			return {type: 'hint', message: i18n._(USERNAME_SIGN_IN_HINT_DESCRIPTOR)};
		}
		if (stepped) {
			return {type: 'hint', message: describeUsernameHint(i18n, trimmedUsername, uniqueUsernames)};
		}
		return null;
	}, [
		stepped,
		trimmedUsername,
		suggestions,
		showUsernameValidation,
		requireUsername,
		showEmail,
		uniqueUsernames,
		usernameAvailability,
		i18n.locale,
	]);
	const blockingSubmitDisabled =
		isLoading ||
		form.isSubmitting ||
		ageBlocked ||
		(requireUsername && !usernameFormatValid) ||
		(uniqueUsernames && usernameAvailability === 'taken') ||
		(collectDateOfBirth &&
			Boolean(selectedYear && selectedMonth && selectedDay) &&
			!isPlausibleDateOfBirthInput(selectedYear, selectedMonth, selectedDay)) ||
		shouldDisableSubmit(missingFields);
	const fieldElementIds: Record<string, string> = {
		email: emailId,
		username: usernameId,
		password: passwordId,
		confirm_password: confirmPasswordId,
	};
	const fieldProblem = (): {readonly key: string; readonly message: string} | null => {
		const email = showEmail ? (form.getValue('email') ?? '').trim() : '';
		if (showEmail && email.length === 0) return {key: 'email', message: i18n._(ENTER_YOUR_EMAIL_DESCRIPTOR)};
		if (showEmail && !looksLikeEmail(email)) return {key: 'email', message: i18n._(EMAIL_FORMAT_DESCRIPTOR)};
		if (requireUsername && trimmedUsername.length === 0) {
			return {key: 'username', message: i18n._(ENTER_A_USERNAME_DESCRIPTOR)};
		}
		if (showUsername && trimmedUsername.length > 0 && !usernameFormatValid) {
			return {
				key: 'username',
				message:
					trimmedUsername.length > MAX_USERNAME_LENGTH
						? i18n._(USERNAME_MUST_BE_CHARACTERS_OR_LESS_DESCRIPTOR, {maxUsernameLength: MAX_USERNAME_LENGTH})
						: i18n._(ONLY_LETTERS_NUMBERS_AND_UNDERSCORES_DESCRIPTOR),
			};
		}
		if (showUsername && uniqueUsernames && usernameAvailability === 'taken') {
			return {key: 'username', message: i18n._(USERNAME_TAKEN_DESCRIPTOR)};
		}
		const password = showPassword ? (form.getValue('password') ?? '') : '';
		if (showPassword && password.length === 0) return {key: 'password', message: i18n._(ENTER_A_PASSWORD_DESCRIPTOR)};
		if (showPassword && !passwordMeetsLengthRules(password)) {
			return {
				key: 'password',
				message:
					passwordLength(password) < PASSWORD_MIN_LENGTH
						? i18n._(PASSWORD_TOO_SHORT_DESCRIPTOR, {count: PASSWORD_MIN_LENGTH})
						: i18n._(PASSWORD_TOO_LONG_DESCRIPTOR, {count: PASSWORD_MAX_LENGTH}),
			};
		}
		if (showPassword && showPasswordConfirmation && password !== form.getValue('confirm_password')) {
			return {key: 'confirm_password', message: i18n._(PASSWORDS_DO_NOT_MATCH_DESCRIPTOR)};
		}
		if (collectDateOfBirth && (!selectedYear || !selectedMonth || !selectedDay)) {
			return {key: 'date_of_birth', message: i18n._(ENTER_YOUR_DATE_OF_BIRTH_DESCRIPTOR)};
		}
		if (collectDateOfBirth && !isPlausibleDateOfBirthInput(selectedYear, selectedMonth, selectedDay)) {
			return {key: 'date_of_birth', message: i18n._(CHECK_YOUR_DATE_OF_BIRTH_DESCRIPTOR)};
		}
		return null;
	};
	const [dateOfBirthError, setDateOfBirthError] = useState<string | null>(null);
	const registerSteps: Array<RegisterStepKey> = [];
	if (showEmail) registerSteps.push('email');
	if (showUsername || !hideDisplayName) registerSteps.push('profile');
	if (collectDateOfBirth) registerSteps.push('birthday');
	if (showPassword) registerSteps.push('password');
	const activeStepIndex = Math.min(stepIndex, Math.max(registerSteps.length - 1, 0));
	const activeStep: RegisterStepKey | null = stepped ? (registerSteps[activeStepIndex] ?? null) : null;
	const isLastStep = !stepped || activeStepIndex >= registerSteps.length - 1;
	const inStep = (key: string) => activeStep === null || FIELD_STEP[key] === activeStep;
	const serverFaultStep = stepped
		? registerSteps.findIndex((key) =>
				Object.keys(FIELD_STEP).some((field) => FIELD_STEP[field] === key && fieldErrors?.get(field)),
			)
		: -1;
	useEffect(() => {
		if (serverFaultStep >= 0) setStepIndex(serverFaultStep);
	}, [serverFaultStep]);
	const dateOfBirthReadback = collectDateOfBirth
		? readBackDateOfBirth(selectedYear, selectedMonth, selectedDay, getFormattingLocale())
		: null;
	const focusFirstDateOfBirthField = () => {
		document
			.querySelector<HTMLElement>(
				`#${CSS.escape(formElementId)} fieldset[data-flx$="date-of-birth-field.fieldset"] input`,
			)
			?.focus();
	};
	const showProblem = (problem: {readonly key: string; readonly message: string}) => {
		if (problem.key === 'date_of_birth') {
			setDateOfBirthError(problem.message);
			window.requestAnimationFrame(focusFirstDateOfBirthField);
			return;
		}
		form.setError(problem.key, problem.message);
		const elementId = fieldElementIds[problem.key];
		if (elementId !== undefined) window.requestAnimationFrame(() => document.getElementById(elementId)?.focus());
	};
	const goToStep = (index: number) => {
		setStepDirection(index < activeStepIndex ? AuthStepDirection.BACK : AuthStepDirection.FORWARD);
		setStepIndex(index);
	};
	const handleFormSubmit = (event: Parameters<typeof form.handleSubmit>[0]) => {
		if (renderSubmit !== undefined) {
			void form.handleSubmit(event);
			return;
		}
		event?.preventDefault();
		if (isLoading || form.isSubmitting || ageBlocked) return;
		const problem = fieldProblem();
		if (stepped && problem !== null) {
			const problemStep = registerSteps.indexOf(FIELD_STEP[problem.key] ?? 'email');
			if (problemStep <= activeStepIndex || isLastStep) {
				if (problemStep !== activeStepIndex) goToStep(problemStep);
				showProblem(problem);
				return;
			}
		}
		if (stepped && !isLastStep) {
			goToStep(activeStepIndex + 1);
			return;
		}
		if (problem === null) {
			setDateOfBirthError(null);
			if (dateOfBirthReadback !== null && !dateOfBirthConfirmed && !stepped) {
				if (showDateOfBirthReadback) {
					document
						.querySelector<HTMLElement>(`#${CSS.escape(formElementId)} [data-flx="${flx}.date-of-birth-readback.text"]`)
						?.focus();
				}
				setShowDateOfBirthReadback(true);
				return;
			}
			void form.handleSubmit(event);
			return;
		}
		if (problem.key === 'date_of_birth') {
			setDateOfBirthError(problem.message);
			focusFirstDateOfBirthField();
			return;
		}
		form.setError(problem.key, problem.message);
		const elementId = fieldElementIds[problem.key];
		if (elementId !== undefined) document.getElementById(elementId)?.focus();
	};
	if (isPublicRegistrationClosed) {
		return (
			<div className={styles.form} data-flx={`${flx}.closed`}>
				<div className={styles.registrationNotice} role="alert" data-flx={`${flx}.closed-notice`}>
					{runtimeSnapshot.registration.admin_registration_urls_enabled ? (
						<Trans>Registration is currently closed. Use an invite link from an admin to create an account.</Trans>
					) : (
						<Trans>Registration is currently closed.</Trans>
					)}
				</div>
			</div>
		);
	}
	if (pendingApprovalUserId) {
		return (
			<div className={styles.form} data-flx={`${flx}.pending-approval`}>
				<div className={styles.registrationNotice} role="status" data-flx={`${flx}.pending-approval-notice`}>
					{pendingApprovalMessage(i18n, runtimeSnapshot)}
				</div>
			</div>
		);
	}
	if (ageBlocked && stepped) {
		return <AgeBlockedNotice onSignIn={() => RouterUtils.transitionTo(Routes.LOGIN)} data-flx={`${flx}.age-blocked`} />;
	}
	const reducedMotion = Accessibility.useReducedMotion;
	const helperMotionProps = {
		initial: reducedMotion ? {opacity: 1, y: 0} : {opacity: 0, y: -5},
		animate: {opacity: 1, y: 0},
		exit: reducedMotion ? {opacity: 1, y: 0} : {opacity: 0, y: 5},
		transition: {duration: reducedMotion ? 0 : 0.2},
	};
	let submitArea: React.ReactNode;
	if (stepped) {
		submitArea = (
			<AuthActions
				primary={
					<Button
						type="submit"
						submitting={isLoading || form.isSubmitting}
						disabled={ageBlocked}
						data-flx={`${flx}.button.submit`}
					>
						{isLastStep ? submitLabel : i18n._(NEXT_DESCRIPTOR)}
					</Button>
				}
				secondary={
					activeStepIndex === 0 ? (
						firstStepSecondaryAction
					) : (
						<QuietButton onClick={() => goToStep(activeStepIndex - 1)} data-flx={`${flx}.button.back`}>
							{i18n._(BACK_DESCRIPTOR)}
						</QuietButton>
					)
				}
				data-flx={`${flx}.actions`}
			/>
		);
	} else if (renderSubmit) {
		submitArea = renderSubmit({
			disabled: blockingSubmitDisabled,
			submitting: isLoading || form.isSubmitting,
			missingFields,
		});
	} else {
		submitArea = (
			<Button
				type="submit"
				fitContainer
				className={styles.authAction}
				submitting={isLoading || form.isSubmitting}
				disabled={ageBlocked}
				data-flx={`${flx}.button.submit`}
			>
				{submitLabel}
			</Button>
		);
	}
	const globalNameError = form.getError('global_name') || fieldErrors?.get('global_name');
	const formElement = (
		<form
			id={formElementId}
			className={styles.form}
			onSubmit={handleFormSubmit}
			noValidate
			data-flx={`${flx}.form.submit`}
		>
			<AuthFormStatus message={formError} data-flx={`${flx}.form-error`} />
			{ageBlocked ? (
				<div className={styles.registrationNotice} role="alert" data-flx={`${flx}.age-blocked-notice`}>
					{i18n._(AGE_BLOCKED_BODY_DESCRIPTOR)}
				</div>
			) : null}
			{showEmail && inStep('email') && (
				<FormField
					id={emailId}
					name="email"
					type="email"
					inputMode="email"
					autoComplete="username"
					autoCapitalize="none"
					autoCorrect="off"
					spellCheck={false}
					required
					label={i18n._(EMAIL_DESCRIPTOR)}
					value={form.getValue('email')}
					onChange={(value) => setDraftedFormValue('email', value)}
					error={form.getError('email') || fieldErrors?.get('email')}
					data-flx="auth.flow.auth-register-form-core.form-field.set-drafted-form-value.email"
				/>
			)}
			{!hideDisplayName && inStep('global_name') && (
				<div className={styles.fieldStack} data-flx={`${flx}.global-name-group`}>
					<FormField
						id={globalNameId}
						name="global_name"
						type="text"
						autoComplete="nickname"
						label={i18n._(DISPLAY_NAME_OPTIONAL_DESCRIPTOR)}
						value={form.getValue('global_name')}
						onChange={(value) => setDraftedFormValue('global_name', value)}
						error={globalNameError}
						aria-describedby={globalNameError ? undefined : `${globalNameId}-hint`}
						data-flx={`${flx}.form-field.set-drafted-form-value.text`}
					/>
					{globalNameError ? null : (
						<p id={`${globalNameId}-hint`} className={styles.fieldHint} dir="auto" data-flx={`${flx}.global-name-hint`}>
							{i18n._(DISPLAY_NAME_HINT_DESCRIPTOR)}
						</p>
					)}
				</div>
			)}
			{showUsername && inStep('username') && (
				<div data-flx="auth.flow.auth-register-form-core.div">
					<FormField
						id={usernameId}
						name="username"
						type="text"
						autoComplete={requireUsername ? 'username' : 'off'}
						autoCapitalize="none"
						autoCorrect="off"
						spellCheck={false}
						required={requireUsername}
						label={i18n._(requireUsername ? USERNAME_DESCRIPTOR : USERNAME_OPTIONAL_DESCRIPTOR)}
						placeholder={requireUsername ? undefined : i18n._(LEAVE_BLANK_FOR_A_RANDOM_USERNAME_DESCRIPTOR)}
						value={usernameValue}
						onChange={(value) => setDraftedFormValue('username', value)}
						error={form.getError('username') || fieldErrors?.get('username')}
						aria-describedby={usernameHelperId}
						data-flx="auth.flow.auth-register-form-core.form-field.set-drafted-form-value.text--2"
					/>
					<div
						id={usernameHelperId}
						aria-live="polite"
						hidden={Boolean(form.getError('username') || fieldErrors?.get('username'))}
						data-flx="auth.flow.auth-register-form-core.username-helper"
					>
						<AnimatePresence mode="wait" initial={false} data-flx="auth.flow.auth-register-form-core.animate-presence">
							{helperTextState?.type === 'error' && (
								<motion.span
									key="error"
									className={styles.usernameError}
									{...helperMotionProps}
									data-flx="auth.flow.auth-register-form-core.username-error"
								>
									{helperTextState.message}
								</motion.span>
							)}
							{helperTextState?.type === 'hint' && (
								<motion.span
									key={`hint-${helperTextState.message}`}
									className={styles.usernameHint}
									{...helperMotionProps}
									data-flx="auth.flow.auth-register-form-core.username-sign-in-hint"
								>
									{helperTextState.message}
								</motion.span>
							)}
							{helperTextState?.type === 'suggestion' && (
								<motion.span
									key="suggestion"
									className={styles.usernameHint}
									{...helperMotionProps}
									data-flx="auth.flow.auth-register-form-core.username-hint"
								>
									<Trans>How about:</Trans>{' '}
									<button
										type="button"
										className={styles.suggestionLink}
										onClick={() => setDraftedFormValue('username', helperTextState.username)}
										data-flx="auth.flow.auth-register-form-core.suggestion-link.set-drafted-form-value.button"
									>
										{helperTextState.username}
									</button>
								</motion.span>
							)}
						</AnimatePresence>
					</div>
				</div>
			)}
			{showPassword && inStep('password') && (
				<div className={styles.fieldStack} data-flx={`${flx}.password-group`}>
					<div className={styles.authPasswordField} data-flx={`${flx}.password-field`}>
						<FormField
							id={passwordId}
							name="password"
							type="password"
							autoComplete="new-password"
							passwordrules={PASSWORD_RULES_ATTRIBUTE}
							required
							label={i18n._(PASSWORD_DESCRIPTOR)}
							value={form.getValue('password')}
							onChange={(value) => setDraftedFormValue('password', value)}
							aria-describedby={passwordRulesId}
							error={form.getError('password') || fieldErrors?.get('password')}
							data-flx="auth.flow.auth-register-form-core.form-field.set-drafted-form-value.password"
						/>
					</div>
					<PasswordRules
						id={passwordRulesId}
						value={form.getValue('password') ?? ''}
						data-flx={`${flx}.password-rules`}
					/>
				</div>
			)}
			{showPassword && showPasswordConfirmation && inStep('confirm_password') && (
				<FormField
					id={confirmPasswordId}
					name="confirm_password"
					type="password"
					autoComplete="new-password"
					required
					label={i18n._(CONFIRM_PASSWORD_DESCRIPTOR)}
					value={form.getValue('confirm_password')}
					onChange={(value) => setDraftedFormValue('confirm_password', value)}
					error={form.getError('confirm_password')}
					data-flx="auth.flow.auth-register-form-core.form-field.set-drafted-form-value.password--2"
				/>
			)}
			{stepped && activeStep === 'birthday' ? (
				<BirthdayFields
					value={{month: selectedMonth, day: selectedDay, year: selectedYear}}
					error={dateOfBirthError ?? fieldErrors?.get('date_of_birth') ?? null}
					onChange={(next) => {
						setDateOfBirthError(null);
						if (next.month !== selectedMonth) handleMonthChange(next.month);
						if (next.day !== selectedDay) handleDayChange(next.day);
						if (next.year !== selectedYear) handleYearChange(next.year);
					}}
					data-flx={`${flx}.birthday`}
				/>
			) : null}
			{!stepped && collectDateOfBirth ? (
				<DateOfBirthField
					selectedMonth={selectedMonth}
					selectedDay={selectedDay}
					selectedYear={selectedYear}
					onMonthChange={handleMonthChange}
					onDayChange={handleDayChange}
					onYearChange={handleYearChange}
					error={dateOfBirthError ?? fieldErrors?.get('date_of_birth')}
					data-flx={`${flx}.date-of-birth-field`}
				/>
			) : null}
			{!stepped && showDateOfBirthReadback && dateOfBirthReadback !== null ? (
				<DateOfBirthReadback
					value={dateOfBirthReadback}
					submitting={isLoading || form.isSubmitting}
					confirmType="button"
					onConfirm={() => {
						setDateOfBirthConfirmed(true);
						setShowDateOfBirthReadback(false);
						window.requestAnimationFrame(() =>
							document.querySelector<HTMLFormElement>(`#${CSS.escape(formElementId)}`)?.requestSubmit(),
						);
					}}
					onChange={() => {
						setShowDateOfBirthReadback(false);
						window.requestAnimationFrame(focusFirstDateOfBirthField);
					}}
					data-flx={`${flx}.date-of-birth-readback`}
				/>
			) : null}
			{isLastStep ? extraContent : null}
			{isLastStep ? (
				<RegistrationLegalNotice
					config={legalConsentConfig}
					data-flx="auth.flow.auth-register-form-core.registration-legal-notice"
				/>
			) : null}
			{submitArea}
		</form>
	);
	if (!stepped || activeStep === null) return formElement;
	const meteredSteps: Array<RegisterStepKey> = registerSteps.filter((key) => key !== 'email');
	const meterIndex = meteredSteps.indexOf(activeStep);
	const meterProgress =
		meteredSteps.length > 1 && meterIndex >= 0 ? {current: meterIndex + 1, total: meteredSteps.length} : null;
	const stepSubtitle = (key: RegisterStepKey): string | null => {
		if (key === 'email') return i18n._(CREATE_AN_ACCOUNT_STEP_HINT_DESCRIPTOR);
		if (key === 'profile') return i18n._(PROFILE_STEP_HINT_DESCRIPTOR);
		if (key === 'birthday') return birthdaySubtitle(i18n);
		return i18n._(CREATE_A_PASSWORD_STEP_HINT_DESCRIPTOR, {productName: RuntimeConfig.productName});
	};
	const firstStepIdentity = activeStepIndex === 0 ? identity : null;
	return (
		<AuthStep
			key={activeStep}
			media={firstStepIdentity?.media}
			eyebrow={firstStepIdentity?.eyebrow}
			title={firstStepIdentity?.title ?? i18n._(STEP_TITLES[activeStep])}
			subtitle={firstStepIdentity === null ? stepSubtitle(activeStep) : firstStepIdentity.meta}
			aside={firstStepIdentity?.aside}
			chip={
				showEmail && activeStepIndex > 0 && (form.getValue('email') ?? '').trim().length > 0 ? (
					<AccountChip
						email={(form.getValue('email') ?? '').trim()}
						onChange={() => goToStep(0)}
						data-flx={`${flx}.chip`}
					/>
				) : null
			}
			progress={meterProgress}
			direction={stepDirection}
			single={firstStepIdentity === null}
			data-flx={`${flx}.step`}
		>
			{formElement}
		</AuthStep>
	);
});
