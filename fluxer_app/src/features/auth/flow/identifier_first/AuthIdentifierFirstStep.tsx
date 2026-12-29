// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {
	ACCOUNT_SIGN_UP_EXPIRED_DESCRIPTOR,
	NEW_CODE_SENT_DESCRIPTOR,
	SEND_A_NEW_CODE_DESCRIPTOR,
	START_AGAIN_DESCRIPTOR,
} from '@app/features/auth/AuthMessageDescriptors';
import type {AccountEntryResult} from '@app/features/auth/commands/AccountEntryCommands';
import * as AccountEntryCommands from '@app/features/auth/commands/AccountEntryCommands';
import {showAccountRestriction} from '@app/features/auth/commands/AuthenticationCommands';
import {AgeBlockedNotice} from '@app/features/auth/components/AgeBlockedNotice';
import {AuthFormStatus, useAuthRateLimit} from '@app/features/auth/flow/AuthFormStatus';
import {
	AccountChip,
	AuthActions,
	AuthNote,
	AuthStep,
	AuthStepDirection,
	type AuthStepIdentity,
} from '@app/features/auth/flow/AuthStep';
import {SignUpAttemptExpiredError, withFreshTicket} from '@app/features/auth/flow/AuthTicketRetry';
import {type BirthdayValue, EMPTY_BIRTHDAY, formatBirthday} from '@app/features/auth/flow/BirthdayFields';
import {NO_INSTANT_ACCOUNT_ERRORS} from '@app/features/auth/flow/InstantAccountForm';
import {AuthIdentifierBirthdayStep} from '@app/features/auth/flow/identifier_first/AuthIdentifierBirthdayStep';
import {
	AuthIdentifierCodeStep,
	type CodeDeliveryRequest,
	IdentifierCodeDraft,
} from '@app/features/auth/flow/identifier_first/AuthIdentifierCodeStep';
import {AuthIdentifierConfirmNewStep} from '@app/features/auth/flow/identifier_first/AuthIdentifierConfirmNewStep';
import {AuthIdentifierEmailStep} from '@app/features/auth/flow/identifier_first/AuthIdentifierEmailStep';
import {
	AuthIdentifierNameStep,
	IdentifierNameDraft,
} from '@app/features/auth/flow/identifier_first/AuthIdentifierNameStep';
import {
	AuthIdentifierOtherWaysStep,
	type AuthSignInOption,
} from '@app/features/auth/flow/identifier_first/AuthIdentifierOtherWaysStep';
import {AuthIdentifierPasswordStep} from '@app/features/auth/flow/identifier_first/AuthIdentifierPasswordStep';
import {
	AuthIdentifierProfileStep,
	IdentifierProfileDraft,
} from '@app/features/auth/flow/identifier_first/AuthIdentifierProfileStep';
import {
	decideAfterIdentify,
	type IdentifierStep,
	minutesBetween,
	needsPasswordStep,
	offersInstantAccount,
	parseIsoTimestamp,
} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {usePasskeyAutofill} from '@app/features/auth/flow/identifier_first/usePasskeyAutofill';
import {pendingApprovalMessage} from '@app/features/auth/flow/PendingApprovalMessage';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {getRegistrationLegalConsentConfig} from '@app/features/auth/flow/RegistrationLegalNotice';
import {rememberAuthEmail} from '@app/features/auth/flow/RememberedAuthEmail';
import {
	DISPLAY_NAME_HINT_DESCRIPTOR,
	PROFILE_STEP_HEADING_DESCRIPTOR,
	PROFILE_STEP_HINT_DESCRIPTOR,
} from '@app/features/auth/flow/SignUpProfileCopy';
import {getAuthErrorMessage, isConnectionFailure} from '@app/features/auth/hooks/useAuthForm';
import {useResendCooldown} from '@app/features/auth/hooks/useResendCooldown';
import {isAgeBlocked, takeAgeBlockedAccountRemoved} from '@app/features/auth/state/AccountEntryStorage';
import type {IpAuthorizationChallenge, LoginSuccessPayload, MfaChallenge} from '@app/features/auth/state/AuthFlow';
import {setPendingSignUpDateOfBirth} from '@app/features/auth/state/DateOfBirthStep';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {MS_PER_SECOND} from '@fluxer/date_utils/src/DateConstants';
import type {GuildEntryResult} from '@fluxer/schema/src/domains/user/AccountSchemas';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {UserCirclePlusIcon} from '@phosphor-icons/react';
import {
	createContext,
	type ReactNode,
	useCallback,
	useContext,
	useEffect,
	useId,
	useMemo,
	useRef,
	useState,
} from 'react';

const EMAIL_CODE_RESEND_FALLBACK_MS = 30 * MS_PER_SECOND;

const SIGN_IN_TITLE_DESCRIPTOR = msg({
	message: 'Sign in',
	comment: 'Heading of the first sign-in screen. The same screen signs people in and creates new accounts.',
});
const SIGN_IN_SUBTITLE_DESCRIPTOR = msg({
	message: 'Use your email to sign in or create an account.',
	comment: 'Text under the heading of the first sign-in screen.',
});
const SIGN_IN_TO_CONTINUE_TO_DESCRIPTOR = msg({
	message: 'Continue to {appName}.',
	comment:
		'Text under the heading of the first sign-in screen when an app asked to connect to the account. appName is the name of that app.',
});
export const AuthEntryAppNameContext = createContext<string | null>(null);
const WELCOME_BACK_DESCRIPTOR = msg({
	message: 'Welcome back',
	comment: 'Heading of the password step of sign-in.',
});
const CREATE_A_PASSWORD_DESCRIPTOR = msg({
	message: 'Create a password',
	comment: 'Heading of the sign-up step where a new person picks a password.',
});
const PENDING_USE_ANOTHER_EMAIL_DESCRIPTOR = msg({
	message: 'Use another email',
	comment:
		'Text button on the screen that says a new account waits for admin approval. It goes back to the email field.',
});
const ACCOUNT_PENDING_DESCRIPTOR = msg({
	message: 'Your account is waiting for approval',
	comment: 'Heading shown after sign-up on instances where an admin approves new accounts.',
});
const JOIN_WITHOUT_EMAIL_DESCRIPTOR = msg({
	message: 'Join without an email',
	comment: 'Row on the other ways to sign in screen that creates an account without an email address.',
});
const JOIN_WITHOUT_EMAIL_HINT_DESCRIPTOR = msg({
	message: 'You can add an email later.',
	comment: 'Second line of the Join without an email row on the other ways to sign in screen.',
});
export const CREATE_YOUR_ACCOUNT_DESCRIPTOR = msg({
	message: 'Create your account',
	comment:
		'Heading of the sign-up step where a new person confirms their email with a code, sets a password, or finishes an account started on the website.',
});
const CONNECTION_FAILED_DESCRIPTOR = msg({
	message: "Couldn't connect. Check your connection.",
	comment: 'Error under the field on a sign-in or sign-up step when the request did not reach the server.',
});
const CODE_EXPIRED_DESCRIPTOR = msg({
	message: 'This code has expired.',
	comment:
		'Status on the email code step when the code or the sign-in attempt timed out. A button to send a new code follows.',
});
const TOO_MANY_WRONG_CODES_DESCRIPTOR = msg({
	message: 'Too many wrong codes.',
	comment: 'Status on the email code step after too many wrong codes. A button to send a new code follows.',
});
const YOU_CAN_SEND_A_NEW_CODE_DESCRIPTOR = msg({
	message: 'You can send a new code now.',
	comment: 'Read out by screen readers on the email code step when the wait before sending another code is over.',
});
const REGISTRATION_CLOSED_DESCRIPTOR = msg({
	message: 'No account uses this email. New sign-ups are closed.',
	comment: 'Error under the email field when the address is new and the instance does not allow sign-ups.',
});

type EntryOutcome = (payload: LoginSuccessPayload, entry: GuildEntryResult | null) => Promise<void>;

export type AuthStepStatus =
	| {readonly kind: 'error'; readonly message: string}
	| {readonly kind: 'expired'}
	| {readonly kind: 'code_expired'}
	| {readonly kind: 'too_many_codes'};

export type AuthStepFailure = {readonly field: string} | {readonly status: AuthStepStatus};

export type AuthStepRunner = (
	work: () => Promise<void>,
	classify?: (caught: unknown) => AuthStepFailure | null,
) => Promise<void>;

export interface AuthIdentifierFirstStepProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
	readonly title: ReactNode | null;
	readonly subtitle: ReactNode | null;
	readonly showTitle: boolean;
	readonly identity: AuthStepIdentity | null;
	readonly notice: string | null;
	readonly initialEmail: string | null;
	readonly inviteCode: string | null;
	readonly passkeyAvailable: boolean;
	readonly signInOptions: ReadonlyArray<AuthSignInOption>;
	readonly onSignedIn: EntryOutcome;
	readonly onRequireMfa: (challenge: MfaChallenge) => void;
	readonly onRequireIpAuthorization: (challenge: IpAuthorizationChallenge) => void;
}

export function AuthIdentifierFirstStep({
	runtimeSnapshot,
	title,
	subtitle,
	showTitle,
	identity,
	notice,
	initialEmail,
	inviteCode,
	passkeyAvailable,
	signInOptions,
	onSignedIn,
	onRequireMfa,
	onRequireIpAuthorization,
}: AuthIdentifierFirstStepProps) {
	const {i18n} = useLingui();
	const location = useLocation();
	const fieldId = useId();
	const entryAppName = useContext(AuthEntryAppNameContext);
	const registrationUrlCode = useMemo(
		() => new URLSearchParams(location.search).get('registration_url')?.trim() || null,
		[location.search],
	);
	const emailCodes = runtimeSnapshot.features.email_codes === true;
	const instantAccounts = offersInstantAccount(runtimeSnapshot.features, registrationUrlCode);
	const consentConfig = useMemo(() => getRegistrationLegalConsentConfig(runtimeSnapshot), [runtimeSnapshot]);
	const target = useMemo(() => instanceTargetFromSnapshot(runtimeSnapshot), [runtimeSnapshot]);
	const [step, setStep] = useState<IdentifierStep>({kind: 'email'});
	const [direction, setDirection] = useState<AuthStepDirection>(AuthStepDirection.FORWARD);
	const [email, setEmailState] = useState(initialEmail ?? '');
	const [codeDraft] = useState(() => new IdentifierCodeDraft());
	const [fieldError, setFieldError] = useState<string | null>(null);
	const [closedNotice, setClosedNotice] = useState<string | null>(null);
	const [status, setStatus] = useState<AuthStepStatus | null>(null);
	const [typoSuggestionUsed, setTypoSuggestionUsed] = useState(false);
	const [nameDraft] = useState(() => new IdentifierNameDraft());
	const [profileDraft] = useState(() => new IdentifierProfileDraft());
	const [birthday, setBirthday] = useState<BirthdayValue>(EMPTY_BIRTHDAY);
	const collectBirthday = runtimeSnapshot.appPublic.registration.collect_date_of_birth === true;
	const signUpSteps = collectBirthday ? 3 : 2;
	const [submitting, setSubmitting] = useState(false);
	const [pendingApproval, setPendingApproval] = useState(false);
	const [ageBlocked, setAgeBlocked] = useState(() => isAgeBlocked());
	const [ageBlockedAccountRemoved] = useState(() => takeAgeBlockedAccountRemoved());
	const rateLimit = useAuthRateLimit();
	const resendAvailableAt = step.kind === 'code' ? step.resendAvailableAt : null;
	const resendSeconds = useResendCooldown(resendAvailableAt);
	const [resendAnnouncement, setResendAnnouncement] = useState<string | null>(null);
	const resendWaiting = useRef(false);
	const fieldRef = useRef<HTMLInputElement | null>(null);

	useEffect(() => {
		if (resendWaiting.current && resendSeconds === 0 && step.kind === 'code') {
			setResendAnnouncement(i18n._(YOU_CAN_SEND_A_NEW_CODE_DESCRIPTOR));
		}
		resendWaiting.current = resendSeconds > 0;
	}, [i18n, resendSeconds, step.kind]);

	const setEmail = useCallback((value: string) => {
		setClosedNotice(null);
		setEmailState(value);
		rememberAuthEmail(value);
	}, []);

	useEffect(() => {
		if (initialEmail !== null) rememberAuthEmail(initialEmail);
	}, [initialEmail]);

	useEffect(() => {
		if (fieldError === null || (step.kind !== 'email' && step.kind !== 'password' && step.kind !== 'create_password')) {
			return;
		}
		fieldRef.current?.focus();
		fieldRef.current?.select();
	}, [fieldError, step.kind]);

	usePasskeyAutofill(step.kind === 'email' && passkeyAvailable, runtimeSnapshot, inviteCode, (payload) =>
		onSignedIn(payload, null),
	);

	const goTo = useCallback(
		(next: IdentifierStep, nextDirection: AuthStepDirection = AuthStepDirection.FORWARD) => {
			setDirection(nextDirection);
			setFieldError(null);
			setStatus(null);
			setResendAnnouncement(null);
			nameDraft.setErrors(NO_INSTANT_ACCOUNT_ERRORS);
			codeDraft.setStatus(null);
			codeDraft.setCode('');
			if (next.kind === 'email') {
				profileDraft.setConfirmed(false);
				setBirthday(EMPTY_BIRTHDAY);
			}
			setStep(next);
		},
		[codeDraft, nameDraft, profileDraft],
	);

	const backToEmail = useCallback(() => goTo({kind: 'email'}, AuthStepDirection.BACK), [goTo]);

	const describeFailure = useCallback(
		(caught: unknown) =>
			isConnectionFailure(caught) ? i18n._(CONNECTION_FAILED_DESCRIPTOR) : getAuthErrorMessage(caught, i18n),
		[i18n],
	);

	const run = useCallback<AuthStepRunner>(
		async (work, classify) => {
			if (submitting) return;
			setSubmitting(true);
			setFieldError(null);
			setStatus(null);
			try {
				await work();
			} catch (caught) {
				const classified = classify?.(caught) ?? null;
				if (classified !== null) {
					if ('field' in classified) setFieldError(classified.field);
					else setStatus(classified.status);
					return;
				}
				if (rateLimit.absorb(caught)) return;
				if (showAccountRestriction(caught)) return;
				if (caught instanceof SignUpAttemptExpiredError) {
					setStatus({kind: 'expired'});
					return;
				}
				if ((failureValidationErrors(caught) ?? []).length > 0) {
					setFieldError(getAuthErrorMessage(caught, i18n));
					return;
				}
				setStatus({kind: 'error', message: describeFailure(caught)});
			} finally {
				setSubmitting(false);
			}
		},
		[describeFailure, i18n, rateLimit, submitting],
	);

	const finishEntry = useCallback(
		async (result: AccountEntryResult) => {
			if (result.type === 'mfa') {
				onRequireMfa(result.challenge);
				return;
			}
			if (result.type === 'pending_approval') {
				setPendingApproval(true);
				return;
			}
			await onSignedIn(result.payload, result.entry);
		},
		[onRequireMfa, onSignedIn],
	);

	const reidentify = useCallback(
		async (address: string) => (await AccountEntryCommands.identify(address, runtimeSnapshot)).ticket,
		[runtimeSnapshot],
	);

	const sendCode = useCallback(
		async ({email: address, ticket, existingAccount}: CodeDeliveryRequest) => {
			const {value: sent, ticket: freshTicket} = await withFreshTicket(
				ticket,
				(current) => AccountEntryCommands.sendEmailCode(current, registrationUrlCode, runtimeSnapshot),
				() => reidentify(address),
			);
			const now = Date.now();
			goTo({
				kind: 'code',
				email: address,
				ticket: freshTicket,
				purpose: sent.purpose,
				existingAccount,
				resendAvailableAt: parseIsoTimestamp(sent.resend_available_at, now + EMAIL_CODE_RESEND_FALLBACK_MS),
				codeLifetimeMinutes: minutesBetween(now, parseIsoTimestamp(sent.code_expires_at, now)),
			});
		},
		[goTo, registrationUrlCode, reidentify, runtimeSnapshot],
	);

	const identifyAndRoute = useCallback(
		(address: string) =>
			run(async () => {
				const response = await AccountEntryCommands.identify(address, runtimeSnapshot);
				const decision = decideAfterIdentify(response, emailCodes, registrationUrlCode !== null);
				if (decision.kind === 'registration_closed') {
					if (step.kind !== 'email') goTo({kind: 'email'});
					setClosedNotice(i18n._(REGISTRATION_CLOSED_DESCRIPTOR));
					return;
				}
				if (decision.kind === 'password') {
					goTo({kind: 'password', email: address, ticket: response.ticket});
					return;
				}
				if (response.account === 'new') {
					if (isAgeBlocked()) {
						setAgeBlocked(true);
						return;
					}
					goTo({kind: 'confirm_new', email: address, ticket: response.ticket, route: decision.kind});
					return;
				}
				try {
					await sendCode({email: address, ticket: response.ticket, existingAccount: true});
				} catch (caught) {
					if (!needsPasswordStep(caught)) throw caught;
					goTo({kind: 'password', email: address, ticket: response.ticket});
				}
			}),
		[emailCodes, goTo, i18n, registrationUrlCode, run, runtimeSnapshot, sendCode, step.kind],
	);

	const resendWithNewTicket = useCallback(
		(request: CodeDeliveryRequest) =>
			run(async () => {
				const ticket = await reidentify(request.email);
				await sendCode({...request, ticket});
				codeDraft.setStatus(i18n._(NEW_CODE_SENT_DESCRIPTOR));
			}),
		[codeDraft, i18n, reidentify, run, sendCode],
	);

	const renderStatus = (): ReactNode => {
		if (closedNotice !== null && step.kind === 'email' && !rateLimit.limited) {
			return (
				<AuthNote role="status" data-flx="auth.flow.identifier-first.registration-closed">
					{closedNotice}
				</AuthNote>
			);
		}
		if (status === null || rateLimit.limited) {
			return (
				<AuthFormStatus
					message={rateLimit.notice}
					announcement={resendAnnouncement ?? rateLimit.announcement}
					data-flx="auth.flow.identifier-first.status"
				/>
			);
		}
		if (status.kind === 'expired') {
			return (
				<AuthFormStatus
					message={i18n._(ACCOUNT_SIGN_UP_EXPIRED_DESCRIPTOR)}
					data-flx="auth.flow.identifier-first.status"
				>
					<QuietButton onClick={backToEmail} data-flx="auth.flow.identifier-first.status.start-again">
						{i18n._(START_AGAIN_DESCRIPTOR)}
					</QuietButton>
				</AuthFormStatus>
			);
		}
		if (status.kind === 'code_expired' || status.kind === 'too_many_codes') {
			const codeStep = step.kind === 'code' ? step : null;
			return (
				<AuthFormStatus
					message={i18n._(status.kind === 'code_expired' ? CODE_EXPIRED_DESCRIPTOR : TOO_MANY_WRONG_CODES_DESCRIPTOR)}
					data-flx="auth.flow.identifier-first.status"
				>
					{codeStep === null ? null : (
						<QuietButton
							disabled={submitting}
							onClick={() =>
								void resendWithNewTicket({
									email: codeStep.email,
									ticket: codeStep.ticket,
									existingAccount: codeStep.existingAccount,
								})
							}
							data-flx="auth.flow.identifier-first.status.send-new-code"
						>
							{i18n._(SEND_A_NEW_CODE_DESCRIPTOR)}
						</QuietButton>
					)}
				</AuthFormStatus>
			);
		}
		return <AuthFormStatus message={status.message} data-flx="auth.flow.identifier-first.status" />;
	};

	const renderChip = (address: string) => (
		<AccountChip email={address} onChange={backToEmail} data-flx="auth.flow.identifier-first.chip" />
	);

	const joinWithoutEmail = () => {
		if (isAgeBlocked()) {
			setAgeBlocked(true);
			return;
		}
		goTo({kind: 'name'});
	};

	const otherWays: ReadonlyArray<AuthSignInOption> = instantAccounts
		? [
				...signInOptions,
				{
					key: 'join-without-email',
					icon: <UserCirclePlusIcon weight="bold" data-flx="auth.flow.identifier-first.join-without-email.icon" />,
					label: i18n._(JOIN_WITHOUT_EMAIL_DESCRIPTOR),
					description: i18n._(JOIN_WITHOUT_EMAIL_HINT_DESCRIPTOR),
					onSelect: joinWithoutEmail,
				},
			]
		: signInOptions;

	if (ageBlocked) {
		return (
			<AgeBlockedNotice
				accountDeleted={ageBlockedAccountRemoved}
				onSignIn={() => {
					setAgeBlocked(false);
					goTo({kind: 'email'}, AuthStepDirection.BACK);
				}}
				data-flx="auth.flow.identifier-first.age-blocked"
			/>
		);
	}

	if (pendingApproval) {
		return (
			<AuthStep
				title={i18n._(ACCOUNT_PENDING_DESCRIPTOR)}
				subtitle={pendingApprovalMessage(i18n, runtimeSnapshot)}
				subtitleRole="status"
				focusHeading
				data-flx="auth.flow.identifier-first.pending"
			>
				<AuthActions
					secondary={
						<QuietButton
							onClick={() => {
								setPendingApproval(false);
								backToEmail();
							}}
							data-flx="auth.flow.identifier-first.pending.use-another-email"
						>
							{i18n._(PENDING_USE_ANOTHER_EMAIL_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="auth.flow.identifier-first.pending.actions"
				/>
			</AuthStep>
		);
	}

	if (step.kind === 'other_ways') {
		return (
			<AuthIdentifierOtherWaysStep
				options={otherWays}
				onBack={backToEmail}
				data-flx="auth.flow.identifier-first.other-ways-step-component"
			/>
		);
	}

	if (step.kind === 'confirm_new') {
		return (
			<AuthIdentifierConfirmNewStep
				step={step}
				productName={RuntimeConfig.productName}
				suggestionAllowed={!typoSuggestionUsed}
				approvalRequired={runtimeSnapshot.registration.mode === 'approval'}
				submitting={submitting}
				rateLimitNotice={rateLimit.notice}
				status={renderStatus()}
				onCreate={() => {
					if (step.route === 'create_password') {
						goTo({kind: 'create_password', email: step.email});
						return;
					}
					goTo({
						kind: 'profile',
						email: step.email,
						ticket: step.ticket,
						purpose: 'sign_up',
						existingAccount: false,
						resendAvailableAt: 0,
						codeLifetimeMinutes: null,
					});
				}}
				onUseSuggestion={(suggestion) => {
					setTypoSuggestionUsed(true);
					setEmail(suggestion);
					void identifyAndRoute(suggestion);
				}}
				onChangeEmail={backToEmail}
				data-flx="auth.flow.identifier-first.confirm-new-step-component"
			/>
		);
	}

	if (step.kind === 'profile') {
		const codeAlreadySent = step.resendAvailableAt > 0;
		return (
			<AuthIdentifierProfileStep
				draft={profileDraft}
				runtimeSnapshot={runtimeSnapshot}
				chip={renderChip(step.email)}
				progress={{current: 1, total: signUpSteps}}
				direction={direction}
				onBack={() =>
					goTo(
						{kind: 'confirm_new', email: step.email, ticket: step.ticket, route: 'send_code'},
						AuthStepDirection.BACK,
					)
				}
				submitting={submitting}
				rateLimitNotice={rateLimit.notice}
				status={renderStatus()}
				onContinue={() => {
					if (collectBirthday) {
						setFieldError(null);
						setStatus(null);
						setDirection(AuthStepDirection.FORWARD);
						setStep({...step, kind: 'birthday'});
						return;
					}
					if (codeAlreadySent) {
						setFieldError(null);
						setStatus(null);
						setDirection(AuthStepDirection.FORWARD);
						setStep({...step, kind: 'code'});
						return;
					}
					void run(() => sendCode({email: step.email, ticket: step.ticket, existingAccount: false}));
				}}
				data-flx="auth.flow.identifier-first.profile-step-component"
			/>
		);
	}

	if (step.kind === 'birthday') {
		const codeAlreadySent = step.resendAvailableAt > 0;
		return (
			<AuthIdentifierBirthdayStep
				value={birthday}
				onChange={setBirthday}
				chip={renderChip(step.email)}
				progress={{current: 2, total: signUpSteps}}
				direction={direction}
				submitting={submitting}
				rateLimitNotice={rateLimit.notice}
				status={renderStatus()}
				onBack={() => {
					setFieldError(null);
					setStatus(null);
					setDirection(AuthStepDirection.BACK);
					setStep({...step, kind: 'profile'});
				}}
				onContinue={() => {
					if (codeAlreadySent) {
						setFieldError(null);
						setStatus(null);
						setDirection(AuthStepDirection.FORWARD);
						setStep({...step, kind: 'code'});
						return;
					}
					void run(() => sendCode({email: step.email, ticket: step.ticket, existingAccount: false}));
				}}
				data-flx="auth.flow.identifier-first.birthday-step"
			/>
		);
	}

	if (step.kind === 'code') {
		const signingUp = step.purpose === 'sign_up';
		const finishSignUp = async (result: AccountEntryResult) => {
			if (result.type === 'success' && collectBirthday) setPendingSignUpDateOfBirth(formatBirthday(birthday));
			await finishEntry(result);
		};
		return (
			<AuthIdentifierCodeStep
				step={step}
				draft={codeDraft}
				runtimeSnapshot={runtimeSnapshot}
				inviteCode={inviteCode}
				registrationUrlCode={registrationUrlCode}
				chip={renderChip(step.email)}
				progress={signingUp ? {current: signUpSteps, total: signUpSteps} : null}
				direction={direction}
				onBack={
					signingUp
						? () => {
								setFieldError(null);
								setStatus(null);
								setDirection(AuthStepDirection.BACK);
								setStep({...step, kind: collectBirthday ? 'birthday' : 'profile'});
							}
						: backToEmail
				}
				onEdit={() => setFieldError(null)}
				consentConfig={consentConfig}
				error={fieldError}
				submitting={submitting}
				rateLimitNotice={rateLimit.notice}
				resendSeconds={resendSeconds}
				status={renderStatus()}
				run={run}
				finishEntry={signingUp ? finishSignUp : finishEntry}
				sendCode={sendCode}
				profile={profileDraft.confirmed ? profileDraft.profile : null}
				onProfileRejected={(caught) => {
					profileDraft.rejectWith(caught, i18n);
					setDirection(AuthStepDirection.BACK);
					setStep({...step, kind: 'profile'});
				}}
				data-flx="auth.flow.identifier-first.code-step-component"
			/>
		);
	}

	if (step.kind === 'password' || step.kind === 'create_password') {
		const creating = step.kind === 'create_password';
		return (
			<AuthIdentifierPasswordStep
				step={step}
				runtimeSnapshot={runtimeSnapshot}
				identity={creating ? null : identity}
				target={target}
				inviteCode={inviteCode}
				registrationUrlCode={registrationUrlCode}
				heading={i18n._(creating ? CREATE_A_PASSWORD_DESCRIPTOR : WELCOME_BACK_DESCRIPTOR)}
				chip={renderChip(step.email)}
				direction={direction}
				onBack={backToEmail}
				consentConfig={consentConfig}
				fieldId={fieldId}
				fieldRef={fieldRef}
				error={fieldError}
				setError={setFieldError}
				submitting={submitting}
				rateLimitNotice={rateLimit.notice}
				status={renderStatus()}
				run={run}
				onSignedIn={onSignedIn}
				onRequireMfa={onRequireMfa}
				onRequireIpAuthorization={onRequireIpAuthorization}
				onPendingApproval={() => setPendingApproval(true)}
				data-flx="auth.flow.identifier-first.password-step-component"
			/>
		);
	}

	if (step.kind === 'name') {
		return (
			<AuthIdentifierNameStep
				draft={nameDraft}
				runtimeSnapshot={runtimeSnapshot}
				inviteCode={inviteCode}
				registrationUrlCode={registrationUrlCode}
				heading={i18n._(PROFILE_STEP_HEADING_DESCRIPTOR)}
				subtitle={i18n._(PROFILE_STEP_HINT_DESCRIPTOR)}
				hint={i18n._(DISPLAY_NAME_HINT_DESCRIPTOR)}
				direction={direction}
				consentConfig={consentConfig}
				submitting={submitting}
				setSubmitting={setSubmitting}
				finishEntry={finishEntry}
				onBack={() => goTo({kind: 'other_ways'}, AuthStepDirection.BACK)}
				data-flx="auth.flow.identifier-first.name-step-component"
			/>
		);
	}

	return (
		<AuthIdentifierEmailStep
			showTitle={showTitle}
			identity={identity}
			title={title ?? i18n._(SIGN_IN_TITLE_DESCRIPTOR)}
			subtitle={
				subtitle ??
				(entryAppName === null
					? i18n._(SIGN_IN_SUBTITLE_DESCRIPTOR)
					: i18n._(SIGN_IN_TO_CONTINUE_TO_DESCRIPTOR, {appName: entryAppName}))
			}
			notice={notice}
			email={email}
			setEmail={setEmail}
			error={fieldError}
			setError={setFieldError}
			submitting={submitting}
			rateLimitNotice={rateLimit.notice}
			status={renderStatus()}
			fieldId={fieldId}
			fieldRef={fieldRef}
			offersOtherWays={otherWays.length > 0}
			direction={direction}
			onSubmit={() => void identifyAndRoute(email.trim())}
			onOtherWays={() => goTo({kind: 'other_ways'})}
			data-flx="auth.flow.identifier-first.email-step-component"
		/>
	);
}
