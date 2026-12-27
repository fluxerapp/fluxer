// SPDX-License-Identifier: AGPL-3.0-or-later

import {PRODUCT_NAME} from '@app/features/app/config/I18nDisplayConstants';
import FormField from '@app/features/auth/flow/AuthFormField';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {AccountChip, AuthActions, AuthLiveLine, AuthStep, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {DesktopHandoffMode} from '@app/features/auth/flow/auth_login_core/AuthLoginStepTypes';
import type {DesktopHandoffFlow} from '@app/features/auth/flow/auth_login_core/useDesktopHandoffFlow';
import styles from '@app/features/auth/flow/HandoffApprovalFlow.module.css';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {
	BACK_DESCRIPTOR,
	CONTINUE_DESCRIPTOR,
	SOMETHING_WENT_WRONG_DESCRIPTOR,
	TRY_AGAIN_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import {
	DESKTOP_HANDOFF_CODE_LENGTH,
	formatDesktopHandoffCode,
	isDesktopHandoffCode,
	parseDesktopHandoffCodeInput,
} from '@fluxer/schema/src/domains/auth/DesktopHandoffCode';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {useId, useState} from 'react';

const APP_CODE_LABEL_DESCRIPTOR = msg({
	message: 'Code',
	comment:
		'Label of the field in the browser where the user types the 12-character code shown on the device that is signing in.',
});
const CODE_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'XXXXXX-XXXXXX',
	comment:
		'Placeholder in the field for the 12-character sign-in code from another device. It shows the shape of the code: two groups of six characters joined by a dash. Keep the dash and the count of characters.',
});
const ENTER_FULL_CODE_DESCRIPTOR = msg({
	message: 'Enter all {count} characters of the code.',
	comment:
		'Error under the code boxes on the browser page when the user submits before typing the whole code from the other device. count is the code length, such as 12.',
});
const CHANGE_ACCOUNT_FOR_DESCRIPTOR = msg({
	message: 'Use a different account than {name}',
	comment:
		'Accessible name of the account chip on the browser approval page. name is the display name of the account that will be signed in.',
});
const APPROVE_DESCRIPTOR = msg({
	message: 'Approve',
	comment: 'Primary button in the browser that approves signing in to the desktop or mobile app that asked for it.',
});
const DENY_DESCRIPTOR = msg({
	message: 'Deny',
	comment: 'Text button in the browser that refuses the sign-in request from the desktop or mobile app.',
});

function formatLocation(location: {
	city?: string | null;
	region?: string | null;
	country?: string | null;
}): string | null {
	const parts = [location.city, location.region, location.country].filter(Boolean);
	return parts.length > 0 ? parts.join(', ') : null;
}

function DeviceFacts({clientInfo}: {clientInfo: DesktopHandoffFlow['clientInfo']}) {
	const platform = clientInfo?.platform ?? null;
	const os = clientInfo?.os ?? null;
	const location = clientInfo?.location ? formatLocation(clientInfo.location) : null;
	if (!platform && !os && !location) {
		return null;
	}
	return (
		<dl className={authStepStyles.facts} data-flx="auth.flow.handoff-approval-flow.device-card">
			{platform ? (
				<div className={authStepStyles.fact} data-flx="auth.flow.handoff-approval-flow.device-row">
					<dt className={authStepStyles.factLabel} data-flx="auth.flow.handoff-approval-flow.device-label">
						<Trans>Platform</Trans>
					</dt>
					<dd className={authStepStyles.factValue} data-flx="auth.flow.handoff-approval-flow.device-value">
						{platform}
					</dd>
				</div>
			) : null}
			{os ? (
				<div className={authStepStyles.fact} data-flx="auth.flow.handoff-approval-flow.device-row--2">
					<dt className={authStepStyles.factLabel} data-flx="auth.flow.handoff-approval-flow.device-label--2">
						<Trans>Operating system</Trans>
					</dt>
					<dd className={authStepStyles.factValue} data-flx="auth.flow.handoff-approval-flow.device-value--2">
						{os}
					</dd>
				</div>
			) : null}
			{location ? (
				<div className={authStepStyles.fact} data-flx="auth.flow.handoff-approval-flow.device-row--3">
					<dt className={authStepStyles.factLabel} data-flx="auth.flow.handoff-approval-flow.device-label--3">
						<Trans>Location</Trans>
					</dt>
					<dd className={authStepStyles.factValue} data-flx="auth.flow.handoff-approval-flow.device-value--3">
						{location}
					</dd>
				</div>
			) : null}
		</dl>
	);
}

function hasDeviceFacts(clientInfo: DesktopHandoffFlow['clientInfo']): boolean {
	return Boolean(
		clientInfo?.platform || clientInfo?.os || (clientInfo?.location && formatLocation(clientInfo.location)),
	);
}

function ApprovalTile({code, clientInfo}: {code: string | null; clientInfo: DesktopHandoffFlow['clientInfo']}) {
	const showFacts = hasDeviceFacts(clientInfo);
	if (code === null && !showFacts) {
		return null;
	}
	return (
		<div className={authStepStyles.matchTile} data-flx="auth.flow.handoff-approval-flow.code-tile">
			{code === null ? null : (
				<>
					<p className={authStepStyles.matchLabel} data-flx="auth.flow.handoff-approval-flow.code-label">
						<Trans comment="Label above the sign-in code on the browser approval page when the app cannot be signed in automatically.">
							Check that this matches the code on the other device.
						</Trans>
					</p>
					<p className={authStepStyles.matchValue} data-flx="auth.flow.handoff-approval-flow.code">
						{formatDesktopHandoffCode(code)}
					</p>
				</>
			)}
			{showFacts ? (
				<div className={authStepStyles.matchFacts} data-flx="auth.flow.handoff-approval-flow.facts">
					<DeviceFacts clientInfo={clientInfo} data-flx="auth.flow.handoff-approval-flow.device-card" />
				</div>
			) : null}
		</div>
	);
}

function AccountLine({handoff, onUseAnotherAccount}: {handoff: DesktopHandoffFlow; onUseAnotherAccount: () => void}) {
	const {i18n} = useLingui();
	const account = handoff.account;
	if (account == null) {
		return null;
	}
	const name = account.email ?? account.globalName ?? account.username;
	return (
		<AccountChip
			email={name}
			onChange={onUseAnotherAccount}
			changeLabel={i18n._(CHANGE_ACCOUNT_FOR_DESCRIPTOR, {name})}
			data-flx="auth.flow.handoff-approval-flow.account-chip"
		/>
	);
}

function WrongAccountNotice({handoff}: {handoff: DesktopHandoffFlow}) {
	const account = handoff.account;
	const requestedIdentifier = handoff.requestedIdentifier;
	if (account == null || requestedIdentifier == null) {
		return null;
	}
	const name = account.globalName ?? account.username;
	return (
		<p className={styles.wrongAccount} role="alert" data-flx="auth.flow.handoff-approval-flow.wrong-account">
			<Trans comment="Warning on the browser approval page when the app asked for a different account than the one chosen. requestedIdentifier is the email or username the app asked for, name is the chosen account's display name.">
				The {PRODUCT_NAME} app asked to sign in as {requestedIdentifier}, but you chose {name}.
			</Trans>
		</p>
	);
}

interface HandoffApprovalFlowProps {
	handoff: DesktopHandoffFlow;
	onRetry?: () => void;
}

export function HandoffApprovalFlow({handoff, onRetry}: HandoffApprovalFlowProps) {
	const {i18n} = useLingui();
	const [codeInput, setCodeInput] = useState('');
	const [codeError, setCodeError] = useState<string | null>(null);
	const codeHintId = useId();
	const codeFieldId = useId();
	const retry = onRetry ?? handoff.retry;
	const {submitCode} = handoff;
	if (handoff.mode === DesktopHandoffMode.CODE_INPUT) {
		return (
			<AuthStep
				title={
					<Trans comment="Title of the browser page where the user types the 12-character code shown on the device that is signing in.">
						Enter your code
					</Trans>
				}
				subtitle={
					<Trans comment="Text under the title of the browser page where the user types the code from the device that is signing in.">
						Type the code from your other device.
					</Trans>
				}
				data-flx="auth.flow.handoff-approval-flow.container--2"
			>
				<form
					onSubmit={(event) => {
						event.preventDefault();
						if (isDesktopHandoffCode(codeInput)) {
							void submitCode(codeInput);
							return;
						}
						setCodeError(i18n._(ENTER_FULL_CODE_DESCRIPTOR, {count: DESKTOP_HANDOFF_CODE_LENGTH}));
					}}
					noValidate
					data-flx="auth.flow.handoff-approval-flow.code-form"
				>
					<div className={sharedStyles.fieldStack} data-flx="auth.flow.handoff-approval-flow.code-group">
						<FormField
							id={codeFieldId}
							name="desktop_handoff_code"
							type="text"
							inputMode="text"
							autoComplete="off"
							autoCapitalize="characters"
							autoCorrect="off"
							spellCheck={false}
							enterKeyHint="go"
							autoFocus
							data-step-focus="true"
							required
							maxLength={DESKTOP_HANDOFF_CODE_LENGTH + 1}
							label={i18n._(APP_CODE_LABEL_DESCRIPTOR)}
							placeholder={i18n._(CODE_PLACEHOLDER_DESCRIPTOR)}
							className={authStepStyles.monoCodeInput}
							value={formatDesktopHandoffCode(codeInput)}
							onChange={(raw) => {
								const next = parseDesktopHandoffCodeInput(raw);
								setCodeError(null);
								setCodeInput(next);
								if (isDesktopHandoffCode(next) && next !== codeInput) void submitCode(next);
							}}
							aria-describedby={codeError === null ? codeHintId : undefined}
							error={codeError ?? undefined}
							data-flx="auth.flow.handoff-approval-flow.code-input"
						/>
						{codeError === null ? (
							<p
								id={codeHintId}
								className={sharedStyles.fieldHint}
								data-flx="auth.flow.handoff-approval-flow.code-hint"
							>
								<Trans comment="Hint under the code field on the browser page where the user types the code from the device that is signing in.">
									Only enter a code from a device you control.
								</Trans>
							</p>
						) : null}
					</div>
					<AuthActions
						primary={
							<Button type="submit" data-flx="auth.flow.handoff-approval-flow.button.continue">
								{i18n._(CONTINUE_DESCRIPTOR)}
							</Button>
						}
						secondary={
							<QuietButton onClick={retry} data-flx="auth.flow.handoff-approval-flow.button.cancel">
								{i18n._(BACK_DESCRIPTOR)}
							</QuietButton>
						}
						data-flx="auth.flow.handoff-approval-flow.code-actions"
					/>
				</form>
			</AuthStep>
		);
	}
	if (handoff.mode === DesktopHandoffMode.FETCHING_INFO || handoff.mode === DesktopHandoffMode.COMPLETING) {
		return (
			<AuthStep
				title={
					handoff.mode === DesktopHandoffMode.FETCHING_INFO ? (
						<Trans comment="Title while the browser looks up the sign-in request from the app.">
							Checking the sign-in request…
						</Trans>
					) : (
						<Trans comment="Title while the browser approves the sign-in to the app.">Signing in…</Trans>
					)
				}
				data-flx="auth.flow.handoff-approval-flow.container--3"
			>
				<AuthLiveLine data-flx="auth.flow.handoff-approval-flow.pending.live">
					<Trans>This only takes a moment.</Trans>
				</AuthLiveLine>
			</AuthStep>
		);
	}
	if (handoff.mode === DesktopHandoffMode.APPROVING) {
		const matchCode = handoff.codeSource === 'link' && handoff.returnMethod === 'code' ? handoff.handoffCode : null;
		return (
			<AuthStep
				title={
					<Trans comment="Title of the browser page where the user approves signing in on the device that asked for it.">
						Approve sign-in?
					</Trans>
				}
				subtitle={
					<Trans comment="Warning under the title of the browser approval page, so people do not approve a sign-in someone else started.">
						Only continue if you started signing in on a device you control.
					</Trans>
				}
				chip={
					<AccountLine
						handoff={handoff}
						onUseAnotherAccount={retry}
						data-flx="auth.flow.handoff-approval-flow.account-line"
					/>
				}
				focusHeading
				data-flx="auth.flow.handoff-approval-flow.container--4"
			>
				<WrongAccountNotice handoff={handoff} data-flx="auth.flow.handoff-approval-flow.wrong-account-notice" />
				<ApprovalTile
					code={matchCode}
					clientInfo={handoff.clientInfo}
					data-flx="auth.flow.handoff-approval-flow.approval-tile"
				/>
				<AuthActions
					primary={
						<Button onClick={handoff.approve} data-flx="auth.flow.handoff-approval-flow.button.approve">
							{i18n._(APPROVE_DESCRIPTOR)}
						</Button>
					}
					secondary={
						<QuietButton tone="danger" onClick={handoff.deny} data-flx="auth.flow.handoff-approval-flow.button.deny">
							{i18n._(DENY_DESCRIPTOR)}
						</QuietButton>
					}
					data-flx="auth.flow.handoff-approval-flow.button-row"
				/>
			</AuthStep>
		);
	}
	if (handoff.mode === DesktopHandoffMode.DONE) {
		return (
			<AuthStep
				title={
					<Trans comment="Title of the browser page after the user approved signing in to the app.">
						You're signed in
					</Trans>
				}
				subtitle={
					handoff.returnUrl != null ? (
						<Trans comment="Shown after approving, when the browser has already handed the sign-in back to the desktop app. PRODUCT_NAME is the app name, such as Fluxer.">
							Go back to the {PRODUCT_NAME} app. You can close this tab.
						</Trans>
					) : (
						<Trans comment="Shown after approving a sign-in for an app on another device, which signs in by itself shortly. PRODUCT_NAME is the app name, such as Fluxer.">
							Go back to the {PRODUCT_NAME} app. It finishes signing in on its own.
						</Trans>
					)
				}
				subtitleRole="status"
				focusHeading
				data-flx="auth.flow.handoff-approval-flow.container--6"
			>
				{handoff.returnUrl != null ? (
					<AuthActions
						primary={
							<Button onClick={handoff.reopenApp} data-flx="auth.flow.handoff-approval-flow.button.open-app">
								<Trans comment="Button on the browser page after approving that opens the desktop app again if it did not come to the front. PRODUCT_NAME is the app name, such as Fluxer.">
									Open {PRODUCT_NAME}
								</Trans>
							</Button>
						}
						data-flx="auth.flow.handoff-approval-flow.done-actions"
					/>
				) : null}
			</AuthStep>
		);
	}
	if (handoff.mode === DesktopHandoffMode.DENIED) {
		return (
			<AuthStep
				title={
					<Trans comment="Title of the browser page after the user cancelled the sign-in request from the app.">
						Sign-in cancelled
					</Trans>
				}
				subtitle={
					<Trans comment="Shown after the user cancelled the sign-in request in the browser. PRODUCT_NAME is the app name, such as Fluxer.">
						Nothing was signed in. Start over to try again.
					</Trans>
				}
				subtitleRole="status"
				focusHeading
				data-flx="auth.flow.handoff-approval-flow.container--8"
			>
				<AuthActions
					primary={
						<Button onClick={retry} data-flx="auth.flow.handoff-approval-flow.button.restart">
							<Trans comment="Button on the browser page after cancelling that goes back to choosing an account.">
								Start over
							</Trans>
						</Button>
					}
					data-flx="auth.flow.handoff-approval-flow.denied-actions"
				/>
			</AuthStep>
		);
	}
	if (handoff.mode === DesktopHandoffMode.ERROR) {
		return (
			<AuthStep
				title={i18n._(SOMETHING_WENT_WRONG_DESCRIPTOR)}
				subtitle={handoff.error ?? null}
				subtitleRole="alert"
				focusHeading
				data-flx="auth.flow.handoff-approval-flow.container--7"
			>
				<AuthActions
					primary={
						<Button onClick={retry} data-flx="auth.flow.handoff-approval-flow.button.retry">
							{i18n._(TRY_AGAIN_DESCRIPTOR)}
						</Button>
					}
					data-flx="auth.flow.handoff-approval-flow.error-actions"
				/>
			</AuthStep>
		);
	}
	return null;
}
