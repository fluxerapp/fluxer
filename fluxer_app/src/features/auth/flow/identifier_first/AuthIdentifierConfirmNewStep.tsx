// SPDX-License-Identifier: AGPL-3.0-or-later

import {AccountChip, AuthActions, AuthStep, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {suggestEmailCorrection} from '@app/features/auth/flow/EmailTypoSuggestion';
import type {IdentifierStep} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {BACK_DESCRIPTOR, CREATE_ACCOUNT_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {type ReactNode, useMemo} from 'react';

const CREATE_ACCOUNT_QUESTION_DESCRIPTOR = msg({
	message: 'Create a {productName} account?',
	comment:
		'Heading of the step shown after someone types an email that no account uses yet. Nothing is created yet. productName is the app name, such as Fluxer.',
});
const NO_ACCOUNT_YET_DESCRIPTOR = msg({
	message: 'No account uses this email yet. It only takes a minute to set one up.',
	comment: 'Text under the heading of the new account step, shown after someone types an email that no account uses.',
});
const NO_ACCOUNT_YET_APPROVAL_DESCRIPTOR = msg({
	message: 'No account uses this email yet. An admin approves new accounts before you can sign in.',
	comment:
		'Text under the heading of the new account step on a server where an admin must approve each new account before it can be used.',
});

interface AuthIdentifierConfirmNewStepProps {
	readonly step: Extract<IdentifierStep, {kind: 'confirm_new'}>;
	readonly productName: string;
	readonly suggestionAllowed: boolean;
	readonly approvalRequired: boolean;
	readonly submitting: boolean;
	readonly rateLimitNotice: string | null;
	readonly status: ReactNode;
	readonly onCreate: () => void;
	readonly onUseSuggestion: (suggestion: string) => void;
	readonly onChangeEmail: () => void;
	readonly 'data-flx': string;
}

export function AuthIdentifierConfirmNewStep({
	step,
	productName,
	suggestionAllowed,
	approvalRequired,
	submitting,
	rateLimitNotice,
	status,
	onCreate,
	onUseSuggestion,
	onChangeEmail,
	'data-flx': dataFlx,
}: AuthIdentifierConfirmNewStepProps) {
	const {i18n} = useLingui();
	const suggestion = useMemo(
		() => (suggestionAllowed ? suggestEmailCorrection(step.email) : null),
		[step.email, suggestionAllowed],
	);
	const create = () => {
		if (rateLimitNotice !== null) return;
		onCreate();
	};
	return (
		<AuthStep
			title={i18n._(CREATE_ACCOUNT_QUESTION_DESCRIPTOR, {productName})}
			subtitle={i18n._(approvalRequired ? NO_ACCOUNT_YET_APPROVAL_DESCRIPTOR : NO_ACCOUNT_YET_DESCRIPTOR)}
			chip={<AccountChip email={step.email} onChange={onChangeEmail} data-flx={`${dataFlx}.chip`} />}
			focusHeading
			data-flx={dataFlx}
		>
			{suggestion === null ? null : (
				<p className={authStepStyles.suggestion} dir="auto" data-flx={`${dataFlx}.suggestion`}>
					<Trans comment="Line on the new account step when the typed email looks like a typo. suggestion is the corrected address. Pressing it switches to that address.">
						Did you mean{' '}
						<QuietButton
							inline
							disabled={submitting}
							onClick={() => onUseSuggestion(suggestion)}
							data-flx={`${dataFlx}.suggestion.use`}
						>
							<bdi data-flx={`${dataFlx}.suggestion.value`}>{suggestion}</bdi>
						</QuietButton>
						?
					</Trans>
				</p>
			)}
			{status}
			<AuthActions
				primary={
					<Button
						submitting={submitting}
						disabled={rateLimitNotice !== null}
						onClick={create}
						data-flx={`${dataFlx}.create`}
					>
						{i18n._(CREATE_ACCOUNT_DESCRIPTOR)}
					</Button>
				}
				secondary={
					<QuietButton onClick={onChangeEmail} data-flx={`${dataFlx}.change-email`}>
						{i18n._(BACK_DESCRIPTOR)}
					</QuietButton>
				}
				data-flx={`${dataFlx}.actions`}
			/>
		</AuthStep>
	);
}
