// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';

const AGE_BLOCKED_TITLE_DESCRIPTOR = msg({
	message: "You can't use {productName} yet",
	comment:
		'Heading shown after someone enters a date of birth below the minimum age. Calm and neutral. productName is the app name.',
});
export const AGE_BLOCKED_BODY_DESCRIPTOR = msg({
	message: 'You need to be a little older to have an account.',
	comment:
		'Text shown instead of account creation for a day after someone entered a date of birth below the minimum age.',
});
const AGE_BLOCKED_DELETION_DESCRIPTOR = msg({
	message:
		"You need to be a little older to have an account. We've signed you out, and this account and the date you entered will be deleted.",
	comment:
		'Text under the heading shown right after someone enters a date of birth below the minimum age. Calm and neutral.',
});

const SIGN_IN_TO_EXISTING_ACCOUNT_DESCRIPTOR = msg({
	message: 'Sign in to an existing account',
	comment: 'Button under the age notice that goes to sign-in for an account that already exists.',
});

export function AgeBlockedNotice({accountDeleted = false, onSignIn}: {accountDeleted?: boolean; onSignIn: () => void}) {
	const {i18n} = useLingui();
	return (
		<AuthStep
			title={i18n._(AGE_BLOCKED_TITLE_DESCRIPTOR, {productName: RuntimeConfig.productName})}
			subtitle={i18n._(accountDeleted ? AGE_BLOCKED_DELETION_DESCRIPTOR : AGE_BLOCKED_BODY_DESCRIPTOR)}
			subtitleRole="status"
			focusHeading
			data-flx="auth.age-blocked-notice"
		>
			<AuthActions
				primary={
					<Button onClick={onSignIn} data-flx="auth.age-blocked-notice.sign-in">
						{i18n._(SIGN_IN_TO_EXISTING_ACCOUNT_DESCRIPTOR)}
					</Button>
				}
				data-flx="auth.age-blocked-notice.actions"
			/>
		</AuthStep>
	);
}
