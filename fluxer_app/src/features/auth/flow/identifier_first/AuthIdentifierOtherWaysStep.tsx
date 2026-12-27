// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthActions, AuthOptionList, AuthOptionRow, AuthStep} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {BACK_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import type {ReactElement, ReactNode} from 'react';

const CHOOSE_HOW_TO_SIGN_IN_DESCRIPTOR = msg({
	message: 'Choose how to sign in',
	comment: 'Heading of the screen that lists other ways to sign in, such as a passkey or another device.',
});
const CHOOSE_HOW_TO_SIGN_IN_HINT_DESCRIPTOR = msg({
	message: 'Pick the option that works for you.',
	comment: 'Text under the heading of the screen that lists other ways to sign in.',
});

export interface AuthSignInOption {
	readonly key: string;
	readonly icon: ReactNode;
	readonly label: ReactNode;
	readonly description?: ReactNode;
	readonly disabled?: boolean;
	readonly onSelect?: () => void;
	readonly link?: ReactElement<Record<string, unknown>>;
}

interface AuthIdentifierOtherWaysStepProps {
	readonly options: ReadonlyArray<AuthSignInOption>;
	readonly onBack: () => void;
}

export function AuthIdentifierOtherWaysStep({options, onBack}: AuthIdentifierOtherWaysStepProps) {
	const {i18n} = useLingui();
	return (
		<AuthStep
			title={i18n._(CHOOSE_HOW_TO_SIGN_IN_DESCRIPTOR)}
			subtitle={i18n._(CHOOSE_HOW_TO_SIGN_IN_HINT_DESCRIPTOR)}
			focusHeading
			data-flx="auth.flow.identifier-first.other-ways-step"
		>
			<AuthOptionList data-flx="auth.flow.identifier-first.other-ways-step.list">
				{options.map((option) => (
					<AuthOptionRow
						key={option.key}
						icon={option.icon}
						label={option.label}
						description={option.description}
						disabled={option.disabled}
						onClick={option.onSelect}
						link={option.link}
						data-flx={`auth.flow.identifier-first.other-ways-step.option.${option.key}`}
					/>
				))}
			</AuthOptionList>
			<AuthActions
				secondary={
					<QuietButton onClick={onBack} data-flx="auth.flow.identifier-first.other-ways-step.back">
						{i18n._(BACK_DESCRIPTOR)}
					</QuietButton>
				}
				data-flx="auth.flow.identifier-first.other-ways-step.actions"
			/>
		</AuthStep>
	);
}
