// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthActions, AuthStep, type AuthStepDirection} from '@app/features/auth/flow/AuthStep';
import {
	BIRTHDAY_STEP_DESCRIPTOR,
	BirthdayFields,
	type BirthdayValue,
	birthdayProblem,
	birthdaySubtitle,
	focusFirstBirthdayField,
} from '@app/features/auth/flow/BirthdayFields';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {BACK_DESCRIPTOR, NEXT_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import {useLingui} from '@lingui/react/macro';
import {type ReactNode, useRef, useState} from 'react';

interface AuthIdentifierBirthdayStepProps {
	readonly value: BirthdayValue;
	readonly onChange: (value: BirthdayValue) => void;
	readonly chip: ReactNode;
	readonly progress: {readonly current: number; readonly total: number};
	readonly direction: AuthStepDirection;
	readonly submitting: boolean;
	readonly rateLimitNotice: string | null;
	readonly status: ReactNode;
	readonly onBack: () => void;
	readonly onContinue: () => void;
	readonly 'data-flx': string;
}

export function AuthIdentifierBirthdayStep({
	value,
	onChange,
	chip,
	progress,
	direction,
	submitting,
	rateLimitNotice,
	status,
	onBack,
	onContinue,
	'data-flx': dataFlx,
}: AuthIdentifierBirthdayStepProps) {
	const {i18n} = useLingui();
	const formRef = useRef<HTMLFormElement | null>(null);
	const [error, setError] = useState<string | null>(null);
	return (
		<AuthStep
			title={i18n._(BIRTHDAY_STEP_DESCRIPTOR)}
			subtitle={birthdaySubtitle(i18n)}
			progress={progress}
			chip={chip}
			direction={direction}
			data-flx={dataFlx}
		>
			<form
				ref={formRef}
				onSubmit={(event) => {
					event.preventDefault();
					if (submitting) return;
					const problem = birthdayProblem(value, i18n);
					if (problem !== null) {
						setError(problem);
						if (formRef.current !== null) focusFirstBirthdayField(formRef.current);
						return;
					}
					if (rateLimitNotice !== null) return;
					onContinue();
				}}
				noValidate
				data-flx={`${dataFlx}.form`}
			>
				<BirthdayFields
					value={value}
					error={error}
					onChange={(next) => {
						setError(null);
						onChange(next);
					}}
					data-flx={`${dataFlx}.birthday`}
				/>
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
}
