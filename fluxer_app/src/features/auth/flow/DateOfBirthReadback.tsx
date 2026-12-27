// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthPageStyles.module.css';
import type {DateOfBirthReadbackValue} from '@app/features/auth/flow/DateOfBirthRules';
import {Button, ButtonVariant} from '@app/features/ui/button/Button';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {useEffect, useRef} from 'react';

const THATS_RIGHT_DESCRIPTOR = msg({
	message: "That's right",
	comment: 'Button that confirms the date of birth shown above it is correct.',
});
const CHANGE_DESCRIPTOR = msg({
	message: 'Change',
	comment: 'Button that goes back to the date of birth fields to fix the date shown above it.',
});

interface DateOfBirthReadbackProps {
	readonly value: DateOfBirthReadbackValue;
	readonly submitting: boolean;
	readonly confirmType: 'submit' | 'button';
	readonly onConfirm?: () => void;
	readonly onChange: () => void;
	readonly 'data-flx': string;
}

export function DateOfBirthReadback({
	value,
	submitting,
	confirmType,
	onConfirm,
	onChange,
	'data-flx': dataFlx,
}: DateOfBirthReadbackProps) {
	const {i18n} = useLingui();
	const textRef = useRef<HTMLParagraphElement | null>(null);
	useEffect(() => {
		textRef.current?.focus();
	}, []);
	const {label, age} = value;
	return (
		<div className={styles.formStatusActions} data-flx={dataFlx}>
			<FocusRing data-flx={`${dataFlx}.text.focus-ring`}>
				<p ref={textRef} className={styles.formStatus} tabIndex={-1} dir="auto" data-flx={`${dataFlx}.text`}>
					<Trans comment="Read-back of the date of birth before it is saved. label is the formatted date, such as March 4, 2001. age is a whole number of years.">
						You entered <b data-flx="auth.flow.date-of-birth-readback.b">{label}</b>. That makes you{' '}
						<b data-flx="auth.flow.date-of-birth-readback.b--2">{age}</b>.
					</Trans>
				</p>
			</FocusRing>
			<Button
				type={confirmType}
				fitContainer
				className={styles.authAction}
				submitting={submitting}
				onClick={onConfirm}
				data-flx={`${dataFlx}.confirm`}
			>
				{i18n._(THATS_RIGHT_DESCRIPTOR)}
			</Button>
			<Button
				fitContainer
				variant={ButtonVariant.SECONDARY}
				className={styles.authAction}
				disabled={submitting}
				onClick={onChange}
				data-flx={`${dataFlx}.change`}
			>
				{i18n._(CHANGE_DESCRIPTOR)}
			</Button>
		</div>
	);
}
