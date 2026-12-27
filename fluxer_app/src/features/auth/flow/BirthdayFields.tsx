// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {
	CHECK_YOUR_DATE_OF_BIRTH_DESCRIPTOR,
	DateOfBirthField,
	ENTER_YOUR_DATE_OF_BIRTH_DESCRIPTOR,
} from '@app/features/auth/flow/DateOfBirthField';
import {isPlausibleDateOfBirthInput, readBackDateOfBirth} from '@app/features/auth/flow/DateOfBirthRules';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';

export const BIRTHDAY_STEP_DESCRIPTOR = msg({
	message: "When's your birthday?",
	comment: 'Heading of the sign-up step where people enter their date of birth.',
});
const BIRTHDAY_STEP_HINT_DESCRIPTOR = msg({
	message: 'This helps keep {productName} age-appropriate.',
	comment: 'Text under the heading of the sign-up date of birth step. productName is the app name, such as Fluxer.',
});
const NEVER_SHOWN_PUBLICLY_DESCRIPTOR = msg({
	message: "We'll never show this publicly.",
	comment:
		'Quiet line under the date of birth fields at sign-up before a full date is typed. Once a date is typed, the date is shown in front of the same sentence.',
});
const DATE_OF_BIRTH_LIVE_READBACK_DESCRIPTOR = msg({
	message: "{label}. We'll never show this publicly.",
	comment:
		'Live read-back under the date of birth fields at sign-up, two short sentences. label is the formatted date, such as March 4, 2001. Do not use a middle dot or other separator symbol.',
});

export interface BirthdayValue {
	readonly month: string;
	readonly day: string;
	readonly year: string;
}

export const EMPTY_BIRTHDAY: BirthdayValue = {month: '', day: '', year: ''};

export function birthdaySubtitle(i18n: I18n): string {
	return i18n._(BIRTHDAY_STEP_HINT_DESCRIPTOR, {productName: RuntimeConfig.productName});
}

export function birthdayProblem(value: BirthdayValue, i18n: I18n): string | null {
	if (!value.year || !value.month || !value.day) return i18n._(ENTER_YOUR_DATE_OF_BIRTH_DESCRIPTOR);
	if (!isPlausibleDateOfBirthInput(value.year, value.month, value.day)) {
		return i18n._(CHECK_YOUR_DATE_OF_BIRTH_DESCRIPTOR);
	}
	return null;
}

export function formatBirthday(value: BirthdayValue): string | null {
	if (!isPlausibleDateOfBirthInput(value.year, value.month, value.day)) return null;
	return `${value.year.padStart(4, '0')}-${value.month.padStart(2, '0')}-${value.day.padStart(2, '0')}`;
}

export function focusFirstBirthdayField(root: ParentNode = document): void {
	root.querySelector<HTMLElement>('fieldset[data-flx="auth.flow.date-of-birth-field.fieldset"] input')?.focus();
}

interface BirthdayFieldsProps {
	readonly value: BirthdayValue;
	readonly error: string | null;
	readonly onChange: (value: BirthdayValue) => void;
	readonly 'data-flx': string;
}

export function BirthdayFields({value, error, onChange, 'data-flx': dataFlx}: BirthdayFieldsProps) {
	const {i18n} = useLingui();
	const readback = readBackDateOfBirth(value.year, value.month, value.day, getFormattingLocale());
	return (
		<DateOfBirthField
			selectedMonth={value.month}
			selectedDay={value.day}
			selectedYear={value.year}
			onMonthChange={(month) => onChange({...value, month})}
			onDayChange={(day) => onChange({...value, day})}
			onYearChange={(year) => onChange({...value, year})}
			error={error ?? undefined}
			hint={
				readback === null
					? i18n._(NEVER_SHOWN_PUBLICLY_DESCRIPTOR)
					: i18n._(DATE_OF_BIRTH_LIVE_READBACK_DESCRIPTOR, {label: readback.label})
			}
			data-flx={`${dataFlx}.field`}
		/>
	);
}
