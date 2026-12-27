// SPDX-License-Identifier: AGPL-3.0-or-later

import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import styles from '@app/features/auth/flow/DateOfBirthField.module.css';
import {
	isClearlyImpossibleDateOfBirthInput,
	isPlausibleDateOfBirthInput,
} from '@app/features/auth/flow/DateOfBirthRules';
import {Combobox} from '@app/features/ui/components/form/FormCombobox';
import {Input} from '@app/features/ui/components/form/FormInput';
import {getCurrentLocale, getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {getDateFieldOrder, getMonthNames} from '@fluxer/date_utils/src/DateIntrospection';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useId, useMemo} from 'react';

const MONTH_DESCRIPTOR = msg({
	message: 'Month',
	comment: 'Short label in the authentication date of birth field. Keep the tone plain and specific.',
});
const DAY_DESCRIPTOR = msg({
	message: 'Day',
	comment: 'Short label in the authentication date of birth field. Keep the tone plain and specific.',
});
const YEAR_DESCRIPTOR = msg({
	message: 'Year',
	comment: 'Short label in the authentication date of birth field. Keep the tone plain and specific.',
});

const MONTH_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Month',
	comment: 'Placeholder in the empty month picker of the date of birth field.',
});
const DAY_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'DD',
	comment: 'Placeholder in the empty day box of the date of birth field. Shows the shape of a two-digit day.',
});
const YEAR_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'YYYY',
	comment: 'Placeholder in the empty year box of the date of birth field. Shows the shape of a four-digit year.',
});

const ENTER_YOUR_REAL_DATE_OF_BIRTH_DESCRIPTOR = msg({
	message: 'Enter your real date of birth.',
	comment: 'Calm error under the date of birth field when the date does not exist or is more than 120 years ago.',
});
const CHECK_THE_YEAR_DESCRIPTOR = msg({
	message: "That date of birth doesn't look right. Check the year.",
	comment:
		'Calm error under the date of birth field when the date is less than 5 years ago, today or in the future, which usually means the wrong year was picked.',
});

export const ENTER_YOUR_DATE_OF_BIRTH_DESCRIPTOR = msg({
	message: 'Enter your date of birth.',
	comment: 'Error under the date of birth fields when a part is missing.',
});
export const CHECK_YOUR_DATE_OF_BIRTH_DESCRIPTOR = msg({
	message: 'Check your date of birth.',
	comment: 'Error under the date of birth fields when the date does not exist or is in the future.',
});

type DateFieldType = 'month' | 'day' | 'year';

function useDateOfBirthError(year: string, month: string, day: string, error: string | undefined): string | undefined {
	const {i18n} = useLingui();
	if (error) return error;
	if (year.length < 4 || !month || !day || isPlausibleDateOfBirthInput(year, month, day)) return undefined;
	if (isClearlyImpossibleDateOfBirthInput(year, month, day)) return i18n._(CHECK_THE_YEAR_DESCRIPTOR);
	return i18n._(ENTER_YOUR_REAL_DATE_OF_BIRTH_DESCRIPTOR);
}

interface DateOfBirthFieldProps {
	selectedMonth: string;
	selectedDay: string;
	selectedYear: string;
	onMonthChange: (month: string) => void;
	onDayChange: (day: string) => void;
	onYearChange: (year: string) => void;
	error?: string;
	hint?: React.ReactNode;
}

function digitsOnly(value: string, maxLength: number): string {
	return value.replace(/\D/g, '').slice(0, maxLength);
}

export const DateOfBirthField = observer(function DateOfBirthField({
	selectedMonth,
	selectedDay,
	selectedYear,
	onMonthChange,
	onDayChange,
	onYearChange,
	error: externalError,
	hint,
}: DateOfBirthFieldProps) {
	const {i18n} = useLingui();
	const fieldId = useId();
	const error = useDateOfBirthError(selectedYear, selectedMonth, selectedDay, externalError);
	const errorId = `${fieldId}-error`;
	const locale = getCurrentLocale();
	const formattingLocale = getFormattingLocale();
	const fieldOrder = useMemo(() => getDateFieldOrder(formattingLocale), [formattingLocale]);
	const months = useMemo(() => {
		const monthNames = getMonthNames(locale);
		return Array.from({length: 12}, (_, index) => ({value: String(index + 1), label: monthNames[index]}));
	}, [locale]);
	const hintId = `${fieldId}-hint`;
	const showHint = !error && hint != null;
	const describedBy = error ? errorId : undefined;
	const allFilled = selectedMonth !== '' && selectedDay !== '' && selectedYear !== '';
	const partInvalid = (part: string) => (error ? allFilled || part === '' : false);
	const fieldComponents: Record<DateFieldType, React.ReactElement> = {
		month: (
			<div key="month" className={styles.monthField} data-flx="auth.flow.date-of-birth-field.month-field">
				<Combobox
					id={`${fieldId}-month`}
					label={i18n._(MONTH_DESCRIPTOR)}
					placeholder={i18n._(MONTH_PLACEHOLDER_DESCRIPTOR)}
					invalid={partInvalid(selectedMonth)}
					options={months}
					value={selectedMonth}
					onChange={onMonthChange}
					tabIndex={0}
					blurInputOnSelect={false}
					openMenuOnFocus={false}
					closeMenuOnSelect={true}
					autoSelectExactMatch={true}
					data-flx="auth.flow.date-of-birth-field.select.month-change"
				/>
			</div>
		),
		day: (
			<div key="day" className={styles.dayField} data-flx="auth.flow.date-of-birth-field.day-field">
				<Input
					id={`${fieldId}-day`}
					name="birth_day"
					type="text"
					inputMode="numeric"
					autoComplete="off"
					maxLength={2}
					label={i18n._(DAY_DESCRIPTOR)}
					placeholder={i18n._(DAY_PLACEHOLDER_DESCRIPTOR)}
					value={selectedDay}
					onChange={(event) => onDayChange(digitsOnly(event.target.value, 2))}
					aria-describedby={describedBy}
					aria-invalid={partInvalid(selectedDay) ? true : undefined}
					data-flx="auth.flow.date-of-birth-field.input.day"
				/>
			</div>
		),
		year: (
			<div key="year" className={styles.yearField} data-flx="auth.flow.date-of-birth-field.year-field">
				<Input
					id={`${fieldId}-year`}
					name="birth_year"
					type="text"
					inputMode="numeric"
					autoComplete="off"
					maxLength={4}
					label={i18n._(YEAR_DESCRIPTOR)}
					placeholder={i18n._(YEAR_PLACEHOLDER_DESCRIPTOR)}
					value={selectedYear}
					onChange={(event) => onYearChange(digitsOnly(event.target.value, 4))}
					aria-describedby={describedBy}
					aria-invalid={partInvalid(selectedYear) ? true : undefined}
					data-flx="auth.flow.date-of-birth-field.input.year"
				/>
			</div>
		),
	};
	const orderedFields = fieldOrder.map((fieldType) => fieldComponents[fieldType]);
	return (
		<fieldset
			className={styles.fieldset}
			aria-describedby={describedBy ?? (showHint ? hintId : undefined)}
			data-flx="auth.flow.date-of-birth-field.fieldset"
		>
			<legend className={styles.legend} data-flx="auth.flow.date-of-birth-field.legend">
				<Trans>Date of birth</Trans>
			</legend>
			<div className={styles.inputsContainer} data-flx="auth.flow.date-of-birth-field.inputs-container">
				<div className={styles.fieldsRow} data-flx="auth.flow.date-of-birth-field.fields-row">
					{orderedFields}
				</div>
				{error && (
					<span
						id={errorId}
						className={styles.errorText}
						role="alert"
						data-flx="auth.flow.date-of-birth-field.error-text"
					>
						{error}
					</span>
				)}
				{showHint ? (
					<p id={hintId} className={sharedStyles.fieldHint} role="status" data-flx="auth.flow.date-of-birth-field.hint">
						{hint}
					</p>
				) : null}
			</div>
		</fieldset>
	);
});
