// SPDX-License-Identifier: AGPL-3.0-or-later

import {useMergeRefs} from '@app/features/app/hooks/useMergeRefs';
import styles from '@app/features/auth/flow/AuthStep.module.css';
import {EMAIL_CODE_LENGTH, normalizeEmailCode} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {VERIFICATION_CODE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {WarningCircleIcon} from '@phosphor-icons/react';
import clsx from 'clsx';
import {Fragment, useEffect, useEffectEvent, useId, useLayoutEffect, useRef, useState} from 'react';

interface EmailCodeFieldProps {
	readonly value: string;
	readonly error?: string | null;
	readonly disabled?: boolean;
	readonly label?: string;
	readonly onChange: (value: string) => void;
	readonly onComplete?: (code: string) => void;
	readonly onReset?: () => void;
	readonly inputRef?: React.Ref<HTMLInputElement>;
	readonly describedBy?: string;
	readonly length?: number;
	readonly alphanumeric?: boolean;
}

function normalizeCode(value: string, length: number, alphanumeric: boolean): string {
	if (!alphanumeric) return normalizeEmailCode(value).slice(0, length);
	return value
		.toUpperCase()
		.replace(/[^A-Z0-9]/g, '')
		.slice(0, length);
}

export function EmailCodeField({
	value,
	error,
	disabled,
	label,
	onChange,
	onComplete,
	onReset,
	inputRef,
	describedBy,
	length = EMAIL_CODE_LENGTH,
	alphanumeric = false,
}: EmailCodeFieldProps) {
	const groupBreak = length / 2;
	const {i18n} = useLingui();
	const id = useId();
	const errorId = `${id}-error`;
	const fieldRef = useRef<HTMLInputElement | null>(null);
	const mergedRef = useMergeRefs([fieldRef, inputRef]);
	const wasDisabledRef = useRef(disabled === true);
	const resetPendingRef = useRef(false);
	const hadErrorRef = useRef(Boolean(error));
	const valueRef = useRef(value);
	const [allSelected, setAllSelected] = useState(false);
	const trackSelection = () => {
		const field = fieldRef.current;
		if (field === null) return;
		const end = field.value.length;
		setAllSelected(end > 0 && field.selectionStart === 0 && field.selectionEnd === end);
	};
	useEffect(() => {
		const hadError = hadErrorRef.current;
		hadErrorRef.current = Boolean(error);
		if (error && !hadError && value.length === length) resetPendingRef.current = true;
		const wasDisabled = wasDisabledRef.current;
		wasDisabledRef.current = disabled === true;
		if (disabled) return;
		if (resetPendingRef.current) {
			resetPendingRef.current = false;
			onReset?.();
			fieldRef.current?.focus();
			return;
		}
		const focusLost = document.activeElement === null || document.activeElement === document.body;
		if (wasDisabled && (error || focusLost)) fieldRef.current?.focus();
	}, [disabled, error, length, onReset, value]);
	useLayoutEffect(() => {
		valueRef.current = value;
	}, [value]);
	useEffect(() => {
		fieldRef.current?.focus({preventScroll: true});
	}, []);
	const handleChange = (raw: string) => {
		const next = normalizeCode(raw, length, alphanumeric);
		if (next === valueRef.current) return;
		valueRef.current = next;
		onChange(next);
		if (next.length === length) onComplete?.(next);
	};
	const readField = useEffectEvent(() => {
		const field = fieldRef.current;
		if (field !== null) handleChange(field.value);
	});
	useEffect(() => {
		const field = fieldRef.current;
		if (field === null) return;
		const listener = () => readField();
		field.addEventListener('input', listener);
		field.addEventListener('change', listener);
		return () => {
			field.removeEventListener('input', listener);
			field.removeEventListener('change', listener);
		};
	}, []);
	const keepCaretAtEnd = () => {
		const field = fieldRef.current;
		if (field === null) return;
		const end = field.value.length;
		if (end > 0 && field.selectionStart === 0 && field.selectionEnd === end) return;
		if (field.selectionStart !== end || field.selectionEnd !== end) field.setSelectionRange(end, end);
		trackSelection();
	};
	const activeIndex = allSelected ? -1 : Math.min(value.length, length - 1);
	const describedByIds = [describedBy, error ? errorId : null].filter(Boolean).join(' ') || undefined;
	return (
		<div className={styles.codeField} data-flx="auth.flow.email-code-field">
			<label htmlFor={id} className={styles.codeLabel} data-flx="auth.flow.email-code-field.label">
				{label ?? i18n._(VERIFICATION_CODE_DESCRIPTOR)}
			</label>
			<div
				className={clsx(
					styles.codeBoxes,
					error && styles.codeBoxesError,
					disabled && styles.codeBoxesDisabled,
					allSelected && styles.codeBoxesSelected,
				)}
				data-flx="auth.flow.email-code-field.boxes"
			>
				<input
					ref={mergedRef}
					id={id}
					name="code"
					type="text"
					inputMode={alphanumeric ? 'text' : 'numeric'}
					pattern={alphanumeric ? undefined : '[0-9]*'}
					autoComplete="one-time-code"
					autoCapitalize={alphanumeric ? 'characters' : 'none'}
					autoCorrect="off"
					enterKeyHint="done"
					spellCheck={false}
					data-step-focus="true"
					required
					disabled={disabled}
					value={value}
					onChange={(event) => handleChange(event.target.value)}
					onSelect={keepCaretAtEnd}
					onFocus={keepCaretAtEnd}
					onBlur={(event) => {
						setAllSelected(false);
						handleChange(event.target.value);
					}}
					aria-invalid={error ? true : undefined}
					aria-describedby={describedByIds}
					className={styles.codeInput}
					data-flx="auth.flow.email-code-field.input"
				/>
				{Array.from({length}, (_, index) => (
					<Fragment key={index}>
						{index === groupBreak ? (
							<span className={styles.codeGap} aria-hidden="true" data-flx="auth.flow.email-code-field.gap" />
						) : null}
						<span
							aria-hidden="true"
							className={clsx(styles.codeBox, index === activeIndex && styles.codeBoxActive)}
							data-flx="auth.flow.email-code-field.box"
						>
							{value.charAt(index) ||
								(index === activeIndex && value.length < length ? (
									<span className={styles.codeBoxCaret} data-flx="auth.flow.email-code-field.caret" />
								) : null)}
						</span>
					</Fragment>
				))}
			</div>
			{error ? (
				<p id={errorId} className={styles.fieldError} role="alert" data-flx="auth.flow.email-code-field.error">
					<WarningCircleIcon weight="fill" aria-hidden="true" data-flx="auth.flow.email-code-field.error-icon" />
					<span data-flx="auth.flow.email-code-field.error-text">{error}</span>
				</p>
			) : null}
		</div>
	);
}
