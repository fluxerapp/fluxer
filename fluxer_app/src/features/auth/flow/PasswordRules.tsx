// SPDX-License-Identifier: AGPL-3.0-or-later

import stepStyles from '@app/features/auth/flow/AuthStep.module.css';
import {failureValidationErrors} from '@app/features/platform/utils/ResponseInspection';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {normalizeString} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {PASSWORD_MAX_LENGTH, PASSWORD_MIN_LENGTH} from '@fluxer/schema/src/primitives/UserValidators';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon, CircleIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';

const RULE_MET_DESCRIPTOR = msg({
	message: 'Done:',
	comment: 'Read out by screen readers before a password rule that the typed password meets.',
});
const RULE_NOT_MET_DESCRIPTOR = msg({
	message: 'Not yet:',
	comment: 'Read out by screen readers before a password rule that the typed password does not meet yet.',
});

export const PASSWORD_TOO_SHORT_DESCRIPTOR = msg({
	message: 'Use at least {count} characters.',
	comment: 'Error under a new password field when the password is too short. count is the minimum length.',
});
export const PASSWORD_TOO_LONG_DESCRIPTOR = msg({
	message: 'Use at most {count} characters.',
	comment: 'Error under a new password field when the password is too long. count is the maximum length.',
});

export const PASSWORD_RULES_ATTRIBUTE = `minlength: ${PASSWORD_MIN_LENGTH}; maxlength: ${PASSWORD_MAX_LENGTH};`;

export function passwordLength(value: string): number {
	return normalizeString(value).length;
}

export function passwordMeetsLengthRules(value: string): boolean {
	const length = passwordLength(value);
	return length >= PASSWORD_MIN_LENGTH && length <= PASSWORD_MAX_LENGTH;
}

interface PasswordRulesProps {
	readonly id: string;
	readonly value: string;
	readonly 'data-flx': string;
}

export function PasswordRules({id, value, 'data-flx': dataFlx}: PasswordRulesProps) {
	const {i18n} = useLingui();
	const length = passwordLength(value);
	const longEnough = length >= PASSWORD_MIN_LENGTH;
	const tooLong = length > PASSWORD_MAX_LENGTH;
	const met = longEnough && !tooLong;
	const RuleIcon = met ? CheckIcon : CircleIcon;
	return (
		<p id={id} className={stepStyles.ruleNote} data-flx={dataFlx}>
			<span
				className={clsx(stepStyles.ruleLine, met && stepStyles.ruleMetText, tooLong && stepStyles.ruleBadText)}
				data-flx={`${dataFlx}.length`}
			>
				<RuleIcon weight="bold" className={stepStyles.ruleIcon} aria-hidden="true" data-flx={`${dataFlx}.icon`} />
				<span data-flx={`${dataFlx}.length.text`}>
					<span className={stepStyles.visuallyHidden} data-flx={`${dataFlx}.length.state`}>
						{i18n._(met ? RULE_MET_DESCRIPTOR : RULE_NOT_MET_DESCRIPTOR)}{' '}
					</span>
					<span data-flx={`${dataFlx}.length.rule`}>
						{tooLong
							? i18n._(PASSWORD_TOO_LONG_DESCRIPTOR, {count: PASSWORD_MAX_LENGTH})
							: i18n._(PASSWORD_TOO_SHORT_DESCRIPTOR, {count: PASSWORD_MIN_LENGTH})}
					</span>
				</span>
			</span>
		</p>
	);
}

const BREACHED_PASSWORD_DESCRIPTOR = msg({
	message: 'This password was in a data breach. Pick another.',
	comment: 'Error under a new password field when the password was found in a known data breach.',
});

export function describePasswordRejection(error: unknown, i18n: I18n): string | null {
	const fault = failureValidationErrors(error)?.find((candidate) => candidate.path === 'password');
	if (fault === undefined) return null;
	if (fault.code === ValidationErrorCodes.PASSWORD_IS_TOO_COMMON) return i18n._(BREACHED_PASSWORD_DESCRIPTOR);
	return fault.message;
}
