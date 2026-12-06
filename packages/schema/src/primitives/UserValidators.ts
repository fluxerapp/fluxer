// SPDX-License-Identifier: AGPL-3.0-or-later

import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {
	MAX_STRING_PROCESSING_LENGTH,
	normalizeString,
	normalizeWhitespace,
	removeStandaloneSurrogates,
	stripInvisibles,
	stripVariationSelectors,
	withOpenApiType,
	withStringLengthRangeValidation,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const EMAIL_LOCAL_REGEX = /^[a-zA-Z0-9.!#$%&'*+/=?^_`{|}~-]+$/;
const DISCRIMINATOR_REGEX = /^\d{1,4}$/;
const FLUXER_TAG_REGEX = /^[a-zA-Z0-9_]+$/;
const STAFF_ROLE_WORDS = new Set([
	'support',
	'staff',
	'team',
	'admin',
	'admins',
	'administrator',
	'moderator',
	'moderation',
	'safety',
	'security',
	'trust',
	'helpdesk',
	'agent',
	'employee',
]);
const STAFF_ROLE_LINKS = new Set(['at', 'of', 'from', 'for']);

function brandSkeleton(word: string): string {
	return word
		.normalize('NFKD')
		.replace(/\p{M}/gu, '')
		.replace(/[1i|!]/g, 'l')
		.replace(/0/g, 'o');
}

function brandWord(word: string): boolean {
	return brandSkeleton(word) === 'fluxer';
}

function claimsFluxerStaffRole(value: string): boolean {
	const words = value
		.normalize('NFKC')
		.toLowerCase()
		.split(/[^\p{L}\p{N}]+/u)
		.filter((word) => word.length > 0);
	return words.some((word, index) => {
		if (brandWord(word)) {
			const next = words[index + 1] === 'official' ? words[index + 2] : words[index + 1];
			return next !== undefined && STAFF_ROLE_WORDS.has(next);
		}
		if (word.length > 6 && brandWord(word.slice(0, 6))) {
			return STAFF_ROLE_WORDS.has(word.slice(6));
		}
		if (!STAFF_ROLE_WORDS.has(word) || word === 'team') {
			return false;
		}
		const after = STAFF_ROLE_LINKS.has(words[index + 1] ?? '') ? words[index + 2] : words[index + 1];
		return after !== undefined && brandWord(after);
	});
}

function sanitizeUsername(value: string): string {
	if (value.length > MAX_STRING_PROCESSING_LENGTH) {
		throw new Error(ValidationErrorCodes.STRING_LENGTH_INVALID);
	}
	let s = normalizeString(value);
	s = removeStandaloneSurrogates(s);
	s = stripInvisibles(s);
	s = stripVariationSelectors(s);
	s = normalizeWhitespace(s);
	return s;
}

export const EmailType = withOpenApiType(
	z
		.string()
		.overwrite(normalizeString)
		.pipe(
			withStringLengthRangeValidation(
				z.email(ValidationErrorCodes.INVALID_EMAIL_FORMAT),
				1,
				254,
				ValidationErrorCodes.EMAIL_LENGTH_INVALID,
			),
		)
		.refine((value: string) => {
			const atIndex = value.indexOf('@');
			if (atIndex === -1) return false;
			const local = value.slice(0, atIndex);
			return EMAIL_LOCAL_REGEX.test(local);
		}, ValidationErrorCodes.INVALID_EMAIL_LOCAL_PART),
	'EmailType',
);

const EMAIL_BLOCKLIST_DOMAIN_REGEX =
	/^@[a-zA-Z0-9]([a-zA-Z0-9-]*[a-zA-Z0-9])?(\.[a-zA-Z0-9]([a-zA-Z0-9-]*[a-zA-Z0-9])?)+$/;

export const EmailBlocklistEntryType = withOpenApiType(
	z
		.string()
		.overwrite(normalizeString)
		.refine(
			(value: string) =>
				EMAIL_BLOCKLIST_DOMAIN_REGEX.test(value) ? value.length <= 254 : EmailType.safeParse(value).success,
			ValidationErrorCodes.INVALID_EMAIL_FORMAT,
		),
	'EmailBlocklistEntryType',
);
export const DiscriminatorType = withOpenApiType(
	z
		.union([z.string(), z.number()])
		.transform((value) => String(value))
		.pipe(z.string().regex(DISCRIMINATOR_REGEX, ValidationErrorCodes.DISCRIMINATOR_INVALID_FORMAT))
		.transform((value) => {
			return Number.parseInt(value, 10);
		}),
	'DiscriminatorType',
);
export const UsernameType = withOpenApiType(
	z
		.string()
		.trim()
		.pipe(withStringLengthRangeValidation(z.string(), 1, 32, ValidationErrorCodes.USERNAME_LENGTH_INVALID))
		.refine((value) => FLUXER_TAG_REGEX.test(value), ValidationErrorCodes.USERNAME_INVALID_CHARACTERS)
		.refine((value) => {
			const lowerValue = value.toLowerCase();
			return lowerValue !== 'everyone' && lowerValue !== 'here';
		}, ValidationErrorCodes.USERNAME_RESERVED_VALUE)
		.refine((value) => {
			const lowerValue = value.toLowerCase();
			return !lowerValue.includes('fluxer') && !lowerValue.includes('system message');
		}, ValidationErrorCodes.USERNAME_CANNOT_CONTAIN_RESERVED_TERMS),
	'UsernameType',
);
export const GlobalNameType = z
	.string()
	.superRefine((value, ctx) => {
		if (value.length > MAX_STRING_PROCESSING_LENGTH) {
			ctx.addIssue({
				code: 'custom',
				message: ValidationErrorCodes.GLOBAL_NAME_LENGTH_INVALID,
				params: {min: 1, max: 32},
			});
			return z.NEVER;
		}
	})
	.transform(sanitizeUsername)
	.pipe(withStringLengthRangeValidation(z.string(), 1, 32, ValidationErrorCodes.GLOBAL_NAME_LENGTH_INVALID))
	.refine((value) => {
		const lowerValue = value.toLowerCase();
		return lowerValue !== 'everyone' && lowerValue !== 'here';
	}, ValidationErrorCodes.GLOBAL_NAME_RESERVED_VALUE)
	.refine((value) => {
		const lowerValue = value.toLowerCase();
		return !lowerValue.includes('system message') && !claimsFluxerStaffRole(value);
	}, ValidationErrorCodes.GLOBAL_NAME_CANNOT_CONTAIN_RESERVED_TERMS);
export const PasswordType = withOpenApiType(
	z
		.string()
		.overwrite(normalizeString)
		.pipe(withStringLengthRangeValidation(z.string(), 8, 256, ValidationErrorCodes.PASSWORD_LENGTH_INVALID)),
	'PasswordType',
);
export const WebhookNameType = z
	.string()
	.overwrite(normalizeString)
	.pipe(withStringLengthRangeValidation(z.string(), 1, 80, ValidationErrorCodes.WEBHOOK_NAME_LENGTH_INVALID));
