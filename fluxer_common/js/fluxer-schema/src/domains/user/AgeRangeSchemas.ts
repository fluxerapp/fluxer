// SPDX-License-Identifier: AGPL-3.0-or-later

import {AttestedAgeFloors} from '@fluxer/constants/src/AgeRangeConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {withBase64Binary} from '@fluxer/schema/src/primitives/Base64BinaryFields';
import {base64LengthForBytes, isValidBase64} from '@fluxer/schema/src/primitives/FileValidators';
import {createNamedStringLiteralUnion} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const KEY_ID_BYTES = 32;
const CHALLENGE_BYTES = 32;
const ATTESTATION_MAX_BYTES = 16 * 1024;
const ASSERTION_MAX_BYTES = 4 * 1024;
const CLIENT_DATA_MAX_BYTES = 1024;
const PACKAGE_NAME_MAX_LENGTH = 255;
const TOKEN_MAX_LENGTH = 16 * 1024;

const BASE64URL_REGEX = /^[A-Za-z0-9_-]+$/;
const ANDROID_PACKAGE_NAME_REGEX = /^[A-Za-z][A-Za-z0-9_]*(\.[A-Za-z][A-Za-z0-9_]*)+$/;
const TOKEN_REGEX = /^[\x21\x23-\x5b\x5d-\x7e]+$/;

function decodedBase64Length(value: string): number {
	const padding = value.length - value.replace(/=+$/, '').length;
	return (value.length / 4) * 3 - padding;
}

function base64BytesType(minBytes: number, maxBytes: number) {
	const minLength = base64LengthForBytes(minBytes);
	const maxLength = base64LengthForBytes(maxBytes);
	return withBase64Binary(
		z
			.string()
			.superRefine((value, ctx) => {
				if (value.length < minLength || value.length > maxLength) {
					ctx.addIssue({
						code: 'custom',
						message: ValidationErrorCodes.BASE64_LENGTH_INVALID,
						params: {min: minLength, maxLength},
					});
					return;
				}
				if (!isValidBase64(value)) {
					ctx.addIssue({code: 'custom', message: ValidationErrorCodes.INVALID_BASE64_FORMAT});
					return;
				}
				const bytes = decodedBase64Length(value);
				if (bytes < minBytes || bytes > maxBytes) {
					ctx.addIssue({
						code: 'custom',
						message: ValidationErrorCodes.BASE64_LENGTH_INVALID,
						params: {min: minLength, maxLength},
					});
				}
			})
			.meta({minLength, maxLength}),
	);
}

const CHALLENGE_LENGTH = Math.ceil((CHALLENGE_BYTES * 4) / 3);

const ChallengeType = z
	.string()
	.superRefine((value, ctx) => {
		if (value.length !== CHALLENGE_LENGTH || !BASE64URL_REGEX.test(value)) {
			ctx.addIssue({code: 'custom', message: ValidationErrorCodes.INVALID_BASE64_FORMAT});
		}
	})
	.meta({minLength: CHALLENGE_LENGTH, maxLength: CHALLENGE_LENGTH});

const KeyIdType = base64BytesType(KEY_ID_BYTES, KEY_ID_BYTES);

const ChallengePurposeSchema = createNamedStringLiteralUnion([
	['attest', 'ATTEST'],
	['assert', 'ASSERT'],
]);

export const AttestedAgeFloorSchema = z.literal(AttestedAgeFloors.ADULT);

export const AppAttestChallengeRequest = z.object({
	purpose: ChallengePurposeSchema,
});

export const AppAttestChallengeResponse = z.object({
	challenge: z.string(),
	expires_at: z.iso.datetime(),
});

export const AppAttestKeyRegisterRequest = z.object({
	key_id: KeyIdType,
	attestation: base64BytesType(1, ATTESTATION_MAX_BYTES),
	challenge: ChallengeType,
});

export const AgeRangeSubmitRequest = z.object({
	key_id: KeyIdType,
	assertion: base64BytesType(1, ASSERTION_MAX_BYTES),
	client_data: base64BytesType(1, CLIENT_DATA_MAX_BYTES),
});

export const AgeRangeSubmitResponse = z.object({
	age_floor: AttestedAgeFloorSchema,
});

export const PlayIntegrityAgeSubmitRequest = z.object({
	package_name: z.string().max(PACKAGE_NAME_MAX_LENGTH).regex(ANDROID_PACKAGE_NAME_REGEX),
	integrity_token: z.string().min(1).max(TOKEN_MAX_LENGTH).regex(TOKEN_REGEX),
	client_data: base64BytesType(1, CLIENT_DATA_MAX_BYTES),
});
