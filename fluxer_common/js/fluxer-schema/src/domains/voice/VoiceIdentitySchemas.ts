// SPDX-License-Identifier: AGPL-3.0-or-later

import {createStringType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const DAVE_PUBLIC_KEY_CDN_DATA_MAX_LENGTH = 2_729;
const DAVE_SIGNATURE_CDN_DATA_MAX_LENGTH = 4_545;
const DaveKeyVersion = z.literal(2).describe('The DAVE identity key version, always 2');
const DavePublicKeyCdnData = createStringType(1, DAVE_PUBLIC_KEY_CDN_DATA_MAX_LENGTH);
const DaveSignatureCdnData = createStringType(1, DAVE_SIGNATURE_CDN_DATA_MAX_LENGTH);
const DAVE_PUBLIC_KEY_DESCRIPTION =
	'The composite ML-DSA-65 + P-256 public key (the 1952-byte ML-DSA-65 key followed by the 65-byte uncompressed P-256 point)';

export const VoiceDavePublicKeyUploadRequest = z.object({
	key_version: DaveKeyVersion,
	public_key: DavePublicKeyCdnData.describe(
		`${DAVE_PUBLIC_KEY_DESCRIPTION} as data:application/octet-stream;base64 data`,
	),
	signature: DaveSignatureCdnData.describe(
		'The composite ML-DSA-65 + ECDSA P-256 self-signature over the static client session id and the key, as data:application/octet-stream;base64 data',
	),
});

export type VoiceDavePublicKeyUploadRequest = z.infer<typeof VoiceDavePublicKeyUploadRequest>;

export const VoiceDavePublicKeyMatchRequest = z.object({
	key_version: DaveKeyVersion,
	public_key: DavePublicKeyCdnData.describe(
		`${DAVE_PUBLIC_KEY_DESCRIPTION} to check, as data:application/octet-stream;base64 data`,
	),
});

export type VoiceDavePublicKeyMatchRequest = z.infer<typeof VoiceDavePublicKeyMatchRequest>;

export const VoiceDavePublicKeyMatchResponse = z.object({
	is_match: z.boolean().describe('Whether the user currently has this public key published'),
});

export type VoiceDavePublicKeyMatchResponse = z.infer<typeof VoiceDavePublicKeyMatchResponse>;
