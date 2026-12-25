// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceDavePublicKeyMatchResponse} from '@fluxer/schema/src/domains/voice/VoiceIdentitySchemas';

export function serializeVoiceIdentityKeyMatch(isMatch: boolean): VoiceDavePublicKeyMatchResponse {
	return {is_match: isMatch};
}
