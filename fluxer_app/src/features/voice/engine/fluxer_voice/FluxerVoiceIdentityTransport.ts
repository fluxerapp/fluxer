// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {http} from '@app/features/platform/transport/RestTransport';
import type {
	DAVEPublicKeyMatchBody,
	DAVEPublicKeyMatchResult,
	DAVEPublicKeyUploadBody,
	DaveIdentityTransport,
} from '@fluxer/voice_client/livekit';

export const fluxerVoiceIdentityTransport: DaveIdentityTransport = {
	async putPublicKeys(body: DAVEPublicKeyUploadBody): Promise<void> {
		await http.put(Endpoints.VOICE_PUBLIC_KEYS, {body});
	},
	async matchPublicKey(userId: string, body: DAVEPublicKeyMatchBody): Promise<DAVEPublicKeyMatchResult> {
		const response = await http.post<DAVEPublicKeyMatchResult>(Endpoints.VOICE_MATCH_PUBLIC_KEY(userId), {body});
		return response.body;
	},
};
