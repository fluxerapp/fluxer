// SPDX-License-Identifier: AGPL-3.0-or-later

import {fluxerVoiceDirect, fluxerVoicePrivacy} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import type {ParticipantKey} from '@fluxer/voice_client';
import type {
	FluxerVoiceDirectSnapshot,
	FluxerVoicePrivacy,
	FluxerVoicePrivacyPeer,
	FluxerVoicePrivacySnapshot,
} from '@fluxer/voice_client/room';
import {useCallback, useEffect, useSyncExternalStore} from 'react';

const NO_SUBSCRIPTION = () => {};

export function useFluxerVoicePrivacySnapshot(privacy: FluxerVoicePrivacy | null): FluxerVoicePrivacySnapshot | null {
	const subscribe = useCallback(
		(listener: () => void) => (privacy === null ? NO_SUBSCRIPTION : privacy.subscribe(listener)),
		[privacy],
	);
	const snapshot = useCallback(() => privacy?.snapshot ?? null, [privacy]);
	return useSyncExternalStore(subscribe, snapshot);
}

export function useFluxerVoicePrivacyCode(privacy: FluxerVoicePrivacy, key: ParticipantKey): void {
	const {userId, sessionId} = key;
	useEffect(() => privacy.requestCode({userId, sessionId}), [privacy, userId, sessionId]);
}

export interface FluxerVoiceCallPeer {
	readonly privacy: FluxerVoicePrivacy;
	readonly peer: FluxerVoicePrivacyPeer;
}

export function useFluxerVoiceCallPeer(userId: string, connectionId?: string): FluxerVoiceCallPeer | null {
	const privacy = fluxerVoicePrivacy(VoiceRuntime.room);
	const snapshot = useFluxerVoicePrivacySnapshot(privacy);
	const peer = snapshot?.peers.find(
		(candidate) =>
			candidate.key.userId === userId && (connectionId === undefined || candidate.key.sessionId === connectionId),
	);
	return privacy === null || peer === undefined ? null : {privacy, peer};
}

export function useFluxerVoiceDirect(): FluxerVoiceDirectSnapshot | null {
	const direct = fluxerVoiceDirect(VoiceRuntime.room);
	const subscribe = useCallback(
		(listener: () => void) => (direct === null ? NO_SUBSCRIPTION : direct.subscribe(listener)),
		[direct],
	);
	const snapshot = useCallback(() => direct?.snapshot ?? null, [direct]);
	const current = useSyncExternalStore(subscribe, snapshot);
	return current?.eligible === true ? current : null;
}
