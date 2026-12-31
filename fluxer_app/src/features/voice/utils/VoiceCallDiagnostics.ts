// SPDX-License-Identifier: AGPL-3.0-or-later

import {isDesktop} from '@app/features/ui/utils/NativeUtils';
import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import {
	fluxerVoicePrivacy,
	isActiveRoomFluxerVoice,
	isFluxerVoiceIdentityThisCallOnly,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {computeChannelE2EEStatus} from '@app/features/voice/state/ChannelE2EEStatus';
import {isActiveVoiceChannelP2p} from '@app/features/voice/state/ChannelP2pStatus';
import ScreenSharePreviewSession from '@app/features/voice/state/ScreenSharePreviewSession';
import VoiceCallRegions from '@app/features/voice/state/VoiceCallRegions';
import VoiceSavedIdentity from '@app/features/voice/state/VoiceSavedIdentity';
import {readNoiseSuppressionState} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionRuntime';
import {
	buildVoiceCallDiagnostics,
	type VoiceCallDevice,
	type VoiceCallDiagnostics,
	type VoiceCallPrivacyStreamInput,
} from '@app/features/voice/utils/VoiceCallDiagnosticsModel';
import {voiceMuteTrace} from '@app/features/voice/utils/VoiceMuteTrace';
import {voiceRegionOverride} from '@app/features/voice/utils/VoiceRegionDisplay';
import {ME} from '@fluxer/constants/src/AppConstants';
import {type FluxerVoicePrivacySnapshot, fluxerVoiceStreamHasViewers} from '@fluxer/voice_client/room';
import {voiceConnectTimeline} from '@fluxer/voice_client/support';

function callDevice(): VoiceCallDevice {
	if (MediaEngine.getCurrentUserVoiceState()?.is_mobile === true) return 'mobile';
	return isDesktop() ? 'desktop' : 'web';
}

function ownStreamHasViewers(guildId: string | null, channelId: string | null, publisherConnectionId: string): boolean {
	if (channelId === null) return false;
	return fluxerVoiceStreamHasViewers(
		Object.values(MediaEngine.getAllVoiceStatesInChannel(guildId ?? ME, channelId)),
		getStreamKey(guildId, channelId, publisherConnectionId),
		publisherConnectionId,
	);
}

function privacyStreams(
	snapshot: FluxerVoicePrivacySnapshot,
	guildId: string | null,
	channelId: string | null,
): Array<VoiceCallPrivacyStreamInput> {
	return snapshot.streams.map((stream) => ({
		userId: stream.key.userId,
		own: stream.own,
		hasViewers: stream.own && ownStreamHasViewers(guildId, channelId, stream.key.sessionId),
		state: stream.state,
		previewUpload: stream.own ? !ScreenSharePreviewSession.arePreviewsDisabled() : null,
	}));
}

export function collectVoiceCallDiagnostics(): VoiceCallDiagnostics {
	const failed = MediaEngine.connectFailed;
	const failedTarget = failed ? MediaEngine.connectFailedTarget : null;
	const guildId = failedTarget?.guildId ?? MediaEngine.guildId;
	const channelId = failedTarget?.channelId ?? MediaEngine.channelId;
	const room = MediaEngine.room;
	const fluxerVoice = isActiveRoomFluxerVoice();
	const privacySnapshot = fluxerVoicePrivacy(room)?.snapshot ?? null;
	return buildVoiceCallDiagnostics({
		connection: {
			connected: MediaEngine.connected,
			connecting: MediaEngine.connecting,
			reconnecting: MediaEngine.reconnecting,
			failed,
			failureReason: MediaEngine.connectFailureReason,
			guildId,
			channelId,
			connectionId: MediaEngine.connectionId,
		},
		device: callDevice(),
		p2p: isActiveVoiceChannelP2p(),
		fluxerVoice,
		endpoint: MediaEngine.voiceServerEndpoint,
		stats: MediaEngine.voiceStats,
		connectionStats: MediaEngine.fluxerVoiceStats,
		currentLatency: MediaEngine.currentLatency,
		averageLatency: MediaEngine.averageLatency,
		latencyHistory: MediaEngine.latencyHistory,
		publisherTransport: MediaEngine.publisherTransport,
		subscriberTransport: MediaEngine.subscriberTransport,
		region: {
			activeId: MediaEngine.voiceRegionId,
			preferredId: channelId === null ? null : voiceRegionOverride(channelId, guildId),
			regions: VoiceCallRegions.regionsFor(channelId),
		},
		e2ee: {
			privacy:
				privacySnapshot === null
					? null
					: {
							keyed: privacySnapshot.keyed,
							alone: privacySnapshot.alone,
							peers: privacySnapshot.peers.map((peer) => ({verified: peer.verified})),
							streams: privacyStreams(privacySnapshot, guildId, channelId),
						},
			transportEncrypted: room?.isE2EEEnabled === true,
			memberUnsupported: computeChannelE2EEStatus(guildId, channelId) === 'broken',
			savedIdentity: VoiceSavedIdentity.enabled,
			identityThisCallOnly: isFluxerVoiceIdentityThisCallOnly(room),
		},
		timeline: voiceConnectTimeline.snapshot(),
		noiseSuppression: readNoiseSuppressionState(),
		muteTrace: voiceMuteTrace.snapshot(),
	});
}
