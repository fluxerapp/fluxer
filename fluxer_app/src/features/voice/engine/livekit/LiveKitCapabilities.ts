// SPDX-License-Identifier: AGPL-3.0-or-later

export {supportsScalabilityMode, supportsVideoCodec} from 'livekit-client';

export function webRtcVideoSendCapabilities(): RTCRtpCapabilities | null | undefined {
	return RTCRtpSender.getCapabilities?.('video');
}

export function webRtcVideoReceiveCapabilities(): RTCRtpCapabilities | null | undefined {
	const receiver = (globalThis as Record<string, unknown>).RTCRtpReceiver as
		| {getCapabilities?: (kind: 'video') => RTCRtpCapabilities | null}
		| undefined;
	return receiver?.getCapabilities?.('video');
}

export function webRtcPeerConnectionAvailable(): boolean {
	return typeof RTCPeerConnection !== 'undefined';
}
