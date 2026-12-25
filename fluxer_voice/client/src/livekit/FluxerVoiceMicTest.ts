// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Room} from 'livekit-client';
import type {ClientCoreAssets} from '../media/core/ClientCoreBinding';
import {FluxerVoiceEngineKind, openFluxerVoiceMicTestEngine} from '../media/EngineSelection';
import {FluxerVoiceMediaPump, nativeDeviceLabel} from '../media/FluxerVoiceMediaPump';
import {
	NATIVE_MEDIA_PUMP_CAPABILITIES,
	PumpAudioDeviceDirection,
	type PumpInputChannels,
	WEB_MEDIA_PUMP_CAPABILITIES,
} from '../media/MediaPumpProtocol';
import {createMediaWorker} from '../media/MediaWorkerPrewarm';
import type {VoiceInputContexts} from '../media/VoiceAudioContexts';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {fluxerVoiceRoomLivePump} from './FluxerVoiceEngine';
import {fluxerVoiceCoreAssets} from './FluxerVoiceTarget';

export const FluxerVoiceMicTestHost = Object.freeze({
	CALL: 'call',
	NATIVE: 'native',
	WEB: 'web',
} as const);

export type FluxerVoiceMicTestHost = (typeof FluxerVoiceMicTestHost)[keyof typeof FluxerVoiceMicTestHost];

export interface FluxerVoiceMicTestPumpLease {
	readonly pump: FluxerVoiceMediaPump;
	readonly host: FluxerVoiceMicTestHost;
	readonly assets: ClientCoreAssets;
	release(): void;
}

export interface FluxerVoiceMicTestDevice {
	readonly deviceId: string;
	readonly label: string;
}

export interface FluxerVoiceMicTestPumpRequest {
	readonly electron: unknown;
	readonly room: Room | null;
	readonly callCaptureActive: boolean;
	readonly inputContexts: VoiceInputContexts;
	readonly logger: VoiceClientLogger;
	readonly input: FluxerVoiceMicTestDevice | null;
	readonly inputChannels: PumpInputChannels;
	readonly output: FluxerVoiceMicTestDevice | null;
	readonly inputGain: number;
}

function deviceLabel(device: FluxerVoiceMicTestDevice | null): string | null {
	return device === null ? null : nativeDeviceLabel(device.deviceId, device.label);
}

export async function openFluxerVoiceMicTestPump(
	request: FluxerVoiceMicTestPumpRequest,
): Promise<FluxerVoiceMicTestPumpLease> {
	const assets = fluxerVoiceCoreAssets();
	const callPump = request.room === null ? null : fluxerVoiceRoomLivePump(request.room);
	if (callPump instanceof FluxerVoiceMediaPump && callPump.native) {
		return {pump: callPump, host: FluxerVoiceMicTestHost.CALL, assets, release: () => {}};
	}
	if (!request.callCaptureActive) {
		const engine = await openFluxerVoiceMicTestEngine(request.electron, request.logger);
		if (engine.kind === FluxerVoiceEngineKind.NATIVE) {
			const pump = new FluxerVoiceMediaPump({
				logger: request.logger,
				createChannel: () => engine.hosts.createChannel(),
				capabilities: NATIVE_MEDIA_PUMP_CAPABILITIES,
				inputContexts: request.inputContexts,
			});
			pump.setAudioDevice(PumpAudioDeviceDirection.INPUT, deviceLabel(request.input), request.inputChannels);
			pump.setAudioDevice(PumpAudioDeviceDirection.OUTPUT, deviceLabel(request.output), null);
			pump.setInputGain(request.inputGain);
			return {
				pump,
				host: FluxerVoiceMicTestHost.NATIVE,
				assets,
				release: () => {
					pump.destroy();
					engine.hosts.release();
				},
			};
		}
	}
	const pump = new FluxerVoiceMediaPump({
		logger: request.logger,
		createChannel: createMediaWorker,
		capabilities: WEB_MEDIA_PUMP_CAPABILITIES,
		inputContexts: request.inputContexts,
	});
	pump.setInputGain(request.inputGain);
	return {pump, host: FluxerVoiceMicTestHost.WEB, assets, release: () => pump.destroy()};
}
