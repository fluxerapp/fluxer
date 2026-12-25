// SPDX-License-Identifier: AGPL-3.0-or-later

import {SignalClient, SignalConnectionState, type SignalOptions} from 'livekit-client';

export type FluxerVoiceTrackSettings = Parameters<SignalClient['sendUpdateTrackSettings']>[0];

export interface FluxerVoiceSignalInterest {
	subscriptionChanged(trackSids: ReadonlyArray<string>): void;
	trackSettingsChanged(settings: FluxerVoiceTrackSettings): void;
}

export class FluxerVoiceSignalClient extends SignalClient {
	private connected = false;

	constructor(private readonly interest: FluxerVoiceSignalInterest) {
		super();
	}

	override get currentState(): SignalConnectionState {
		return this.connected ? SignalConnectionState.CONNECTED : SignalConnectionState.DISCONNECTED;
	}

	open(options: SignalOptions): void {
		this.connectOptions = options;
		this.connected = true;
	}

	override close(): Promise<void> {
		this.connected = false;
		return Promise.resolve();
	}

	override sendUpdateSubscription(update: Parameters<SignalClient['sendUpdateSubscription']>[0]): Promise<void> {
		this.interest.subscriptionChanged(update.trackSids);
		return Promise.resolve();
	}

	override sendUpdateTrackSettings(settings: FluxerVoiceTrackSettings): void {
		this.interest.trackSettingsChanged(settings);
	}

	override sendMuteTrack(): Promise<void> {
		return Promise.resolve();
	}

	override sendUpdateLocalAudioTrack(): Promise<void> {
		return Promise.resolve();
	}

	override sendUpdateSubscriptionPermissions(): Promise<void> {
		return Promise.resolve();
	}

	override sendUpdateVideoLayers(): Promise<void> {
		return Promise.resolve();
	}

	override sendLeave(): Promise<void> {
		return Promise.resolve();
	}
}
