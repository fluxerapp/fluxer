// SPDX-License-Identifier: AGPL-3.0-or-later

import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {fluxerVoiceJoinGate} from '@fluxer/voice_client/support';
import {compareStructural, observable, runInAction} from 'mobx';

const fluxerVoiceCaptureActive = observable.box(false);

export function isFluxerVoiceCaptureActive(): boolean {
	return fluxerVoiceCaptureActive.get();
}

export function setFluxerVoiceCaptureActive(active: boolean): void {
	if (fluxerVoiceCaptureActive.get() === active) return;
	runInAction(() => fluxerVoiceCaptureActive.set(active));
}

export function subscribeFluxerVoiceCaptureActive(listener: () => void): () => void {
	return safeReaction(() => fluxerVoiceCaptureActive.get(), listener);
}

export type CallCaptureEngine = 'fluxerVoice' | 'livekit';

export interface CallRoomEngine {
	readonly channelId: string;
	readonly engine: CallCaptureEngine;
}

const callRoomEngine = observable.box<CallRoomEngine | null>(null, {equals: compareStructural});

export function confirmedCallRoomEngine(): CallRoomEngine | null {
	return callRoomEngine.get();
}

export function setConfirmedCallRoomEngine(value: CallRoomEngine | null): void {
	runInAction(() => callRoomEngine.set(value));
}

const LAST_CALL_CAPTURE_ENGINE_KEY = 'voice.last_call_capture_engine';

export function noteConnectedCallCaptureEngine(engine: CallCaptureEngine): void {
	if (lastCallCaptureEngine() === engine) return;
	try {
		window.localStorage.setItem(LAST_CALL_CAPTURE_ENGINE_KEY, engine);
	} catch {}
}

export function lastCallCaptureEngine(): CallCaptureEngine | null {
	try {
		const stored = window.localStorage.getItem(LAST_CALL_CAPTURE_ENGINE_KEY);
		return stored === 'fluxerVoice' || stored === 'livekit' ? stored : null;
	} catch {
		return null;
	}
}

const fluxerVoiceJoinable = (): boolean => fluxerVoiceJoinGate().ok;

export function expectedCaptureEngine(joinable: () => boolean = fluxerVoiceJoinable): CallCaptureEngine {
	if (isFluxerVoiceCaptureActive()) return 'fluxerVoice';
	if (!isFluxerVoiceSwitchOn()) return 'livekit';
	const last = lastCallCaptureEngine();
	if (last === 'fluxerVoice' && !joinable()) return 'livekit';
	return last ?? 'livekit';
}

export function showsFluxerVoiceSettings(joinable: () => boolean = fluxerVoiceJoinable): boolean {
	if (isFluxerVoiceCaptureActive()) return true;
	return isFluxerVoiceSwitchOn() && joinable();
}
