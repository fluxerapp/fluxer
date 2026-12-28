// SPDX-License-Identifier: AGPL-3.0-or-later

import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {
	getAllVoiceStatesInChannelFromMediaEngine,
	getVoiceConnectionAttemptIdFromMediaEngine,
	getVoiceConnectionContextFromMediaEngine,
	getVoiceEngineV2SnapshotFromMediaEngine,
	isLiveVoiceConnectionAttemptFromMediaEngine,
	type VoiceMediaEngineVoiceState,
} from '@app/features/voice/engine/VoiceMediaEngineBridge';
import type {VoiceStateSyncPartial} from '@app/features/voice/engine/VoiceStateSyncTypes';
import {
	selectVoiceEngineV2AppSelfMuteForVoiceStatePayload,
	selectVoiceEngineV2AppTransmitMutedForVoiceStatePayload,
} from '@app/features/voice/engine/v2/VoiceEngineV2AppSelectors';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import VoiceP2pConsent from '@app/features/voice/state/VoiceP2pConsent';
import {applyVoiceSpeakPermissionToSelfMute} from '@app/features/voice/utils/VoicePermissionUtils';
import {ME} from '@fluxer/constants/src/AppConstants';
import {
	awaitFluxerVoiceJoinGate,
	type FluxerVoiceGatewayRefusal,
	type FluxerVoiceJoinGate,
	type FluxerVoiceJoinGateReason,
	fluxerVoiceJoinGate,
	fluxerVoicePreJoinDecision,
	fluxerVoiceRefusalReason,
	VoiceConnectStep,
	voiceConnectTimeline,
} from '@fluxer/voice_client/support';

const logger = new Logger('VoiceChannelConnector');

let lastFluxerVoiceJoinGate: FluxerVoiceJoinGate | null = null;

export function fluxerVoiceRefusalOfLastJoin(refusal: FluxerVoiceGatewayRefusal): FluxerVoiceJoinGateReason | null {
	return fluxerVoiceRefusalReason(refusal, lastFluxerVoiceJoinGate);
}

function selfMuteForVoiceStatePayload(
	snapshot: NonNullable<ReturnType<typeof getVoiceEngineV2SnapshotFromMediaEngine>>,
): boolean {
	if (selectVoiceEngineV2AppSelfMuteForVoiceStatePayload(snapshot)) return true;
	return !isFluxerVoiceSwitchOn() && selectVoiceEngineV2AppTransmitMutedForVoiceStatePayload(snapshot);
}

function targetVoiceStates(guildId: string | null, channelId: string): Array<VoiceMediaEngineVoiceState> {
	return Object.values(getAllVoiceStatesInChannelFromMediaEngine(guildId ?? ME, channelId));
}

export type VoiceStateConnectSettled = (write: number | null) => void;

export function sendVoiceStateConnect(
	guildId: string | null,
	channelId: string,
	viewerStreamKeys: ReadonlyArray<string>,
	onFluxerVoiceRefused: (reason: FluxerVoiceJoinGateReason) => void,
	keptConnectionId: string | null,
	settled?: VoiceStateConnectSettled,
): void {
	const attemptId = getVoiceConnectionAttemptIdFromMediaEngine();
	const gate = fluxerVoiceJoinGate();
	if (!gate.ok && targetVoiceStates(guildId, channelId).some((voiceState) => voiceState.fluxer_voice === true)) {
		void awaitFluxerVoiceJoinGate().then((joinGate) => {
			if (
				!isLiveVoiceConnectionAttemptFromMediaEngine(attemptId) ||
				getVoiceConnectionContextFromMediaEngine()?.channelId !== channelId
			) {
				settled?.(null);
				return;
			}
			sendVoiceStateConnectWithGate(
				guildId,
				channelId,
				viewerStreamKeys,
				joinGate,
				onFluxerVoiceRefused,
				keptConnectionId,
				settled,
			);
		});
		return;
	}
	sendVoiceStateConnectWithGate(
		guildId,
		channelId,
		viewerStreamKeys,
		gate,
		onFluxerVoiceRefused,
		keptConnectionId,
		settled,
	);
}

function sendVoiceStateConnectWithGate(
	guildId: string | null,
	channelId: string,
	viewerStreamKeys: ReadonlyArray<string>,
	gate: FluxerVoiceJoinGate,
	onFluxerVoiceRefused: (reason: FluxerVoiceJoinGateReason) => void,
	keptConnectionId: string | null,
	settled: VoiceStateConnectSettled | undefined,
): void {
	lastFluxerVoiceJoinGate = gate;
	const decision = fluxerVoicePreJoinDecision(targetVoiceStates(guildId, channelId), gate);
	if (decision.type === 'refuse') {
		logger.warn('Not joining a fluxer_voice call this client cannot run', {channelId, reason: decision.reason});
		settled?.(null);
		onFluxerVoiceRefused(decision.reason);
		return;
	}
	const socket = GatewaySessions.foregroundConnection.socket;
	if (!socket) {
		logger.warn('No socket');
		settled?.(null);
		return;
	}
	const snapshot = getVoiceEngineV2SnapshotFromMediaEngine();
	const effectiveSelfMute = snapshot ? selfMuteForVoiceStatePayload(snapshot) : LocalVoiceState.getSelfMute();
	const selfMute = applyVoiceSpeakPermissionToSelfMute(guildId, channelId, effectiveSelfMute);
	const connectionId = keptConnectionId ?? getVoiceConnectionContextFromMediaEngine()?.connectionId ?? null;
	VoiceP2pConsent.commit(channelId);
	const write = socket.writeVoiceState({
		guild_id: guildId,
		channel_id: channelId,
		self_mute: selfMute,
		self_deaf: LocalVoiceState.getSelfDeaf(),
		self_video: false,
		self_stream: false,
		viewer_stream_keys: viewerStreamKeys,
		connection_id: connectionId,
		...(VoiceP2pConsent.isAgreed(channelId) ? {p2p: true, p2p_seq: VoiceP2pConsent.seq} : {}),
		...(decision.withField ? {fluxer_voice: true} : {}),
	});
	voiceConnectTimeline.mark(VoiceConnectStep.OP4_SENT);
	settled?.(write);
}

export function sendVoiceStateDisconnect(guildId: string | null, connectionId: string | null): void {
	const socket = GatewaySessions.foregroundConnection.socket;
	if (!socket) {
		logger.warn('No socket');
		return;
	}
	socket.updateVoiceStateExplicit({
		guild_id: guildId,
		channel_id: null,
		self_mute: true,
		self_deaf: true,
		self_video: false,
		self_stream: false,
		viewer_stream_keys: [],
		connection_id: connectionId,
	});
}

export function syncVoiceStateToServer(
	guildId: string | null,
	channelId: string,
	connectionId: string,
	partial?: VoiceStateSyncPartial,
	p2p?: false,
): boolean {
	const socket = GatewaySessions.foregroundConnection.socket;
	if (!socket) return false;
	const snapshot = getVoiceEngineV2SnapshotFromMediaEngine();
	const effectiveSelfMute = snapshot ? selfMuteForVoiceStatePayload(snapshot) : LocalVoiceState.getSelfMute();
	const selfMute = applyVoiceSpeakPermissionToSelfMute(guildId, channelId, partial?.self_mute ?? effectiveSelfMute);
	return socket.updateVoiceStateExplicit({
		guild_id: guildId,
		channel_id: channelId,
		self_mute: selfMute,
		self_deaf: partial?.self_deaf ?? LocalVoiceState.getSelfDeaf(),
		self_video: partial?.self_video ?? LocalVoiceState.getSelfVideo(),
		self_stream: partial?.self_stream ?? LocalVoiceState.getSelfStream(),
		viewer_stream_keys: partial?.viewer_stream_keys ?? LocalVoiceState.getViewerStreamKeys(),
		connection_id: connectionId,
		...(p2p === undefined ? {} : {p2p}),
	});
}
