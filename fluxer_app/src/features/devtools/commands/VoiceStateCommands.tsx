// SPDX-License-Identifier: AGPL-3.0-or-later

import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import {handleMediaPermissionBlocked} from '@app/features/permissions/system/commands/MacPermissionsModalCommands';
import MediaPermission from '@app/features/permissions/system/state/MediaPermission';
import {ensureNativePermission} from '@app/features/permissions/system/utils/NativePermissions';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import {isDesktop} from '@app/features/ui/utils/NativeUtils';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import type {VoiceMuteWriter} from '@app/features/voice/utils/VoiceMuteTrace';
import {isVoicePermissionMuteActive} from '@app/features/voice/utils/VoicePermissionUtils';

const logger = new Logger('VoiceStateCommands');

export async function toggleSelfDeaf(_guildId: string | null = null, writer: VoiceMuteWriter = 'user'): Promise<void> {
	const connectedGuildId = VoiceRuntime.guildId;
	const connectedChannelId = VoiceRuntime.channelId;
	const currentDeaf = LocalVoiceState.getSelfDeaf();
	const willUndeafen = currentDeaf;
	const willDeafen = !currentDeaf;
	logger.debug('toggleSelfDeaf', {
		currentDeaf,
		willUndeafen,
		willDeafen,
		connectedGuildId,
		connectedChannelId,
		micPermissionState: MediaPermission.getMicrophonePermissionState(),
	});
	LocalVoiceState.toggleSelfDeaf({writer});
	const newDeafState = LocalVoiceState.getSelfDeaf();
	const newMuteState = LocalVoiceState.getSelfMute();
	logger.debug('Voice state updated', {newDeafState, newMuteState});
	if (newDeafState) {
		SoundCommands.playSound(SoundType.Deaf);
	} else {
		SoundCommands.playSound(SoundType.Undeaf);
	}
}

const handleMicrophonePermissionBlocked = () => handleMediaPermissionBlocked('microphone');
const requestMicrophoneDirectly = async (): Promise<boolean> => {
	try {
		if (isDesktop()) {
			const nativeResult = await ensureNativePermission('microphone');
			if (nativeResult === 'granted') {
				MediaPermission.updateMicrophonePermissionGranted();
				logger.debug('Microphone permission granted via native API');
				return true;
			}
			if (nativeResult === 'denied') {
				logger.warn('Microphone permission denied via native API');
				MediaPermission.markMicrophoneExplicitlyDenied();
				handleMicrophonePermissionBlocked();
				return false;
			}
		}
		logger.debug('Requesting microphone permission via getUserMedia');
		const stream = await navigator.mediaDevices.getUserMedia({audio: true});
		stream.getTracks().forEach((track) => track.stop());
		MediaPermission.updateMicrophonePermissionGranted();
		logger.debug('Microphone permission granted via getUserMedia');
		return true;
	} catch (error) {
		logger.error('Failed to get microphone permission', {
			error,
			errorName: error instanceof Error ? error.name : 'unknown',
			errorMessage: error instanceof Error ? error.message : String(error),
		});
		if (error instanceof Error && (error.name === 'NotAllowedError' || error.name === 'PermissionDeniedError')) {
			MediaPermission.markMicrophoneExplicitlyDenied();
			handleMicrophonePermissionBlocked();
		}
		return false;
	}
};

export async function toggleSelfMute(_guildId: string | null = null, writer: VoiceMuteWriter = 'user'): Promise<void> {
	const connectedChannelId = VoiceRuntime.channelId;
	const inCall = Boolean(VoiceRuntime.room?.localParticipant);
	const fluxerVoice = isFluxerVoiceSwitchOn();
	const microphoneDenied = fluxerVoice && MediaPermission.isMicrophoneExplicitlyDenied();
	const willBeUnmuted = LocalVoiceState.getSelfMute() || LocalVoiceState.getSelfDeaf() || microphoneDenied;
	const isPermissionMuted = isVoicePermissionMuteActive(
		VoiceRuntime.getCurrentUserVoiceState(VoiceRuntime.guildId),
		VoiceRuntime.guildId,
		connectedChannelId,
	);
	logger.debug('toggleSelfMute', {
		willBeUnmuted,
		inCall,
		micPermissionState: MediaPermission.getMicrophonePermissionState(),
		isPermissionMuted,
	});
	if (willBeUnmuted && isPermissionMuted) {
		logger.debug('Voice permissions prevent unmute, staying muted');
		VoiceRuntime.engine?.syncLocalVoiceStateWithServer({self_mute: true});
		return;
	}
	if (microphoneDenied) {
		if (!(await requestMicrophoneDirectly())) return;
		if (!LocalVoiceState.getSelfMute() && !LocalVoiceState.getSelfDeaf()) {
			SoundCommands.playSound(SoundType.Unmute);
			return;
		}
	}
	LocalVoiceState.toggleSelfMute({writer});
	const newMute = LocalVoiceState.getSelfMute();
	logger.debug('Voice state updated', {newMute, newDeaf: LocalVoiceState.getSelfDeaf()});
	SoundCommands.playSound(newMute ? SoundType.Mute : SoundType.Unmute);
	if (newMute || inCall) return;
	if (!fluxerVoice && MediaPermission.isMicrophoneExplicitlyDenied()) {
		handleMicrophonePermissionBlocked();
		return;
	}
	if (!MediaPermission.isMicrophoneGranted()) {
		await requestMicrophoneDirectly();
	}
}

type VoiceStateProperty = 'self_mute' | 'self_deaf' | 'self_video' | 'self_stream';

const updateConnectionProperty = async (
	connectionId: string,
	property: VoiceStateProperty,
	value: boolean,
): Promise<void> => {
	const voiceState = VoiceRuntime.getVoiceStateByConnectionId(connectionId);
	if (!voiceState) return;
	const socket = GatewaySessions.foregroundConnection.socket;
	if (!socket) return;
	socket.updateVoiceStateExplicit({
		guild_id: voiceState.guild_id,
		channel_id: voiceState.channel_id,
		connection_id: connectionId,
		self_mute: property === 'self_mute' ? value : voiceState.self_mute,
		self_deaf: property === 'self_deaf' ? value : voiceState.self_deaf,
		self_video: property === 'self_video' ? value : voiceState.self_video,
		self_stream: property === 'self_stream' ? value : voiceState.self_stream,
	});
};
const updateConnectionsProperty = async (
	connectionIds: Array<string>,
	property: VoiceStateProperty,
	value: boolean,
): Promise<void> => {
	const socket = GatewaySessions.foregroundConnection.socket;
	if (!socket) return;
	for (const connectionId of connectionIds) {
		const voiceState = VoiceRuntime.getVoiceStateByConnectionId(connectionId);
		if (!voiceState) continue;
		socket.updateVoiceStateExplicit({
			guild_id: voiceState.guild_id,
			channel_id: voiceState.channel_id,
			connection_id: connectionId,
			self_mute: property === 'self_mute' ? value : voiceState.self_mute,
			self_deaf: property === 'self_deaf' ? value : voiceState.self_deaf,
			self_video: property === 'self_video' ? value : voiceState.self_video,
			self_stream: property === 'self_stream' ? value : voiceState.self_stream,
		});
	}
};

export function getCurrentSelfMute(): boolean {
	return LocalVoiceState.getSelfMute();
}

export interface SelfMicrophoneState {
	readonly muted: boolean;
	readonly locked: boolean;
}

export function getSelfMicrophoneState(connectionId: string | null): SelfMicrophoneState {
	if (connectionId === null || connectionId === VoiceRuntime.connectionId) {
		const audio = getEffectiveAudioState();
		return {muted: audio.effectiveMute, locked: audio.serverMute || audio.serverDeaf};
	}
	const voiceState = VoiceRuntime.getVoiceStateByConnectionId(connectionId);
	if (!voiceState) return {muted: false, locked: true};
	const locked =
		voiceState.mute ||
		voiceState.deaf ||
		isVoicePermissionMuteActive(voiceState, voiceState.guild_id, voiceState.channel_id);
	return {muted: locked || voiceState.self_mute || voiceState.self_deaf, locked};
}

export function getSelfMuteForConnection(connectionId: string): boolean {
	if (connectionId === VoiceRuntime.connectionId) return getCurrentSelfMute();
	return VoiceRuntime.getVoiceStateByConnectionId(connectionId)?.self_mute ?? false;
}

export async function toggleSelfMuteForConnection(connectionId: string): Promise<void> {
	if (connectionId === VoiceRuntime.connectionId) {
		await toggleSelfMute(null);
		return;
	}
	const voiceState = VoiceRuntime.getVoiceStateByConnectionId(connectionId);
	if (!voiceState) return;
	const target = !voiceState.self_mute;
	await updateConnectionProperty(connectionId, 'self_mute', target);
	if (target) SoundCommands.playSound(SoundType.Mute);
	else SoundCommands.playSound(SoundType.Unmute);
}

export async function toggleSelfDeafenForConnection(connectionId: string): Promise<void> {
	const voiceState = VoiceRuntime.getVoiceStateByConnectionId(connectionId);
	if (!voiceState) return;
	const target = !voiceState.self_deaf;
	await updateConnectionProperty(connectionId, 'self_deaf', target);
	if (target) SoundCommands.playSound(SoundType.Deaf);
	else SoundCommands.playSound(SoundType.Undeaf);
}

export async function turnOffCameraForConnection(connectionId: string): Promise<void> {
	await updateConnectionProperty(connectionId, 'self_video', false);
}

export async function turnOffStreamForConnection(connectionId: string): Promise<void> {
	await updateConnectionProperty(connectionId, 'self_stream', false);
}

export async function bulkMuteConnections(connectionIds: Array<string>, mute: boolean = true): Promise<void> {
	const currentConnectionId = VoiceRuntime.connectionId;
	if (currentConnectionId && connectionIds.includes(currentConnectionId)) {
		LocalVoiceState.updateSelfMute(mute);
	}
	await updateConnectionsProperty(
		connectionIds.filter((connectionId) => connectionId !== currentConnectionId),
		'self_mute',
		mute,
	);
}

export async function bulkDeafenConnections(connectionIds: Array<string>, deafen: boolean = true): Promise<void> {
	await updateConnectionsProperty(connectionIds, 'self_deaf', deafen);
}

export async function bulkTurnOffCameras(connectionIds: Array<string>): Promise<void> {
	await updateConnectionsProperty(connectionIds, 'self_video', false);
}

export async function bulkDisconnect(connectionIds: Array<string>): Promise<void> {
	const socket = GatewaySessions.foregroundConnection.socket;
	if (!socket) return;
	for (const connectionId of connectionIds) {
		const voiceState = VoiceRuntime.getVoiceStateByConnectionId(connectionId);
		if (!voiceState) continue;
		socket.updateVoiceStateExplicit({
			guild_id: voiceState.guild_id,
			channel_id: null,
			connection_id: connectionId,
			self_mute: true,
			self_deaf: true,
			self_video: false,
			self_stream: false,
		});
	}
}

export async function bulkMoveConnections(connectionIds: Array<string>, targetChannelId: string): Promise<void> {
	const socket = GatewaySessions.foregroundConnection.socket;
	if (!socket) return;
	const localConnectionId = VoiceRuntime.connectionId;
	for (const connectionId of connectionIds) {
		const voiceState = VoiceRuntime.getVoiceStateByConnectionId(connectionId);
		if (!voiceState) continue;
		if (localConnectionId && connectionId === localConnectionId) {
			await VoiceRuntime.joinVoiceChannel(voiceState.guild_id ?? null, targetChannelId, {navigate: false});
			continue;
		}
		socket.updateVoiceStateExplicit({
			guild_id: voiceState.guild_id,
			channel_id: targetChannelId,
			connection_id: connectionId,
			self_mute: voiceState.self_mute,
			self_deaf: voiceState.self_deaf,
			self_video: voiceState.self_video,
			self_stream: voiceState.self_stream,
		});
	}
}
