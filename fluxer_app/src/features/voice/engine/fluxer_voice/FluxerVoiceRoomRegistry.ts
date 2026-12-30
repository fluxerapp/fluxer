// SPDX-License-Identifier: AGPL-3.0-or-later

import {getProtectedIndexedDB} from '@app/features/platform/state/ProtectedWebStorage';
import type {VideoCodec} from '@app/features/voice/call/CallModel';
import type {FluxerVoiceNativeHardwareEncoder} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import type {FluxerVoiceScreenCodec} from '@fluxer/voice_client';
import type {
	DAVEIdentityDatabaseProvider,
	FluxerVoiceCaptureProcessing,
	FluxerVoiceDirectView,
	FluxerVoiceMediaRoom,
	FluxerVoiceMigration,
	FluxerVoiceMoveRecord,
	FluxerVoiceOutcome,
	FluxerVoicePrivacy,
	FluxerVoiceQuality,
	FluxerVoiceQualityLimits,
	FluxerVoiceQualityNotice,
	FluxerVoiceRemoteVideoPresentationListener,
	FluxerVoiceSenderHandle,
	FluxerVoiceSessionDiagnostics,
	FluxerVoiceStatsBlock,
	FluxerVoiceStreamWatch,
	NativeScreenShareFactory,
} from '@fluxer/voice_client/room';
import type {FluxerVoiceJoinGateReason, FluxerVoiceStageRole} from '@fluxer/voice_client/support';
import {type IObservableValue, observable, runInAction} from 'mobx';

type Room = object;

const NO_UNREACHABLE: ReadonlyArray<string> = Object.freeze([]);
const meshUnreachable = observable.box<ReadonlyArray<string>>(NO_UNREACHABLE, {deep: false});

export function fluxerVoiceMeshUnreachable(): ReadonlyArray<string> {
	return meshUnreachable.get();
}

export function setFluxerVoiceMeshUnreachable(connectionIds: ReadonlyArray<string>): void {
	runInAction(() => meshUnreachable.set(connectionIds.length === 0 ? NO_UNREACHABLE : connectionIds));
}

export type FluxerVoicePresentedVideoSource = 'camera' | 'screen';

interface FluxerVoiceRoomInfo {
	readonly regionId: () => string | null;
	readonly migration: FluxerVoiceMigration;
	readonly engine: string;
	readonly releaseEngine: () => void;
	readonly claimNoiseState: () => void;
	readonly privacy: FluxerVoicePrivacy | null;
	readonly direct: FluxerVoiceDirectView | null;
	readonly stageRole: () => FluxerVoiceStageRole | null;
	readonly voiceRoom: () => FluxerVoiceMediaRoom | null;
	readonly sessionDiagnostics: () => FluxerVoiceSessionDiagnostics | null;
	readonly stats: () => FluxerVoiceStatsBlock | null;
	readonly captureProcessing: () => FluxerVoiceCaptureProcessing | null;
	readonly nativeCapture: boolean;
	readonly localSpeaking: () => boolean;
	readonly prioritySpeakers: IObservableValue<ReadonlyArray<string>>;
	readonly outcome: () => FluxerVoiceOutcome | null;
	readonly setPan: (identity: string, pan: number) => void;
	readonly setRemoteVolume: (identity: string, screenAudio: boolean, volume: number, muted: boolean) => void;
	readonly setOutputDevice: (deviceId: string) => void;
	readonly setStreamsOutputDevice: (deviceId: string | null) => void;
	readonly playoutContext: () => AudioContext | null;
	readonly rejoin: () => void;
	readonly silenceOutbound: () => void;
	readonly holdPlayout: (held: boolean) => void;
	readonly holdCapture: (held: boolean) => void;
	readonly screenCodec: () => FluxerVoiceScreenCodec | null;
	readonly encodeCodecs: ReadonlyArray<VideoCodec>;
	readonly senderHandle: (sender: object) => FluxerVoiceSenderHandle | null;
	readonly watchLoweredFrameRate: (
		sender: FluxerVoiceSenderHandle,
		listener: (frameRate: number | null) => void,
	) => () => void;
	readonly showLocalVideoPreviews: (video: HTMLMediaElement) => () => void;
	readonly presentRemoteVideo: (
		identity: string,
		source: FluxerVoicePresentedVideoSource,
		ownerDocument: Document,
		listener: FluxerVoiceRemoteVideoPresentationListener,
	) => () => void;
	readonly streamWatch: FluxerVoiceStreamWatch;
	readonly quality: FluxerVoiceQuality;
	readonly qualityVersion: IObservableValue<number>;
	readonly identityThisCallOnly: IObservableValue<boolean>;
	readonly mediaConnecting: IObservableValue<boolean>;
	readonly nativeScreenShare: NativeScreenShareFactory | null;
	readonly nativeHardwareEncoders: ReadonlyArray<FluxerVoiceNativeHardwareEncoder> | null;
}

const fluxerVoiceRooms = new WeakMap<Room, FluxerVoiceRoomInfo>();

export const protectedDAVEIdentityDatabase: DAVEIdentityDatabaseProvider = () => {
	const factory = getProtectedIndexedDB();
	return factory === null ? null : {factory, keyRange: IDBKeyRange};
};

export const FluxerVoiceAppFailure = Object.freeze({
	ENGINE_MISMATCH: 'engineMismatch',
	MESH_CONVERSION_REFUSED: 'meshConversionRefused',
	CHUNK_LOAD_FAILED: 'chunkLoadFailed',
} as const);

export type FluxerVoiceAppFailure = (typeof FluxerVoiceAppFailure)[keyof typeof FluxerVoiceAppFailure];

export type FluxerVoiceRefusal =
	| FluxerVoiceJoinGateReason
	| typeof FluxerVoiceAppFailure.CHUNK_LOAD_FAILED
	| 'mediaUnreachable'
	| 'cspBlocked'
	| 'daveControl'
	| 'overLimit'
	| 'directUnavailable'
	| 'directRequired';

export type FluxerVoiceEndNotice =
	| 'mediaUnreachable'
	| 'cspBlocked'
	| 'daveControl'
	| 'overLimit'
	| 'directUnavailable'
	| 'directRequired'
	| 'channelFull'
	| 'engineUnavailable'
	| 'voiceEngineStopped'
	| 'transportLost';

function fluxerVoiceEndNotice(outcome: FluxerVoiceOutcome | null): FluxerVoiceEndNotice | null {
	switch (outcome) {
		case 'mediaUnreachable':
		case 'cspBlocked':
		case 'daveControl':
		case 'overLimit':
		case 'directUnavailable':
		case 'directRequired':
		case 'channelFull':
		case 'engineUnavailable':
		case 'voiceEngineStopped':
		case 'transportLost':
			return outcome;
		case 'removed':
		case 'tokenRejected':
		case 'serverShutdown':
		case 'sessionExpired':
		case 'mediaStalled':
		case 'chunkLoadFailed':
		case 'streamIngressFull':
		case 'streamQosLimit':
		case null:
			return null;
	}
}

export function registerFluxerVoiceRoom(room: Room, info: FluxerVoiceRoomInfo): void {
	fluxerVoiceRooms.set(room, info);
}

export function isFluxerVoiceRoom(room: Room): boolean {
	return fluxerVoiceRooms.has(room);
}

export function fluxerVoiceRoomRegionId(room: Room): string | null {
	return fluxerVoiceRooms.get(room)?.regionId() ?? null;
}

export function fluxerVoiceRoomIgnoresServerUpdate(room: Room, connectionId: string, endpoint: string): boolean {
	return fluxerVoiceRooms.get(room)?.migration.ignoresServerUpdate({connectionId, endpoint}) ?? false;
}

export function activeFluxerVoiceMoves(): ReadonlyArray<FluxerVoiceMoveRecord> | null {
	return activeFluxerVoiceRoomInfo()?.migration.moves ?? null;
}

export function claimFluxerVoiceRoomNoiseState(room: Room): void {
	fluxerVoiceRooms.get(room)?.claimNoiseState();
}

export function releaseFluxerVoiceRoomEngine(room: Room): void {
	fluxerVoiceRooms.get(room)?.releaseEngine();
}

export function activeFluxerVoiceEngine(): string | null {
	return activeFluxerVoiceRoomInfo()?.engine ?? null;
}

export function fluxerVoiceRoomStageRole(room: Room): FluxerVoiceStageRole | null {
	return fluxerVoiceRooms.get(room)?.stageRole() ?? null;
}

export function fluxerVoiceRoomPlayoutContext(room: Room): AudioContext | null {
	return fluxerVoiceRooms.get(room)?.playoutContext() ?? null;
}

export function rejoinFluxerVoiceRoomForStall(room: Room): void {
	fluxerVoiceRooms.get(room)?.rejoin();
}

export function holdFluxerVoiceRoomPlayout(room: Room, held: boolean): void {
	fluxerVoiceRooms.get(room)?.holdPlayout(held);
}

export function holdFluxerVoiceRoomCapture(room: Room, held: boolean): void {
	fluxerVoiceRooms.get(room)?.holdCapture(held);
}

export function activeFluxerVoiceStageRole(): FluxerVoiceStageRole | null {
	return activeFluxerVoiceRoomInfo()?.stageRole() ?? null;
}

export function activeFluxerVoiceNativeHardwareEncoders(): ReadonlyArray<FluxerVoiceNativeHardwareEncoder> | null {
	return activeFluxerVoiceRoomInfo()?.nativeHardwareEncoders ?? null;
}

export function activeFluxerVoiceSessionDiagnostics(): FluxerVoiceSessionDiagnostics | null {
	return activeFluxerVoiceRoomInfo()?.sessionDiagnostics() ?? null;
}

export function fluxerVoiceRoomFacade(room: Room | null): FluxerVoiceMediaRoom | null {
	return room === null ? null : (fluxerVoiceRooms.get(room)?.voiceRoom() ?? null);
}

const NO_PRIORITY_SPEAKERS: ReadonlyArray<string> = Object.freeze([]);

export function activeFluxerVoicePrioritySpeakers(): ReadonlyArray<string> {
	return activeFluxerVoiceRoomInfo()?.prioritySpeakers.get() ?? NO_PRIORITY_SPEAKERS;
}

export function fluxerVoiceRoomLocalSpeaking(room: Room): boolean | null {
	return fluxerVoiceRooms.get(room)?.localSpeaking() ?? null;
}

export function fluxerVoiceRoomStatsBlock(room: Room): FluxerVoiceStatsBlock | null {
	return fluxerVoiceRooms.get(room)?.stats() ?? null;
}

export function fluxerVoiceRoomCaptureProcessing(room: Room): FluxerVoiceCaptureProcessing | null {
	return fluxerVoiceRooms.get(room)?.captureProcessing() ?? null;
}

export function fluxerVoiceRoomNativeCapture(room: Room): boolean {
	return fluxerVoiceRooms.get(room)?.nativeCapture ?? false;
}

export function presentFluxerVoiceRemoteVideo(
	room: Room,
	identity: string,
	source: FluxerVoicePresentedVideoSource,
	ownerDocument: Document,
	listener: FluxerVoiceRemoteVideoPresentationListener,
): (() => void) | null {
	return fluxerVoiceRooms.get(room)?.presentRemoteVideo(identity, source, ownerDocument, listener) ?? null;
}

export function fluxerVoiceRoomEndNotice(room: Room): FluxerVoiceEndNotice | null {
	return fluxerVoiceEndNotice(fluxerVoiceRooms.get(room)?.outcome() ?? null);
}

export function fluxerVoiceRoomServerLost(room: Room): boolean {
	return fluxerVoiceRooms.get(room)?.outcome() === 'serverShutdown';
}

export function fluxerVoicePrivacy(room: Room | null): FluxerVoicePrivacy | null {
	return room === null ? null : (fluxerVoiceRooms.get(room)?.privacy ?? null);
}

export function fluxerVoiceDirect(room: Room | null): FluxerVoiceDirectView | null {
	return room === null ? null : (fluxerVoiceRooms.get(room)?.direct ?? null);
}

export function isFluxerVoiceRoomMediaConnecting(room: Room | null): boolean {
	return room === null ? false : (fluxerVoiceRooms.get(room)?.mediaConnecting.get() ?? false);
}

export function isFluxerVoiceIdentityThisCallOnly(room: Room | null): boolean {
	return room === null ? false : (fluxerVoiceRooms.get(room)?.identityThisCallOnly.get() ?? false);
}

export function setFluxerVoiceParticipantPan(room: Room, identity: string, pan: number): void {
	fluxerVoiceRooms.get(room)?.setPan(identity, pan);
}

export function setFluxerVoiceParticipantVolume(
	room: Room,
	identity: string,
	screenAudio: boolean,
	volume: number,
	muted: boolean,
): void {
	fluxerVoiceRooms.get(room)?.setRemoteVolume(identity, screenAudio, volume, muted);
}

export function setFluxerVoiceOutputDevice(room: Room, deviceId: string): void {
	fluxerVoiceRooms.get(room)?.setOutputDevice(deviceId);
}

export function setFluxerVoiceStreamsOutputDevice(room: Room, deviceId: string | null): void {
	fluxerVoiceRooms.get(room)?.setStreamsOutputDevice(deviceId);
}

export function silenceFluxerVoiceOutbound(room: Room): void {
	fluxerVoiceRooms.get(room)?.silenceOutbound();
}

export function isActiveRoomFluxerVoice(): boolean {
	const room = globalThis.window?._mediaEngine?.room;
	return room != null && isFluxerVoiceRoom(room);
}

export function activeFluxerVoiceScreenCodec(): FluxerVoiceScreenCodec | null {
	const room = globalThis.window?._mediaEngine?.room;
	return room == null ? null : (fluxerVoiceRooms.get(room)?.screenCodec() ?? null);
}

export function activeFluxerVoiceEncodeCodecs(): ReadonlyArray<VideoCodec> | null {
	const room = globalThis.window?._mediaEngine?.room;
	return room == null ? null : (fluxerVoiceRooms.get(room)?.encodeCodecs ?? null);
}

export function watchActiveFluxerVoiceLoweredFrameRate(
	sender: object,
	listener: (frameRate: number | null) => void,
): () => void {
	const info = activeFluxerVoiceRoomInfo();
	const handle = info?.senderHandle(sender) ?? null;
	return info === undefined || handle === null ? () => {} : info.watchLoweredFrameRate(handle, listener);
}

export function showActiveFluxerVoiceLocalVideoPreviews(video: HTMLMediaElement): () => void {
	return activeFluxerVoiceRoomInfo()?.showLocalVideoPreviews(video) ?? (() => {});
}

export function activeFluxerVoiceNativeScreenShare(): NativeScreenShareFactory | null {
	return activeFluxerVoiceRoomInfo()?.nativeScreenShare ?? null;
}

function activeFluxerVoiceRoomInfo(): FluxerVoiceRoomInfo | undefined {
	const room = globalThis.window?._mediaEngine?.room;
	return room == null ? undefined : fluxerVoiceRooms.get(room);
}

export function activeFluxerVoiceQualityLimits(): FluxerVoiceQualityLimits | null {
	const info = activeFluxerVoiceRoomInfo();
	if (info === undefined) return null;
	info.qualityVersion.get();
	return info.quality.current;
}

export function activeFluxerVoiceQualityNotice(): FluxerVoiceQualityNotice | null {
	const info = activeFluxerVoiceRoomInfo();
	if (info === undefined) return null;
	info.qualityVersion.get();
	return info.quality.notice;
}

export function dismissActiveFluxerVoiceQualityNotice(): void {
	activeFluxerVoiceRoomInfo()?.quality.dismissNotice();
}

export function setActiveFluxerVoiceWatchedStreamKeys(keys: ReadonlyArray<string>): boolean {
	const info = activeFluxerVoiceRoomInfo();
	if (info === undefined) return false;
	info.streamWatch.setWatchedStreamKeys(keys);
	return true;
}

export const VoiceRoomEngine = Object.freeze({
	SFU: 'sfu',
	MESH: 'mesh',
	FLUXER_VOICE: 'fluxerVoice',
} as const);

export type VoiceRoomEngine = (typeof VoiceRoomEngine)[keyof typeof VoiceRoomEngine];

export function voiceServerUpdateEngine(fluxerVoice: boolean, hasIceServers: boolean): VoiceRoomEngine {
	if (fluxerVoice) return VoiceRoomEngine.FLUXER_VOICE;
	if (hasIceServers) return VoiceRoomEngine.MESH;
	return VoiceRoomEngine.SFU;
}

export function selectFluxerVoiceEngineRefusal(
	fluxerVoice: boolean,
	isChannelMove: boolean,
	currentEngine: VoiceRoomEngine | null,
): FluxerVoiceAppFailure | null {
	if (isChannelMove || currentEngine === null) return null;
	if (fluxerVoice && currentEngine === VoiceRoomEngine.MESH) return FluxerVoiceAppFailure.MESH_CONVERSION_REFUSED;
	if (!fluxerVoice && currentEngine === VoiceRoomEngine.FLUXER_VOICE) return FluxerVoiceAppFailure.ENGINE_MISMATCH;
	return null;
}
