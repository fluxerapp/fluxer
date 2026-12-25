// SPDX-License-Identifier: AGPL-3.0-or-later

export interface VoiceRoomCapacityVoiceState {
	readonly user_id: string;
	readonly self_video?: boolean;
	readonly fluxer_voice?: boolean;
}

export interface VoiceCameraUserCapInput {
	readonly voiceStates: Readonly<Record<string, VoiceRoomCapacityVoiceState>>;
	readonly currentUserId: string | null;
	readonly isOwnCameraEnabled: boolean;
	readonly cameraUserLimit: number;
}

export interface VoiceCameraParticipantLimitInput {
	readonly voiceStates: Readonly<Record<string, VoiceRoomCapacityVoiceState>>;
	readonly cameraUserLimit: number;
}

export interface VoiceChannelCapacityInput {
	readonly userLimit: number;
	readonly p2pLimit: number | null;
	readonly cameraUserLimit: number;
	readonly currentUserId: string | null;
	readonly isDirectCall: boolean;
	readonly isStage: boolean;
	readonly others: ReadonlyArray<VoiceRoomCapacityVoiceState>;
}

export function isFluxerVoiceRoomByVoiceStates(voiceStates: Iterable<VoiceRoomCapacityVoiceState>): boolean {
	let present = false;
	for (const voiceState of voiceStates) {
		if (voiceState.fluxer_voice !== true) return false;
		present = true;
	}
	return present;
}

function countDistinctCameraUsers(voiceStates: Iterable<VoiceRoomCapacityVoiceState>): number {
	const cameraUserIds = new Set<string>();
	for (const voiceState of voiceStates) {
		if (voiceState.self_video !== true) continue;
		if (voiceState.user_id.length === 0) continue;
		cameraUserIds.add(voiceState.user_id);
	}
	return cameraUserIds.size;
}

export function isCameraUserCapBlocked(input: VoiceCameraUserCapInput): boolean {
	if (input.isOwnCameraEnabled) return false;
	const voiceStates = Object.values(input.voiceStates);
	if (isFluxerVoiceRoomByVoiceStates(voiceStates)) return false;
	if (input.currentUserId !== null) {
		for (const voiceState of voiceStates) {
			if (voiceState.user_id === input.currentUserId && voiceState.self_video === true) return false;
		}
	}
	return countDistinctCameraUsers(voiceStates) >= input.cameraUserLimit;
}

export function isCameraParticipantLimitReached(input: VoiceCameraParticipantLimitInput): boolean {
	const voiceStates = Object.values(input.voiceStates);
	if (isFluxerVoiceRoomByVoiceStates(voiceStates)) return false;
	return voiceStates.length > input.cameraUserLimit;
}

export function isVoiceChannelFullForJoin(input: VoiceChannelCapacityInput): boolean {
	if (input.p2pLimit !== null) {
		const peers = input.isDirectCall
			? input.others.filter((voiceState) => voiceState.user_id !== input.currentUserId).length
			: input.others.length;
		if (peers >= input.p2pLimit) return true;
	}
	const cameraCapped =
		!input.isStage &&
		input.others.some((voiceState) => voiceState.self_video === true) &&
		!isFluxerVoiceRoomByVoiceStates(input.others);
	const cameraLimit = cameraCapped ? input.cameraUserLimit : 0;
	const limit =
		input.userLimit > 0 && cameraLimit > 0
			? Math.min(input.userLimit, cameraLimit)
			: Math.max(input.userLimit, cameraLimit);
	if (limit === 0) return false;
	const users = new Set<string>();
	for (const voiceState of input.others) {
		if (voiceState.user_id !== input.currentUserId) users.add(voiceState.user_id);
	}
	return users.size >= limit;
}
