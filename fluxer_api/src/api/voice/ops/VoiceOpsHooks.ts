// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import type {FluxerVoiceStageEngine} from '@app/api/voice/FluxerVoiceStageEngine';
import type {VoiceOpsGrantInputs} from '@app/api/voice/ops/VoiceOpsConnGrants';
import type {VoiceOpsEventGate} from '@app/api/voice/ops/VoiceOpsEventGate';
import {VOICE_OPS_NO_FOLLOW, type VoiceOpsFollowSet} from '@app/api/voice/ops/VoiceOpsFollow';
import type {VoiceOpsReplaceResult} from '@app/api/voice/ops/VoiceOpsLegacyReplace';
import type {VoiceOpsPinMatch} from '@app/api/voice/ops/VoiceOpsPins';
import {defaultVoiceOpsWeights} from '@app/api/voice/ops/VoiceOpsScoring';
import type {VoiceOpsSpillRequest} from '@app/api/voice/ops/VoiceOpsSpill';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {VoiceOpsAdminState, VoiceOpsWeights} from '@fluxer/constants/src/VoiceOpsConstants';

export interface VoiceOpsNodeRefLike {
	regionId: string;
	serverId: string;
}

export interface VoiceOpsPlacementNodeState {
	adminState: VoiceOpsAdminState;
	labels: ReadonlyArray<string>;
	recentMovesIn: number;
}

export const VOICE_OPS_UNMANAGED_NODE: VoiceOpsPlacementNodeState = {
	adminState: 'active',
	labels: [],
	recentMovesIn: 0,
};

export interface VoiceOpsPlacementHooks {
	prepare(): Promise<void>;
	eligible(serverId: string): boolean;
	nodeState(serverId: string): VoiceOpsPlacementNodeState;
	pins(room: string): VoiceOpsPinMatch;
	follow(room: string, userId: string): Promise<VoiceOpsFollowSet>;
	weights(): VoiceOpsWeights;
	steer<T extends {serverId: string}>(candidates: ReadonlyArray<T>, selectionKey: string): Array<T>;
	keepsRooms(serverId: string): boolean;
	home(room: string): Promise<VoiceOpsNodeRefLike | null>;
	ownerFor(room: string, userId: string, connectionId: string | null): Promise<VoiceOpsNodeRefLike | null>;
	staleRoom(room: string): Promise<void>;
	satellites(room: string): Promise<Array<VoiceOpsNodeRefLike>>;
	survivors(room: string): Promise<Array<VoiceOpsNodeRefLike>>;
	spill(request: VoiceOpsSpillRequest): Promise<VoiceOpsNodeRefLike | null>;
}

export interface VoiceOpsStoppingOutcome {
	evacuating: boolean;
	jobId: string | null;
}

export interface VoiceOpsRuntimeHooks {
	placement: VoiceOpsPlacementHooks;
	eventGate: Pick<VoiceOpsEventGate, 'judge'>;
	recordGrant(inputs: VoiceOpsGrantInputs): Promise<void>;
	recordStreamServer(connectionId: string, serverId: string): Promise<void>;
	nativeDesktopOf(connectionId: string): Promise<boolean | null>;
	grantServerOf(connectionId: string): Promise<{regionId: string; serverId: string} | null>;
	replaceResult(result: VoiceOpsReplaceResult): Promise<void>;
	legacyReplaceReady(): Promise<boolean>;
	tokenRpc(durationMs: number, minted: boolean): Promise<void>;
	sessionEnded(serverId: string, reason: string | null): Promise<void>;
	nodeStopping(server: VoiceServerRecord, stopGraceMs: number): Promise<VoiceOpsStoppingOutcome>;
	adminDraining(
		server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>,
		draining: boolean,
		actor: string,
		reason: string | null,
	): Promise<boolean>;
	operatorDraining(server: Pick<VoiceServerRecord, 'serverId'>): boolean;
	regionChanged(input: {
		guildId: GuildID | undefined;
		channelId: ChannelID;
		regionId: string | null;
		cause: string;
	}): Promise<boolean>;
	stage?: FluxerVoiceStageEngine | null;
}

let runtime: VoiceOpsRuntimeHooks | null = null;

export function setVoiceOpsRuntime(next: VoiceOpsRuntimeHooks | null): void {
	runtime = next;
}

export function voiceOpsRuntime(): VoiceOpsRuntimeHooks | null {
	return runtime;
}

export const voiceOpsPlacementHooks: VoiceOpsPlacementHooks = {
	async prepare() {
		await runtime?.placement.prepare();
	},
	eligible(serverId) {
		return runtime?.placement.eligible(serverId) ?? true;
	},
	nodeState(serverId) {
		return runtime?.placement.nodeState(serverId) ?? VOICE_OPS_UNMANAGED_NODE;
	},
	pins(room) {
		return runtime?.placement.pins(room) ?? {require: [], prefer: []};
	},
	async follow(room, userId) {
		return (await runtime?.placement.follow(room, userId)) ?? VOICE_OPS_NO_FOLLOW;
	},
	weights() {
		return runtime?.placement.weights() ?? defaultVoiceOpsWeights();
	},
	steer(candidates, selectionKey) {
		return runtime?.placement.steer(candidates, selectionKey) ?? [...candidates];
	},
	keepsRooms(serverId) {
		return runtime?.placement.keepsRooms(serverId) ?? true;
	},
	async home(room) {
		return (await runtime?.placement.home(room)) ?? null;
	},
	async ownerFor(room, userId, connectionId) {
		return (await runtime?.placement.ownerFor(room, userId, connectionId)) ?? null;
	},
	async staleRoom(room) {
		try {
			await runtime?.placement.staleRoom(room);
		} catch (error) {
			Logger.warn({error, room}, 'fluxer_voice stale room not queued for the reverse sweep');
		}
	},
	async satellites(room) {
		try {
			return (await runtime?.placement.satellites(room)) ?? [];
		} catch (error) {
			Logger.warn({error, room}, 'fluxer_voice span satellites unreadable');
			return [];
		}
	},
	async survivors(room) {
		try {
			return (await runtime?.placement.survivors(room)) ?? [];
		} catch (error) {
			Logger.warn({error, room}, 'fluxer_voice room survivors unreadable');
			return [];
		}
	},
	async spill(request) {
		try {
			return (await runtime?.placement.spill(request)) ?? null;
		} catch (error) {
			Logger.warn({error, room: request.room}, 'fluxer_voice span spill failed, the joiner stays on the home');
			return null;
		}
	},
};

export const voiceOpsEventGateHook: Pick<VoiceOpsEventGate, 'judge'> = {
	async judge(event, serverId) {
		return (await runtime?.eventGate.judge(event, serverId)) ?? {kind: 'legacy'};
	},
};

export async function recordVoiceOpsGrant(inputs: VoiceOpsGrantInputs): Promise<void> {
	const target = runtime;
	if (target === null) return;
	try {
		await target.recordGrant(inputs);
	} catch (error) {
		Logger.warn({error, connectionId: inputs.connectionId}, 'fluxer_voice move grant record failed');
	}
}

export async function recordVoiceOpsStreamServer(connectionId: string, serverId: string): Promise<void> {
	const target = runtime;
	if (target === null) return;
	try {
		await target.recordStreamServer(connectionId, serverId);
	} catch (error) {
		Logger.warn({error, connectionId}, 'fluxer_voice stream server record failed');
	}
}

export async function recordVoiceOpsTokenRpcTiming(durationMs: number, minted: boolean): Promise<void> {
	const target = runtime;
	if (target === null) return;
	try {
		await target.tokenRpc(durationMs, minted);
	} catch (error) {
		Logger.warn({error}, 'fluxer_voice move pacing feedback record failed');
	}
}

export async function recordVoiceOpsSessionEnded(serverId: string, reason: string | null): Promise<void> {
	const target = runtime;
	if (target === null) return;
	try {
		await target.sessionEnded(serverId, reason);
	} catch (error) {
		Logger.warn({error, serverId}, 'fluxer_voice canary session health record failed');
	}
}

export async function voiceOpsRegionChanged(
	input: Parameters<VoiceOpsRuntimeHooks['regionChanged']>[0],
): Promise<boolean> {
	const target = runtime;
	if (target === null) return false;
	try {
		return await target.regionChanged(input);
	} catch (error) {
		Logger.warn({error, channelId: input.channelId.toString()}, 'fluxer_voice region change move failed to start');
		return false;
	}
}

export async function voiceOpsNativeDesktopOf(connectionId: string): Promise<boolean | null> {
	const target = runtime;
	if (target === null) return null;
	try {
		return await target.nativeDesktopOf(connectionId);
	} catch (error) {
		Logger.warn({error, connectionId}, 'fluxer_voice previous native desktop grant unreadable');
		return null;
	}
}

export async function voiceOpsGrantServerOf(
	connectionId: string,
): Promise<{regionId: string; serverId: string} | null> {
	const target = runtime;
	if (target === null) return null;
	try {
		return await target.grantServerOf(connectionId);
	} catch (error) {
		Logger.warn({error, connectionId}, 'fluxer_voice grant server unreadable');
		return null;
	}
}

export async function voiceOpsReplaceResult(result: VoiceOpsReplaceResult): Promise<void> {
	const target = runtime;
	if (target === null) return;
	try {
		await target.replaceResult(result);
	} catch (error) {
		Logger.warn({error, connectionId: result.connectionId}, 'fluxer_voice voice server replace result not recorded');
	}
}

export async function voiceOpsLegacyReplaceReady(): Promise<boolean> {
	const target = runtime;
	if (target === null) return false;
	try {
		return await target.legacyReplaceReady();
	} catch (error) {
		Logger.warn({error}, 'Gateway voice server replace support unknown');
		return false;
	}
}
