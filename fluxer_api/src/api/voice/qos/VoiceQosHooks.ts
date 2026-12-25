// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import type {FluxerVoicePlacementRequest} from '@app/api/voice/FluxerVoicePlacement';
import {VOICE_QOS_CLASS_DEFAULT} from '@fluxer/constants/src/VoiceQosConstants';

export type VoiceQosDirection = 'raise' | 'lower' | 'unknown';

export type VoiceQosScope =
	| {kind: 'user'; userId: string}
	| {kind: 'guild'; guildId: string}
	| {kind: 'channel'; channelId: string; guildId: string | null; channelEdit: boolean}
	| {kind: 'everyone'; direction: VoiceQosDirection}
	| {kind: 'session'; regionId: string; serverId: string; room: string; userId: string};

export interface VoiceQosEnqueuer {
	enqueue(scope: VoiceQosScope, epoch?: number): Promise<void>;
}

export interface VoiceQosRuntime extends VoiceQosEnqueuer {
	publishWrite(scope: VoiceQosScope): Promise<number>;
	roomClass?(request: FluxerVoicePlacementRequest): Promise<number>;
}

let runtime: VoiceQosRuntime | null = null;

export function setVoiceQosRuntime(next: VoiceQosRuntime | null): void {
	runtime = next;
}

export function voiceQosRoomClass(request: FluxerVoicePlacementRequest): Promise<number> {
	return runtime?.roomClass?.(request) ?? Promise.resolve(VOICE_QOS_CLASS_DEFAULT);
}

export function enqueueVoiceQos(scope: VoiceQosScope, epoch?: number): void {
	const target = runtime;
	if (target === null) return;
	try {
		target.enqueue(scope, epoch).catch((error: unknown) => {
			Logger.warn({error, scope: scope.kind}, 'fluxer_voice qos re-resolve failed');
		});
	} catch (error) {
		Logger.warn({error, scope: scope.kind}, 'fluxer_voice qos re-resolve failed');
	}
}

export async function recordVoiceQosWrite(scope: VoiceQosScope): Promise<void> {
	const target = runtime;
	if (target === null) return;
	let epoch: number | undefined;
	try {
		epoch = await target.publishWrite(scope);
	} catch (error) {
		Logger.warn({error, scope: scope.kind}, 'fluxer_voice qos epoch publish failed');
	}
	enqueueVoiceQos(scope, epoch);
}

const USER_QOS_FIELDS = [
	'premium_flags',
	'premium_type',
	'premium_until',
	'premium_gift_extension_ends_at',
	'premium_grace_ends_at',
	'premium_lifetime_sequence',
	'flags',
	'bot',
] as const;

type UserQosRow = {user_id: {toString(): string}; traits?: ReadonlySet<string> | null} & Partial<
	Record<(typeof USER_QOS_FIELDS)[number], unknown>
>;

function sameValue(left: unknown, right: unknown): boolean {
	if (left instanceof Date || right instanceof Date) {
		return (left instanceof Date ? left.getTime() : left) === (right instanceof Date ? right.getTime() : right);
	}
	return (left ?? null) === (right ?? null);
}

function sameTraits(
	left: ReadonlySet<string> | null | undefined,
	right: ReadonlySet<string> | null | undefined,
): boolean {
	const a = left ?? new Set<string>();
	const b = right ?? new Set<string>();
	return a.size === b.size && [...a].every((trait) => b.has(trait));
}

export function enqueueVoiceQosForUserChange(previous: UserQosRow | null, updated: UserQosRow): void {
	if (previous === null) return;
	const changed =
		!sameTraits(previous.traits, updated.traits) ||
		USER_QOS_FIELDS.some((field) => !sameValue(previous[field], updated[field]));
	if (changed) enqueueVoiceQos({kind: 'user', userId: updated.user_id.toString()});
}
