// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceControlResult, FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import {Logger} from '@app/api/Logger';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import type {VoiceQosCapBounds} from '@app/api/voice/qos/VoiceQosClaim';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {
	VOICE_QOS_APPLY_ITEMS_MAX,
	VOICE_QOS_CAPABILITY,
	VOICE_QOS_DIGESTS_USERS_MAX,
	VOICE_QOS_EVENTS_PAGE_MAX,
	VOICE_QOS_SESSIONS_PAGE_MAX,
	type VoiceQosMode,
} from '@fluxer/constants/src/VoiceQosConstants';
import type {VoiceQosClaim} from '@fluxer/limits/src/VoiceQos';
import {
	VoiceQosAppliedNodePolicySchema,
	type VoiceQosEventsResponse,
	VoiceQosEventsResponseSchema,
	VoiceQosFrozenBySchema,
	VoiceQosNodeBoundsSchema,
	VoiceQosNodeDigestSchema,
	type VoiceQosNodeGuard,
	type VoiceQosNodeLadder,
	type VoiceQosNodeSummary,
	VoiceQosNodeSummarySchema,
	type VoiceQosNodeVersion,
	type VoiceQosSessionsResponse,
	VoiceQosSessionsResponseSchema,
	type VoiceQosSessionTelemetry,
} from '@fluxer/schema/src/domains/voice/VoiceQosSchemas';
import {z} from 'zod';

export type VoiceQosNodeRef = Pick<VoiceServerRecord, 'regionId' | 'serverId'>;

export type VoiceQosVersion = [number, number];

export type {VoiceQosClaim};

export interface VoiceQosApplyItem {
	room: string;
	user_id: string;
	conn?: string;
	qos: VoiceQosClaim;
	caps?: VoiceQosCapBounds;
}

export interface VoiceQosRoomPolicy {
	room: string;
	rv: VoiceQosVersion;
	video_ceiling_bps?: number;
	egress_budget_bps?: number;
	ingress_budget_bps?: number;
	mode?: VoiceQosMode;
}

interface VoiceQosNodeReserves {
	ingress_percent?: number;
	session_percent?: number;
}

export interface VoiceQosNodePolicy {
	nv: VoiceQosVersion;
	mode?: VoiceQosMode;
	freeze?: boolean;
	egress_budget_bps?: number;
	ingress_budget_bps?: number;
	thresholds?: VoiceQosNodeLadder;
	protected_share_max?: number;
	reserves?: VoiceQosNodeReserves;
	attestation_streams_max?: number;
	ladder?: VoiceQosNodeLadder;
	guard?: VoiceQosNodeGuard;
}

export interface VoiceQosSessionsQuery {
	room?: string;
	guild_prefix?: string;
	user_id?: string;
	tier?: string;
	min_class?: number;
	include_dm?: boolean;
	cursor?: string;
	limit?: number;
}

export interface VoiceQosDigestsRoom {
	room: string;
	user_ids: Array<string>;
}

export type VoiceQosAction = 'reset_strikes' | 'clear_ladder';

const VOICE_QOS_APPLY_OUTCOMES = ['applied', 'pending', 'full'] as const;
type VoiceQosApplyOutcome = (typeof VOICE_QOS_APPLY_OUTCOMES)[number];

const ApplyResultSchema = z.object({
	results: z
		.array(
			z.object({
				room: z.string(),
				user_id: z.string(),
				conn: z.string().optional(),
				outcome: z.enum(VOICE_QOS_APPLY_OUTCOMES),
				digests: z.array(VoiceQosNodeDigestSchema).optional(),
			}),
		)
		.max(VOICE_QOS_APPLY_ITEMS_MAX),
});

const SetRoomResultSchema = z.object({hosted: z.boolean(), applied: z.boolean()});

const SetNodeResultSchema = z.object({
	applied: z.boolean(),
	policy: VoiceQosAppliedNodePolicySchema,
	node_digest: VoiceQosNodeDigestSchema,
	bounds: VoiceQosNodeBoundsSchema,
	frozen_by: VoiceQosFrozenBySchema.nullable(),
});

const DigestsResultSchema = z.object({
	sessions: z.array(
		z.object({
			room: z.string(),
			user_id: z.string(),
			connection_id: z.string(),
			digest: VoiceQosNodeDigestSchema,
		}),
	),
	unreachable: z.array(z.string()),
});

const ActionResultSchema = z.object({duplicate: z.boolean(), sessions: z.number().int().min(0)});

export type VoiceQosApplyResult = z.infer<typeof ApplyResultSchema>;
export type VoiceQosRoomApplyResult = z.infer<typeof SetRoomResultSchema>;
export type VoiceQosNodeApplyResult = z.infer<typeof SetNodeResultSchema>;
export type VoiceQosActionResult = z.infer<typeof ActionResultSchema>;
export type VoiceQosDigestsPage = z.infer<typeof DigestsResultSchema>;
export type VoiceQosSessionRow = VoiceQosSessionTelemetry;
export type VoiceQosSessionsPage = VoiceQosSessionsResponse;
export type VoiceQosSummary = VoiceQosNodeSummary;
export type VoiceQosEventsPage = VoiceQosEventsResponse;

function voiceQosApplyOutcomes(
	items: ReadonlyArray<VoiceQosApplyItem>,
	result: VoiceQosApplyResult,
): Array<VoiceQosApplyOutcome> {
	return items.map((item, index) => {
		const row = result.results[index];
		const matches = row !== undefined && row.room === item.room && row.user_id === item.user_id;
		return matches ? row.outcome : 'full';
	});
}

export type VoiceQosItemResult = VoiceQosApplyOutcome | 'rejected' | 'failed' | 'unsupported';

export type VoiceQosApplySender = (
	items: ReadonlyArray<VoiceQosApplyItem>,
) => Promise<FluxerVoiceControlResult<VoiceQosApplyResult>>;

function isRejectedBatch(result: FluxerVoiceControlResult<unknown>): boolean {
	return result.status === 'error' && result.errorCode === 'http_400';
}

export async function applyVoiceQosItems(
	items: ReadonlyArray<VoiceQosApplyItem>,
	send: VoiceQosApplySender,
): Promise<Array<VoiceQosItemResult>> {
	if (items.length === 0) return [];
	const result = await send(items);
	if (result.status === 'ok') return voiceQosApplyOutcomes(items, result.value);
	if (isRejectedBatch(result)) {
		if (items.length === 1) {
			const [item] = items;
			Logger.warn({room: item!.room, userId: item!.user_id}, 'fluxer_voice node refused a qos claim as invalid');
			return ['rejected'];
		}
		const middle = Math.ceil(items.length / 2);
		return [
			...(await applyVoiceQosItems(items.slice(0, middle), send)),
			...(await applyVoiceQosItems(items.slice(middle), send)),
		];
	}
	const unsupported = result.errorCode === 'unsupported' || result.serverMissing === true;
	return items.map(() => (unsupported ? 'unsupported' : 'failed'));
}

const UNSUPPORTED: FluxerVoiceControlResult<never> = {status: 'error', errorCode: 'unsupported', retryable: false};

function isMissingMethod(result: FluxerVoiceControlResult<unknown>): boolean {
	return result.status === 'error' && (result.errorCode === 'not_found' || result.errorCode === 'http_404');
}

export function compareVoiceQosVersion(left: VoiceQosVersion, right: VoiceQosVersion): number {
	return left[0] - right[0] || left[1] - right[1];
}

export function voiceQosVersionOf(version: VoiceQosNodeVersion): VoiceQosVersion {
	return [version.epoch, version.hlc];
}

export function voiceQosNodeDigest(claimDigest: string): string {
	return Buffer.from(claimDigest, 'base64url').toString('hex');
}

export class VoiceQosControlClient {
	constructor(
		private readonly fluxerVoice: Pick<FluxerVoiceService, 'control' | 'ping'>,
		private readonly nodeLoad: Pick<FluxerVoiceNodeLoad, 'ensureCapability' | 'resample'>,
	) {}

	supports(node: VoiceQosNodeRef): Promise<boolean> {
		return this.nodeLoad.ensureCapability(this.fluxerVoice, node, VOICE_QOS_CAPABILITY);
	}

	apply(
		node: VoiceQosNodeRef,
		items: ReadonlyArray<VoiceQosApplyItem>,
	): Promise<FluxerVoiceControlResult<VoiceQosApplyResult>> {
		if (items.length === 0 || items.length > VOICE_QOS_APPLY_ITEMS_MAX) {
			throw new Error(`qos_apply takes 1 to ${VOICE_QOS_APPLY_ITEMS_MAX} items, got ${items.length}`);
		}
		return this.send(node, 'qos_apply', {items}, ApplyResultSchema);
	}

	setRoom(
		node: VoiceQosNodeRef,
		policy: VoiceQosRoomPolicy,
	): Promise<FluxerVoiceControlResult<VoiceQosRoomApplyResult>> {
		return this.send(node, 'qos_set_room', {...policy}, SetRoomResultSchema);
	}

	setNode(
		node: VoiceQosNodeRef,
		policy: VoiceQosNodePolicy,
	): Promise<FluxerVoiceControlResult<VoiceQosNodeApplyResult>> {
		return this.send(node, 'qos_set_node', {...policy}, SetNodeResultSchema);
	}

	sessions(
		node: VoiceQosNodeRef,
		query: VoiceQosSessionsQuery,
	): Promise<FluxerVoiceControlResult<VoiceQosSessionsPage>> {
		const limit = Math.min(query.limit ?? VOICE_QOS_SESSIONS_PAGE_MAX, VOICE_QOS_SESSIONS_PAGE_MAX);
		return this.send(node, 'qos_sessions', {...query, limit}, VoiceQosSessionsResponseSchema);
	}

	digests(
		node: VoiceQosNodeRef,
		rooms: ReadonlyArray<VoiceQosDigestsRoom>,
	): Promise<FluxerVoiceControlResult<VoiceQosDigestsPage>> {
		const users = rooms.reduce((total, entry) => total + entry.user_ids.length, 0);
		if (users === 0 || users > VOICE_QOS_DIGESTS_USERS_MAX) {
			throw new Error(`qos_digests takes 1 to ${VOICE_QOS_DIGESTS_USERS_MAX} users, got ${users}`);
		}
		return this.send(node, 'qos_digests', {rooms}, DigestsResultSchema);
	}

	summary(node: VoiceQosNodeRef): Promise<FluxerVoiceControlResult<VoiceQosSummary>> {
		return this.send(node, 'qos_summary', {}, VoiceQosNodeSummarySchema);
	}

	events(
		node: VoiceQosNodeRef,
		sinceSeq: number,
		limit = VOICE_QOS_EVENTS_PAGE_MAX,
	): Promise<FluxerVoiceControlResult<VoiceQosEventsPage>> {
		const body = {since_seq: sinceSeq, limit: Math.min(limit, VOICE_QOS_EVENTS_PAGE_MAX)};
		return this.send(node, 'qos_events', body, VoiceQosEventsResponseSchema);
	}

	action(
		node: VoiceQosNodeRef,
		params: {actionId: string; room: string; userId: string; action: VoiceQosAction},
	): Promise<FluxerVoiceControlResult<VoiceQosActionResult>> {
		return this.send(
			node,
			'qos_action',
			{action_id: params.actionId, room: params.room, user_id: params.userId, action: params.action},
			ActionResultSchema,
		);
	}

	private async send<T>(
		node: VoiceQosNodeRef,
		method: string,
		payload: Record<string, unknown>,
		schema: z.ZodType<T>,
	): Promise<FluxerVoiceControlResult<T>> {
		if (!(await this.supports(node))) return UNSUPPORTED;
		const result = await this.fluxerVoice.control(node, method, payload, schema);
		if (!isMissingMethod(result)) return result;
		await this.nodeLoad.resample(this.fluxerVoice, node);
		return UNSUPPORTED;
	}
}
