// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	FluxerVoiceControlOptions,
	FluxerVoiceControlResult,
	FluxerVoiceService,
} from '@app/api/infrastructure/FluxerVoiceService';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import {VOICE_MIG_LEASE_CALL_TIMEOUT_MS} from '@app/api/voice/ops/VoiceOpsLease';
import {voiceOpsControlRequestsTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import type {VoiceQosNodeRef} from '@app/api/voice/qos/VoiceQosControlClient';
import {
	VOICE_MIGRATE_CAPABILITY,
	type VoiceOpsAdminState,
	type VoiceOpsMigrateMode,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {
	MigEventsPageSchema,
	MigHandedOffSchema,
	MigInventoryPageSchema,
	MigLeaseResultsSchema,
	MigParticipantResultsSchema,
	MigPreparedSchema,
	type MigRefusal,
	MigSpanReadySchema,
	MigStandbyResultsSchema,
	type MigStatusReply,
	MigStatusReplySchema,
} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import {z} from 'zod';

export type VoiceOpsNodeRef = VoiceQosNodeRef;

export function voiceOpsHoldsRoom(room: MigStatusReply['room']): room is NonNullable<MigStatusReply['room']> {
	return room !== undefined && room.topology_epoch > 0;
}

export function voiceOpsFailureReason(result: VoiceOpsCallResult<unknown>): string | null {
	if (result.status === 'ok') return null;
	return result.status === 'refused' ? result.refusal.error : `error:${result.errorCode}`;
}

const IgnoredSchema = z.unknown();
const DEFAULT_TIMEOUT_MS = 2_000;
const LINK_TIMEOUT_MS = 10_000;
const HANDOFF_TIMEOUT_MS = 3_000;

export type VoiceOpsCallResult<T> =
	| {status: 'ok'; value: T}
	| {status: 'refused'; refusal: MigRefusal}
	| {status: 'error'; errorCode: string; retryable: boolean};

interface VoiceOpsLinkPeer {
	server_id: string;
	address: string;
	certificate_hashes: Array<string>;
}

export interface VoiceOpsLinkGrant {
	secret: string;
	generation: number;
	peer: VoiceOpsLinkPeer;
	ttl_s: number;
}

export interface VoiceOpsMoveTargetNode {
	server_id: string;
	endpoint: string;
	certificate_hashes: Array<string>;
	region_id: string;
	native_desktop: boolean;
}

export interface VoiceOpsParticipantItem {
	user_id: string;
	conn: string;
	mode: 'seamless' | 'legacy';
	token?: string;
	standby?: {node: Omit<VoiceOpsMoveTargetNode, 'native_desktop'>; token: string};
}

export interface VoiceOpsStandbyItem {
	user_id: string;
	conn: string;
	owner_epoch: number;
	move_id: string;
	standby: {node: Omit<VoiceOpsMoveTargetNode, 'native_desktop'>; token: string};
}

export type VoiceOpsMoveReason = 'maintenance' | 'balance' | 'operator' | 'region';
export type VoiceOpsAbortReason =
	| 'cancelled'
	| 'target_failed'
	| 'source_failed'
	| 'deadline'
	| 'preempted'
	| 'operator';

export class VoiceOpsNodeClient {
	constructor(
		private readonly fluxerVoice: Pick<FluxerVoiceService, 'control' | 'ping'>,
		private readonly nodeLoad: Pick<FluxerVoiceNodeLoad, 'ensureCapability' | 'resample'>,
	) {}

	supports(node: VoiceOpsNodeRef): Promise<boolean> {
		return this.nodeLoad.ensureCapability(this.fluxerVoice, node, VOICE_MIGRATE_CAPABILITY);
	}

	nodeState(
		node: VoiceOpsNodeRef,
		body: {nv: [number, number]; admin_state: VoiceOpsAdminState; migrate_mode: VoiceOpsMigrateMode},
	) {
		return this.send(node, 'mig_node_state', body, IgnoredSchema);
	}

	inventory(node: VoiceOpsNodeRef, body: {cursor?: string; limit?: number; room?: string}) {
		return this.send(node, 'mig_inventory', body, MigInventoryPageSchema);
	}

	prepare(
		node: VoiceOpsNodeRef,
		body: {
			move_id: string;
			room: string;
			topology_epoch: number;
			source: string;
			link: VoiceOpsLinkGrant;
			reservation: {sessions: number; ingress_bps: number; egress_bps: number};
			expires_in_ms: number;
			fence: number;
			ssrcs: Array<number>;
			cross?: boolean;
		},
	) {
		return this.send(node, 'mig_prepare', body, MigPreparedSchema);
	}

	link(
		node: VoiceOpsNodeRef,
		body: {
			move_id: string;
			room: string;
			topology_epoch: number;
			home_epoch: number;
			link: VoiceOpsLinkGrant;
			target_hpke_pub: string;
			fence: number;
			cross?: boolean;
		},
	) {
		return this.send(node, 'mig_link', body, MigSpanReadySchema, {timeoutMs: LINK_TIMEOUT_MS});
	}

	handoff(
		node: VoiceOpsNodeRef,
		body: {move_id: string; room: string; to: string; home_epoch: number; topology_epoch: number; fence: number},
	) {
		return this.send(node, 'mig_handoff', body, MigHandedOffSchema, {timeoutMs: HANDOFF_TIMEOUT_MS});
	}

	demote(
		node: VoiceOpsNodeRef,
		body: {move_id?: string; room: string; home_epoch: number; topology_epoch: number; fence: number},
	) {
		return this.send(node, 'mig_demote', body, IgnoredSchema);
	}

	promote(
		node: VoiceOpsNodeRef,
		body: {
			move_id?: string;
			room: string;
			home_epoch: number;
			topology_epoch: number;
			cause: 'handoff' | 'rescue' | 'settle';
			fence: number;
		},
	) {
		return this.send(node, 'mig_promote', body, IgnoredSchema);
	}

	participants(
		node: VoiceOpsNodeRef,
		body: {
			move_id: string;
			room: string;
			topology_epoch: number;
			target: Omit<VoiceOpsMoveTargetNode, 'native_desktop'>;
			reason: VoiceOpsMoveReason;
			items: Array<VoiceOpsParticipantItem>;
			deadline_ms: number;
			fence: number;
		},
	) {
		return this.send(node, 'mig_participants', body, MigParticipantResultsSchema);
	}

	standby(node: VoiceOpsNodeRef, body: {room: string; reason: VoiceOpsMoveReason; items: Array<VoiceOpsStandbyItem>}) {
		return this.send(node, 'mig_standby', body, MigStandbyResultsSchema);
	}

	abort(
		node: VoiceOpsNodeRef,
		body: {
			move_id: string;
			room: string;
			topology_epoch: number;
			reason: VoiceOpsAbortReason;
			finish_in_flight: boolean;
			fence: number;
		},
	) {
		return this.send(node, 'mig_abort', body, IgnoredSchema);
	}

	unlink(node: VoiceOpsNodeRef, body: {room: string; topology_epoch: number; fence: number}) {
		return this.send(node, 'mig_unlink', body, IgnoredSchema);
	}

	lease(node: VoiceOpsNodeRef, rooms: Array<{room: string; home_epoch: number}>, leaseMs: number) {
		return this.send(node, 'mig_lease', {rooms, lease_ms: leaseMs}, MigLeaseResultsSchema, {
			timeoutMs: VOICE_MIG_LEASE_CALL_TIMEOUT_MS,
			retry: false,
		});
	}

	status(node: VoiceOpsNodeRef, body: {room: string} | {peer: string}) {
		return this.send(node, 'mig_status', body, MigStatusReplySchema);
	}

	events(node: VoiceOpsNodeRef, sinceSeq: number, limit: number) {
		return this.send(node, 'mig_events', {since_seq: sinceSeq, limit}, MigEventsPageSchema);
	}

	async evacuate(node: VoiceOpsNodeRef): Promise<VoiceOpsCallResult<unknown>> {
		const result = await this.fluxerVoice.control(node, 'mig_evacuate', {}, IgnoredSchema, {
			timeoutMs: DEFAULT_TIMEOUT_MS,
		});
		if (result.status === 'ok') {
			voiceOpsControlRequestsTotal.inc('method="mig_evacuate",outcome="ok"');
			return result;
		}
		if (result.errorCode === 'not_found' || result.errorCode === 'http_404') {
			voiceOpsControlRequestsTotal.inc('method="mig_evacuate",outcome="unsupported"');
			return {status: 'error', errorCode: 'unsupported', retryable: false};
		}
		voiceOpsControlRequestsTotal.inc('method="mig_evacuate",outcome="error"');
		return {status: 'error', errorCode: result.errorCode, retryable: result.retryable};
	}

	private async send<T>(
		node: VoiceOpsNodeRef,
		method: string,
		payload: object,
		schema: z.ZodType<T>,
		options: FluxerVoiceControlOptions = {timeoutMs: DEFAULT_TIMEOUT_MS},
	): Promise<VoiceOpsCallResult<T>> {
		if (!(await this.supports(node))) {
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="unsupported"`);
			return {status: 'error', errorCode: 'unsupported', retryable: false};
		}
		const result: FluxerVoiceControlResult<T> = await this.fluxerVoice.control(
			node,
			method,
			payload as Record<string, unknown>,
			schema,
			options,
		);
		if (result.status === 'ok') {
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="ok"`);
			return result;
		}
		if (result.refusal !== undefined) {
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="refused"`);
			return {status: 'refused', refusal: result.refusal};
		}
		if (result.errorCode === 'not_found' || result.errorCode === 'http_404') {
			await this.nodeLoad.resample(this.fluxerVoice, node);
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="unsupported"`);
			return {status: 'error', errorCode: 'unsupported', retryable: false};
		}
		voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="error"`);
		return {status: 'error', errorCode: result.errorCode, retryable: result.retryable};
	}
}
