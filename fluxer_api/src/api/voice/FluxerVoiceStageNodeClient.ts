// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	FluxerVoiceControlOptions,
	FluxerVoiceControlResult,
	FluxerVoiceService,
} from '@app/api/infrastructure/FluxerVoiceService';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import {voiceOpsControlRequestsTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import type {VoiceOpsCallResult, VoiceOpsLinkGrant, VoiceOpsNodeRef} from '@app/api/voice/ops/VoiceOpsNodeClient';
import {z} from 'zod';

export const VOICE_STAGE_CAPABILITY = 'stage.1';
export const VOICE_STAGE_CHILDREN_MAX = 4_096;

const VOICE_STAGE_NODE_ROLES = ['root', 'relay', 'leaf'] as const;
export type VoiceStageNodeRole = (typeof VOICE_STAGE_NODE_ROLES)[number];
const VOICE_STAGE_PARENT_FAULT_KINDS = ['lapsed', 'unreachable'] as const;

const DEFAULT_TIMEOUT_MS = 2_000;
const ATTACH_TIMEOUT_MS = 5_000;

const ServerIdSchema = z.string().min(1).max(128);

const VoiceStageParentFaultSchema = z.strictObject({
	kind: z.enum(VOICE_STAGE_PARENT_FAULT_KINDS),
	peer: ServerIdSchema,
	for_ms: z.number().int().min(0),
});
const VoiceStageStatusSchema = z.strictObject({
	room: z.string().min(1),
	tree_epoch: z.number().int().min(1),
	root_epoch: z.number().int().min(1),
	role: z.enum(VOICE_STAGE_NODE_ROLES),
	parent: ServerIdSchema.optional(),
	children: z.array(ServerIdSchema).max(VOICE_STAGE_CHILDREN_MAX),
	listeners: z.number().int().min(0),
	speakers: z.number().int().min(0),
	local_speakers: z.number().int().min(0).optional(),
	egress_bps: z.number().int().min(0),
	parent_fault: VoiceStageParentFaultSchema.optional(),
});
export type VoiceStageStatus = z.infer<typeof VoiceStageStatusSchema>;

const IgnoredSchema = z.unknown();

export interface VoiceStageAttachBody {
	room: string;
	tree_epoch: number;
	root_epoch: number;
	role: VoiceStageNodeRole;
	parent?: VoiceOpsLinkGrant;
	child?: VoiceOpsLinkGrant;
}

export class FluxerVoiceStageNodeClient {
	constructor(
		private readonly fluxerVoice: Pick<FluxerVoiceService, 'control' | 'ping'>,
		private readonly nodeLoad: Pick<FluxerVoiceNodeLoad, 'ensureCapability' | 'resample'>,
	) {}

	supports(node: VoiceOpsNodeRef): Promise<boolean> {
		return this.nodeLoad.ensureCapability(this.fluxerVoice, node, VOICE_STAGE_CAPABILITY);
	}

	attach(node: VoiceOpsNodeRef, body: VoiceStageAttachBody) {
		return this.send(node, 'stage_attach', {...body}, IgnoredSchema, {timeoutMs: ATTACH_TIMEOUT_MS});
	}

	detach(node: VoiceOpsNodeRef, body: {room: string; tree_epoch: number}) {
		return this.send(node, 'stage_detach', body, IgnoredSchema);
	}

	status(node: VoiceOpsNodeRef, body: {room: string}) {
		return this.send(node, 'stage_status', body, VoiceStageStatusSchema);
	}

	private async send<T>(
		node: VoiceOpsNodeRef,
		method: string,
		payload: Record<string, unknown>,
		schema: z.ZodType<T>,
		options: FluxerVoiceControlOptions = {timeoutMs: DEFAULT_TIMEOUT_MS},
	): Promise<VoiceOpsCallResult<T>> {
		if (!(await this.supports(node))) {
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="unsupported"`);
			return {status: 'error', errorCode: 'unsupported', retryable: false};
		}
		const result: FluxerVoiceControlResult<T> = await this.fluxerVoice.control(node, method, payload, schema, options);
		if (result.status === 'ok') {
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="ok"`);
			return result;
		}
		if (result.refusal !== undefined) {
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="refused"`);
			return {status: 'refused', refusal: result.refusal};
		}
		if (result.errorCode === 'http_404') {
			await this.nodeLoad.resample(this.fluxerVoice, node);
			voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="unsupported"`);
			return {status: 'error', errorCode: 'unsupported', retryable: false};
		}
		voiceOpsControlRequestsTotal.inc(`method="${method}",outcome="error"`);
		return {status: 'error', errorCode: result.errorCode, retryable: result.retryable};
	}
}
