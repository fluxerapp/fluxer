// SPDX-License-Identifier: AGPL-3.0-or-later

import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {VOICE_MIGRATE_CAPABILITY} from '@fluxer/constants/src/VoiceOpsConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const POD_PREFIX = 'voice:api:pods';
const POD_INDEX_KEY = 'voice:api:pod_index';
export const VOICE_API_POD_HEARTBEAT_MS = 10_000;
const VOICE_API_POD_TTL_SECONDS = 30;
export const VOICE_API_CAPABILITIES = [VOICE_MIGRATE_CAPABILITY] as const;

export interface VoiceApiPod {
	pod: string;
	role: 'api' | 'worker';
	build: string;
	capabilities: Array<string>;
	at: number;
}

function voiceApiPodKey(pod: string): string {
	return `${POD_PREFIX}:${pod}`;
}

function parsePod(raw: string | null): VoiceApiPod | null {
	const record = raw === null ? null : parseJsonRecord(raw);
	if (record === null) return null;
	const {pod, role, build, capabilities, at} = record;
	if (
		typeof pod !== 'string' ||
		(role !== 'api' && role !== 'worker') ||
		typeof build !== 'string' ||
		!Array.isArray(capabilities) ||
		typeof at !== 'number'
	) {
		return null;
	}
	return {
		pod,
		role,
		build,
		capabilities: capabilities.filter((entry): entry is string => typeof entry === 'string'),
		at,
	};
}

export interface VoiceApiReadiness {
	ready: boolean;
	pods: Array<VoiceApiPod>;
	lagging: Array<string>;
}

export class VoiceOpsBuildRegistry {
	constructor(
		private readonly kvClient: Pick<IKVProvider, 'setex' | 'sadd' | 'smembers' | 'srem' | 'mget' | 'del'>,
		private readonly now: () => number = Date.now,
	) {}

	async heartbeat(pod: Omit<VoiceApiPod, 'at'>): Promise<void> {
		const record: VoiceApiPod = {...pod, at: this.now()};
		await this.kvClient.setex(voiceApiPodKey(pod.pod), VOICE_API_POD_TTL_SECONDS, JSON.stringify(record));
		await this.kvClient.sadd(POD_INDEX_KEY, pod.pod);
	}

	async leave(pod: string): Promise<void> {
		await this.kvClient.del(voiceApiPodKey(pod));
		await this.kvClient.srem(POD_INDEX_KEY, pod);
	}

	async live(): Promise<Array<VoiceApiPod>> {
		const members = await this.kvClient.smembers(POD_INDEX_KEY);
		if (members.length === 0) return [];
		const raws = await this.kvClient.mget(...members.map(voiceApiPodKey));
		const pods: Array<VoiceApiPod> = [];
		const gone: Array<string> = [];
		members.forEach((member, index) => {
			const pod = parsePod(raws[index] ?? null);
			if (pod === null) gone.push(member);
			else pods.push(pod);
		});
		if (gone.length > 0) await this.kvClient.srem(POD_INDEX_KEY, ...gone);
		return pods.sort((left, right) => (left.pod < right.pod ? -1 : 1));
	}

	async readiness(): Promise<VoiceApiReadiness> {
		const pods = await this.live();
		const lagging = pods.filter((pod) => !pod.capabilities.includes(VOICE_MIGRATE_CAPABILITY)).map((pod) => pod.pod);
		return {ready: pods.length > 0 && lagging.length === 0, pods, lagging};
	}
}
