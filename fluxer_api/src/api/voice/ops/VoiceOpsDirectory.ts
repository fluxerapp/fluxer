// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import {voiceOpsNodeBusyPermille} from '@app/api/voice/ops/VoiceOpsBreaker';
import type {VoiceOpsConfig} from '@app/api/voice/ops/VoiceOpsConfig';
import type {VoiceOpsNodeStates, VoiceOpsOperatorState} from '@app/api/voice/ops/VoiceOpsNodeStates';
import type {VoiceOpsNodeQos, VoiceOpsNodeView} from '@app/api/voice/ops/VoiceOpsScoring';
import {voiceSpanLinkMinor} from '@app/api/voice/ops/VoiceOpsSpanBudget';
import type {VoiceQosControlClient, VoiceQosNodeRef} from '@app/api/voice/qos/VoiceQosControlClient';
import type {VoiceAvailabilityService} from '@app/api/voice/VoiceAvailabilityService';
import type {VoiceRegionRecord, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {VoiceTopology} from '@app/api/voice/VoiceTopology';
import {
	VOICE_MIGRATE_CAPABILITY,
	VOICE_MIGRATE_LINK_CAPABILITY_PREFIX,
	VOICE_MIGRATE_LINK_PROTO_MAJOR,
	VOICE_REMOVE_MOVED_CAPABILITY,
} from '@fluxer/constants/src/VoiceOpsConstants';

const SUMMARY_MAX_AGE_MS = 10_000;

export interface VoiceOpsNodeInfo {
	serverId: string;
	regionId: string;
	endpoint: string;
	clientCertificateHashes: Array<string>;
	linkAddress: string | null;
	linkHashes: Array<string>;
	linkMinor: number | null;
	migrateCapable: boolean;
	closesMovedToRejoin: boolean;
	bootId: string | null;
	build: string | null;
}

export interface VoiceOpsMovingParticipantInfo {
	conn: string;
	camera: boolean;
	screen: boolean;
	talkBps: number;
	class: number;
}

interface SummaryReading {
	qos: VoiceOpsNodeQos;
	readAt: number;
}

const GATEWAY_SCHEMES: Readonly<Record<string, string>> = {
	'ws:': 'ws:',
	'wss:': 'wss:',
	'http:': 'ws:',
	'https:': 'wss:',
};

function voiceOpsGatewayEndpoint(endpoint: string): string | null {
	try {
		const url = new URL(endpoint);
		const scheme = GATEWAY_SCHEMES[url.protocol];
		if (scheme === undefined || url.hostname === '') return null;
		return `${scheme}//${url.host}${url.pathname.replace(/\/+$/, '')}`;
	} catch {
		return null;
	}
}

function voiceOpsLinkMajor(capabilities: ReadonlyArray<string>): number | null {
	return capabilities.some((capability) => capability.startsWith(VOICE_MIGRATE_LINK_CAPABILITY_PREFIX))
		? VOICE_MIGRATE_LINK_PROTO_MAJOR
		: null;
}

type DirectoryTopology = Pick<
	VoiceTopology,
	'listFluxerVoiceServers' | 'getFluxerVoiceServer' | 'getAllRegions' | 'getServerIdRegion'
>;
type DirectoryAvailability = Pick<VoiceAvailabilityService, 'isServerDown' | 'getServerConnectionCount'>;
type DirectoryNodeLoad = Pick<
	FluxerVoiceNodeLoad,
	| 'migrate'
	| 'mediaTransport'
	| 'linkPins'
	| 'capability'
	| 'capabilityList'
	| 'adjustedReport'
	| 'sessionsBudget'
	| 'isAtSoftLimit'
>;

export type VoiceOpsViewNodeLoad = Pick<
	FluxerVoiceNodeLoad,
	'migrate' | 'mediaTransport' | 'linkPins' | 'capabilityList' | 'adjustedReport' | 'sessionsBudget' | 'isAtSoftLimit'
>;

function voiceOpsLinkPins(
	nodeLoad: Pick<FluxerVoiceNodeLoad, 'mediaTransport' | 'linkPins'>,
	server: VoiceServerRecord,
): ReadonlyArray<string> {
	const pins = nodeLoad.linkPins(server);
	if (pins.length > 0) return pins;
	const transport = nodeLoad.mediaTransport(server);
	return transport?.quic_tls_authentication.mode === 'certificate_hash'
		? transport.quic_tls_authentication.leaf_certificate_sha256s
		: [];
}

export interface VoiceOpsNodeViewInputs {
	down: boolean;
	state: Pick<VoiceOpsOperatorState, 'adminState' | 'labels'>;
	region: Pick<VoiceRegionRecord, 'latitude' | 'longitude'> | null;
	qos: VoiceOpsNodeQos | null;
	canary: boolean;
	importing: boolean;
	recentMovesIn: number;
	connections: number | null;
}

function atConnectionSoftLimit(server: VoiceServerRecord, connections: number | null): boolean {
	const limit = server.softConnectionLimit;
	return limit !== null && limit > 0 && connections !== null && connections >= limit;
}

export function voiceOpsNodeView(
	server: VoiceServerRecord,
	nodeLoad: VoiceOpsViewNodeLoad,
	inputs: VoiceOpsNodeViewInputs,
): VoiceOpsNodeView {
	const report = nodeLoad.adjustedReport(server);
	const migrate = nodeLoad.migrate(server);
	const capabilities = nodeLoad.capabilityList(server);
	const transport = nodeLoad.mediaTransport(server);
	return {
		regionId: server.regionId,
		serverId: server.serverId,
		latitude: server.latitude ?? inputs.region?.latitude ?? null,
		longitude: server.longitude ?? inputs.region?.longitude ?? null,
		up: server.isActive && !inputs.down,
		selfDraining: server.draining,
		adminState: inputs.state.adminState,
		migrateCapable: capabilities.includes(VOICE_MIGRATE_CAPABILITY),
		linkMajor: voiceOpsLinkMajor(capabilities),
		linkReady:
			transport !== null && voiceOpsLinkPins(nodeLoad, server).length > 0 && voiceOpsLinkMajor(capabilities) !== null,
		importingForDrain: inputs.importing,
		softLimited: nodeLoad.isAtSoftLimit(server) || atConnectionSoftLimit(server, inputs.connections),
		pendingSaturated: report?.pendingSocketsHeadroom == null ? null : report.pendingSocketsHeadroom === 0,
		build: migrate?.build ?? null,
		canary: inputs.canary,
		labels: inputs.state.labels,
		sessions: report?.sessions ?? null,
		sessionsMax: nodeLoad.sessionsBudget(server),
		egressBps: report?.egressBps ?? null,
		egressBudgetBps: report?.egressBudgetBps ?? null,
		ingressBps: null,
		ingressBudgetBps: null,
		sessionReservePercent: numberBound(inputs.qos?.bounds, 'session_reserve_percent'),
		ingressReservePercent: numberBound(inputs.qos?.bounds, 'ingress_reserve_percent'),
		qos: inputs.qos,
		recentMovesIn: inputs.recentMovesIn,
	};
}

export class VoiceOpsDirectory {
	private summaries = new Map<string, SummaryReading>();
	private recentMovesIn = new Map<string, number>();
	private importing = new Set<string>();

	constructor(
		private readonly topology: DirectoryTopology,
		private readonly nodeLoad: DirectoryNodeLoad,
		private readonly availability: DirectoryAvailability,
		private readonly states: Pick<VoiceOpsNodeStates, 'cached' | 'refresh'>,
		private readonly qos: Pick<VoiceQosControlClient, 'summary' | 'sessions'> | null,
		private readonly config: Pick<VoiceOpsConfig, 'cachedSnapshot'>,
		private readonly now: () => number = Date.now,
	) {}

	server(serverId: string): VoiceServerRecord | null {
		const regionId = this.topology.getServerIdRegion(serverId);
		if (typeof regionId !== 'string') return null;
		return this.topology.getFluxerVoiceServer(regionId, serverId);
	}

	up(serverId: string): boolean {
		const server = this.server(serverId);
		return server?.isActive === true && !this.availability.isServerDown(server);
	}

	ref(serverId: string): VoiceQosNodeRef | null {
		const server = this.server(serverId);
		return server === null ? null : {regionId: server.regionId, serverId: server.serverId};
	}

	info(serverId: string): VoiceOpsNodeInfo | null {
		const server = this.server(serverId);
		if (server === null) return null;
		const transport = this.nodeLoad.mediaTransport(server);
		const hashes =
			transport?.quic_tls_authentication.mode === 'certificate_hash'
				? [...transport.quic_tls_authentication.leaf_certificate_sha256s]
				: [];
		const linkHashes = transport === null ? [] : [...voiceOpsLinkPins(this.nodeLoad, server)];
		const migrate = this.nodeLoad.migrate(server);
		return {
			serverId,
			regionId: server.regionId,
			endpoint: voiceOpsGatewayEndpoint(server.endpoint) ?? '',
			clientCertificateHashes: hashes,
			linkAddress: transport === null ? null : `${transport.hostname}:${transport.quic_port}`,
			linkHashes,
			linkMinor: voiceSpanLinkMinor(this.nodeLoad.capabilityList(server)),
			migrateCapable: this.nodeLoad.capability(server, VOICE_MIGRATE_CAPABILITY) === 'supported',
			closesMovedToRejoin: this.nodeLoad.capability(server, VOICE_REMOVE_MOVED_CAPABILITY) === 'supported',
			bootId: migrate?.boot_id ?? null,
			build: migrate?.build ?? null,
		};
	}

	noteMovedIn(serverId: string): void {
		this.recentMovesIn.set(serverId, (this.recentMovesIn.get(serverId) ?? 0) + 1);
	}

	setRecentMovesIn(counts: ReadonlyMap<string, number>): void {
		this.recentMovesIn = new Map(counts);
	}

	setImporting(serverIds: ReadonlySet<string>): void {
		this.importing = new Set(serverIds);
	}

	async refreshStates(): Promise<void> {
		await this.states.refresh(
			this.topology.listFluxerVoiceServers().map((server) => ({regionId: server.regionId, serverId: server.serverId})),
		);
	}

	async refreshSummaries(): Promise<void> {
		if (this.qos === null) return;
		await Promise.all(
			this.topology.listFluxerVoiceServers().map(async (server) => {
				const reading = this.summaries.get(server.serverId);
				if (reading !== undefined && this.now() - reading.readAt < SUMMARY_MAX_AGE_MS) return;
				const summary = await this.qos!.summary({regionId: server.regionId, serverId: server.serverId});
				if (summary.status !== 'ok') return;
				const {bounds} = summary.value;
				this.summaries.set(server.serverId, {
					qos: {
						mode: summary.value.mode,
						bounds: {...bounds},
						busyPermille: voiceOpsNodeBusyPermille(summary.value),
					},
					readAt: this.now(),
				});
			}),
		);
	}

	busyPermille(serverId: string): number {
		return this.summaries.get(serverId)?.qos.busyPermille ?? 0;
	}

	async participantsInfo(serverId: string, room: string): Promise<Map<string, VoiceOpsMovingParticipantInfo>> {
		const info = new Map<string, VoiceOpsMovingParticipantInfo>();
		const ref = this.ref(serverId);
		if (ref === null || this.qos === null) return info;
		const page = await this.qos.sessions(ref, {room, include_dm: true});
		if (page.status !== 'ok') return info;
		for (const session of page.value.sessions) {
			const camera = session.sources.find((source) => source.source === 'camera');
			const screen = session.sources.find((source) => source.source === 'screen');
			const mic = session.sources.find((source) => source.source === 'mic');
			info.set(session.connection_id, {
				conn: session.connection_id,
				camera: camera !== undefined,
				screen: screen !== undefined,
				talkBps: mic?.observed?.bps ?? 0,
				class: session.class,
			});
		}
		return info;
	}

	region(regionId: string): VoiceRegionRecord | null {
		return this.topology.getAllRegions().find((region) => region.id === regionId) ?? null;
	}

	views(): Array<VoiceOpsNodeView> {
		const canary = this.config.cachedSnapshot().canary;
		return this.topology.listFluxerVoiceServers().map((server) => this.view(server, canary?.nodes ?? []));
	}

	buildOf(serverId: string): string | null {
		const server = this.topology.listFluxerVoiceServers().find((entry) => entry.serverId === serverId);
		return server === undefined ? null : (this.nodeLoad.migrate(server)?.build ?? null);
	}

	recentMovesInOf(serverId: string): number {
		return this.recentMovesIn.get(serverId) ?? 0;
	}

	view(server: VoiceServerRecord, canaryNodes: ReadonlyArray<string>): VoiceOpsNodeView {
		return voiceOpsNodeView(server, this.nodeLoad, {
			down: this.availability.isServerDown(server),
			state: this.states.cached(server.serverId),
			region: this.region(server.regionId),
			qos: this.summaries.get(server.serverId)?.qos ?? null,
			canary: canaryNodes.includes(server.serverId),
			importing: this.importing.has(server.serverId),
			recentMovesIn: this.recentMovesInOf(server.serverId),
			connections: this.availability.getServerConnectionCount(server),
		});
	}
}

function numberBound(bounds: Record<string, number | string> | null | undefined, field: string): number {
	const value = bounds?.[field];
	return typeof value === 'number' ? value : 0;
}
