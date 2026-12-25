// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceService} from '@app/api/infrastructure/FluxerVoiceService';
import {Logger} from '@app/api/Logger';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {FluxerVoiceMediaTransport, FluxerVoiceNodeLoadReport} from '@app/api/voice/VoiceServerEndpoints';
import {VOICE_OPS_SESSIONS_CEILING_PERCENT} from '@fluxer/constants/src/VoiceOpsConstants';
import type {MigPingFields} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';

type ServerRef = Pick<VoiceServerRecord, 'regionId' | 'serverId'>;

interface NodeLoadReading extends FluxerVoiceNodeLoadReport {
	readAtMs: number;
}

interface PendingPlacement {
	placedAtMs: number;
	egressBps: number;
}

interface MediaTransportReading {
	transport: FluxerVoiceMediaTransport;
	readAtMs: number;
}

interface LinkPinsReading {
	pins: ReadonlyArray<string>;
	readAtMs: number;
}

export interface FluxerVoiceBootView {
	bootId: string;
	firstReceivedAtMs: number;
	lastSentAtMs: number;
	previousSentAtMs: number | null;
}

export type FluxerVoiceCapabilityState = 'supported' | 'unsupported' | 'unknown';

export const NODE_LOAD_MAX_AGE_MS = 30_000;
const MEDIA_TRANSPORT_MAX_AGE_MS = 30_000;
const EGRESS_SOFT_LIMIT_RATIO = 0.8;
const PLACEMENT_CONNECT_GRACE_MS = 5_000;
const PLACEMENT_RESERVATION_MAX_AGE_MS = NODE_LOAD_MAX_AGE_MS;

function key(server: ServerRef): string {
	return `${server.regionId}\u0000${server.serverId}`;
}

export class FluxerVoiceNodeLoad {
	private readings = new Map<string, NodeLoadReading>();
	private mediaTransports = new Map<string, MediaTransportReading>();
	private linkPinReadings = new Map<string, LinkPinsReading>();
	private capabilities = new Map<string, ReadonlySet<string>>();
	private migrateFields = new Map<string, MigPingFields>();
	private boots = new Map<string, FluxerVoiceBootView>();
	private samplesInFlight = new Map<string, Promise<void>>();
	private pending = new Map<string, Array<PendingPlacement>>();

	constructor(private readonly now: () => number = Date.now) {}

	record(server: ServerRef, report: FluxerVoiceNodeLoadReport, readAtMs: number = this.now()): void {
		const id = key(server);
		this.readings.set(id, {...report, readAtMs});
		const left = (this.pending.get(id) ?? []).filter(
			(placement) => readAtMs - placement.placedAtMs < PLACEMENT_CONNECT_GRACE_MS,
		);
		if (left.length === 0) this.pending.delete(id);
		else this.pending.set(id, left);
	}

	reserve(server: ServerRef, priority: boolean): number {
		const id = key(server);
		const placements = [
			...this.livePending(id),
			{placedAtMs: this.now(), egressBps: this.expectedEgressBps(server, priority)},
		];
		this.pending.set(id, placements);
		return placements.length;
	}

	pendingSessions(server: ServerRef): number {
		return this.livePending(key(server)).length;
	}

	private livePending(id: string): Array<PendingPlacement> {
		const nowMs = this.now();
		return (this.pending.get(id) ?? []).filter(
			(placement) => nowMs - placement.placedAtMs <= PLACEMENT_RESERVATION_MAX_AGE_MS,
		);
	}

	private perSessionEgress(server: ServerRef): number | null {
		const reading = this.fresh(server);
		return (
			meanEgress(reading === null ? [] : [{egressBps: reading.egressBps, units: reading.sessions}]) ??
			meanEgress(this.freshReadings().map(({reading: entry}) => ({egressBps: entry.egressBps, units: entry.sessions})))
		);
	}

	private expectedEgressBps(server: ServerRef, priority: boolean): number {
		const reading = this.fresh(server);
		const perSession = this.perSessionEgress(server) ?? 0;
		if (!priority) return perSession;
		const rooms = this.migrateFields.get(key(server))?.rooms ?? null;
		const perRoom =
			meanEgress(reading === null ? [] : [{egressBps: reading.egressBps, units: rooms}]) ??
			meanEgress(
				this.freshReadings().map(({id, reading: entry}) => ({
					egressBps: entry.egressBps,
					units: this.migrateFields.get(id)?.rooms ?? null,
				})),
			) ??
			0;
		return Math.max(perSession, perRoom);
	}

	private freshReadings(): Array<{id: string; reading: NodeLoadReading}> {
		const nowMs = this.now();
		return [...this.readings.entries()]
			.filter(([, reading]) => nowMs - reading.readAtMs <= NODE_LOAD_MAX_AGE_MS)
			.map(([id, reading]) => ({id, reading}));
	}

	recordMediaTransport(server: ServerRef, transport: FluxerVoiceMediaTransport | undefined): void {
		if (transport === undefined) {
			this.mediaTransports.delete(key(server));
			return;
		}
		this.mediaTransports.set(key(server), {transport, readAtMs: this.now()});
	}

	mediaTransport(server: ServerRef): FluxerVoiceMediaTransport | null {
		const reading = this.mediaTransports.get(key(server));
		if (reading === undefined || this.now() - reading.readAtMs > MEDIA_TRANSPORT_MAX_AGE_MS) {
			return null;
		}
		return reading.transport;
	}

	recordLinkPins(server: ServerRef, pins: ReadonlyArray<string> | undefined): void {
		if (pins === undefined || pins.length === 0) {
			this.linkPinReadings.delete(key(server));
			return;
		}
		this.linkPinReadings.set(key(server), {pins, readAtMs: this.now()});
	}

	linkPins(server: ServerRef): ReadonlyArray<string> {
		const reading = this.linkPinReadings.get(key(server));
		if (reading === undefined || this.now() - reading.readAtMs > MEDIA_TRANSPORT_MAX_AGE_MS) {
			return [];
		}
		return reading.pins;
	}

	recordCapabilities(server: ServerRef, capabilities: ReadonlyArray<string> | undefined): void {
		this.capabilities.set(key(server), new Set(capabilities ?? []));
	}

	forgetCapabilities(server: ServerRef): void {
		this.capabilities.delete(key(server));
	}

	recordMigrate(
		server: ServerRef,
		fields: MigPingFields | undefined,
		sentAtMs: number = this.now(),
		receivedAtMs: number = this.now(),
	): void {
		const id = key(server);
		if (fields === undefined) {
			this.migrateFields.delete(id);
			this.boots.delete(id);
			return;
		}
		this.migrateFields.set(id, fields);
		const known = this.boots.get(id);
		if (known?.bootId === fields.boot_id) {
			this.boots.set(id, {...known, lastSentAtMs: Math.max(known.lastSentAtMs, sentAtMs)});
			return;
		}
		this.boots.set(id, {
			bootId: fields.boot_id,
			firstReceivedAtMs: receivedAtMs,
			lastSentAtMs: sentAtMs,
			previousSentAtMs: known?.lastSentAtMs ?? null,
		});
	}

	boot(server: ServerRef): FluxerVoiceBootView | null {
		return this.boots.get(key(server)) ?? null;
	}

	migrate(server: ServerRef): MigPingFields | null {
		return this.migrateFields.get(key(server)) ?? null;
	}

	freshReport(server: ServerRef): FluxerVoiceNodeLoadReport | null {
		return this.fresh(server);
	}

	adjustedReport(server: ServerRef): FluxerVoiceNodeLoadReport | null {
		return this.adjusted(server);
	}

	readAt(server: ServerRef): number | null {
		return this.fresh(server)?.readAtMs ?? null;
	}

	capabilityList(server: ServerRef): ReadonlyArray<string> {
		return [...(this.capabilities.get(key(server)) ?? [])];
	}

	capability(server: ServerRef, name: string): FluxerVoiceCapabilityState {
		const known = this.capabilities.get(key(server));
		if (known === undefined) return 'unknown';
		return known.has(name) ? 'supported' : 'unsupported';
	}

	async ensureCapability(
		fluxerVoice: Pick<FluxerVoiceService, 'ping'>,
		server: ServerRef,
		name: string,
	): Promise<boolean> {
		if (this.capability(server, name) === 'unknown') {
			await this.sample(fluxerVoice, server);
		}
		return this.capability(server, name) === 'supported';
	}

	async resample(fluxerVoice: Pick<FluxerVoiceService, 'ping'>, server: ServerRef): Promise<void> {
		this.forgetCapabilities(server);
		await this.sample(fluxerVoice, server);
	}

	sample(fluxerVoice: Pick<FluxerVoiceService, 'ping'>, server: ServerRef): Promise<void> {
		const id = key(server);
		const inFlight = this.samplesInFlight.get(id);
		if (inFlight !== undefined) return inFlight;
		const sampling = this.ping(fluxerVoice, server).finally(() => this.samplesInFlight.delete(id));
		this.samplesInFlight.set(id, sampling);
		return sampling;
	}

	private async ping(fluxerVoice: Pick<FluxerVoiceService, 'ping'>, server: ServerRef): Promise<void> {
		try {
			const sentAtMs = this.now();
			const result = await fluxerVoice.ping({regionId: server.regionId, serverId: server.serverId});
			if (result.status === 'ok' && result.value.load !== undefined) {
				this.record(server, result.value.load, sentAtMs);
			}
			if (result.status === 'ok') {
				this.recordMediaTransport(server, result.value.mediaTransport);
				this.recordLinkPins(server, result.value.linkCertificateSha256s);
				this.recordCapabilities(server, result.value.capabilities);
				this.recordMigrate(server, result.value.migrate, sentAtMs, this.now());
			}
		} catch (error) {
			Logger.warn({regionId: server.regionId, serverId: server.serverId, error}, 'fluxer_voice load ping failed');
		}
	}

	private fresh(server: ServerRef): NodeLoadReading | null {
		const reading = this.readings.get(key(server));
		if (reading === undefined || this.now() - reading.readAtMs > NODE_LOAD_MAX_AGE_MS) {
			return null;
		}
		return reading;
	}

	private adjusted(server: ServerRef): NodeLoadReading | null {
		const reading = this.fresh(server);
		if (reading === null) return null;
		const placements = this.livePending(key(server));
		if (placements.length === 0) return reading;
		const egressBps = placements.reduce((sum, placement) => sum + placement.egressBps, 0);
		return {
			...reading,
			sessions: reading.sessions === null ? null : reading.sessions + placements.length,
			egressBps: reading.egressBps === null ? null : reading.egressBps + egressBps,
			sessionsHeadroom:
				reading.sessionsHeadroom === null ? null : Math.max(0, reading.sessionsHeadroom - placements.length),
			egressHeadroomBps: reading.egressHeadroomBps === null ? null : Math.max(0, reading.egressHeadroomBps - egressBps),
		};
	}

	private last(server: ServerRef): NodeLoadReading | null {
		return this.readings.get(key(server)) ?? null;
	}

	isSessionsFull(server: ServerRef): boolean {
		const reading = this.adjusted(server);
		if (reading === null || reading.sessions === null || reading.sessionsMax === null) return false;
		return reading.sessions >= reading.sessionsMax;
	}

	isAtSoftLimit(server: ServerRef): boolean {
		const reading = this.adjusted(server);
		if (reading === null) return false;
		const {egressBps, egressBudgetBps, sessionsHeadroom, roomsHeadroom, egressHeadroomBps} = reading;
		const egressHigh =
			egressBps !== null &&
			egressBudgetBps !== null &&
			egressBudgetBps > 0 &&
			egressBps > egressBudgetBps * EGRESS_SOFT_LIMIT_RATIO;
		const headroomSpent =
			(sessionsHeadroom !== null && sessionsHeadroom <= 0) ||
			(roomsHeadroom !== null && roomsHeadroom <= 0) ||
			(egressHeadroomBps !== null && egressBudgetBps !== null && egressBudgetBps > 0 && egressHeadroomBps <= 0);
		return egressHigh || headroomSpent || this.isSessionsFull(server);
	}

	sessionsMax(server: ServerRef): number | null {
		return this.last(server)?.sessionsMax ?? null;
	}

	sessionsBudget(server: ServerRef): number | null {
		const reading = this.last(server);
		return reading?.sessionsBudget ?? reading?.sessionsMax ?? null;
	}

	roomConnectionsHardMax(server: ServerRef): number | null {
		const reading = this.last(server);
		return reading?.roomConnectionsHardMax ?? reading?.sessionsMax ?? null;
	}

	roomConnectionsSoftMax(server: ServerRef): number | null {
		const hardMax = this.roomConnectionsHardMax(server);
		return hardMax === null ? null : Math.floor((hardMax * VOICE_OPS_SESSIONS_CEILING_PERCENT) / 100);
	}

	daveMembersCeiling(server: ServerRef): number | null {
		return this.last(server)?.daveMembersCeiling ?? null;
	}

	expectedLinkBps(server: ServerRef): number | null {
		return this.perSessionEgress(server);
	}
}

function meanEgress(samples: ReadonlyArray<{egressBps: number | null; units: number | null}>): number | null {
	let egressBps = 0;
	let units = 0;
	for (const sample of samples) {
		if (sample.egressBps === null || sample.units === null || sample.units <= 0) continue;
		egressBps += sample.egressBps;
		units += sample.units;
	}
	return units === 0 ? null : egressBps / units;
}
