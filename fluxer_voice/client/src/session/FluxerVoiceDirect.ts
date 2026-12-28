// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type DirectPayloadCommandKind,
	MediaPumpCommandKind,
	MediaPumpEventKind,
	type PumpDirectEvent,
} from '../media/MediaPumpProtocol';
import {
	decodeVoiceDirectIceMessage,
	decodeVoiceDirectStatus,
	sameVoiceDirectAttempt,
	VOICE_DIRECT_LINKS_MAX,
	VOICE_DIRECT_LOCAL_CANDIDATES_MAX,
	type VoiceDirectAttemptKey,
	type VoiceDirectAvailability,
	VoiceDirectAvailabilityState,
	type VoiceDirectClaim,
	type VoiceDirectConsent,
	type VoiceDirectEnd,
	VoiceDirectEndReason,
	type VoiceDirectGrant,
	type VoiceDirectIceMessage,
	type VoiceDirectIceServers,
	VoiceDirectMode,
	VoiceDirectPath,
	type VoiceDirectPeer,
	type VoiceDirectPrepare,
	VoiceDirectState,
	type VoiceDirectStatus,
	VoiceDirectStatusReason,
	type VoiceDirectSwitch,
	VoiceDirectSwitchMode,
	voiceDirectPayloadRecord,
} from '../protocol/VoiceDirect';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import type {VoiceMediaSinkWantLayer, VoiceTimers} from '../signalling/VoiceGatewaySocketContracts';
import type {FluxerVoiceSession, FluxerVoiceSessionPump} from './FluxerVoiceSession';

const DIRECT_CONSENT_RETRY_MS = 500;
const DIRECT_PENDING_INPUTS_MAX = 40;
const DIRECT_WANT_LAYERS_MAX = 64;

export const FluxerVoiceDirectMode = Object.freeze({
	HOSTED: 'hosted',
	DIRECT: 'direct',
	MESH: 'mesh',
} as const);
export type FluxerVoiceDirectMode = (typeof FluxerVoiceDirectMode)[keyof typeof FluxerVoiceDirectMode];

export const FluxerVoiceDirectNotice = Object.freeze({
	WEB: 'web',
	PEER_WEB: 'peer_web',
	PEER_UNSUPPORTED: 'peer_unsupported',
	DISABLED: 'disabled',
	THIRD_MEMBER: 'third_member',
	FAILED: 'failed',
	LOST: 'lost',
	MOVING: 'moving',
	CONSENT: 'consent',
	GRANT: 'grant',
} as const);
export type FluxerVoiceDirectNotice = (typeof FluxerVoiceDirectNotice)[keyof typeof FluxerVoiceDirectNotice];

export const FluxerVoiceDirectLinkState = Object.freeze({
	CONNECTING: 'connecting',
	UP: 'up',
	UNREACHABLE: 'unreachable',
} as const);
export type FluxerVoiceDirectLinkState = (typeof FluxerVoiceDirectLinkState)[keyof typeof FluxerVoiceDirectLinkState];

export interface FluxerVoiceDirectPeerLink {
	readonly userId: string;
	readonly connectionId: string;
	readonly state: FluxerVoiceDirectLinkState;
	readonly relayed: boolean;
}

export interface FluxerVoiceDirectSnapshot {
	readonly mode: FluxerVoiceDirectMode;
	readonly path: VoiceDirectPath | null;
	readonly notice: FluxerVoiceDirectNotice | null;
	readonly screenHosted: boolean;
	readonly eligible: boolean;
	readonly consent: boolean;
	readonly relayOnly: boolean;
	readonly links: ReadonlyArray<FluxerVoiceDirectPeerLink>;
}

export const FLUXER_VOICE_DIRECT_IDLE: FluxerVoiceDirectSnapshot = Object.freeze({
	mode: FluxerVoiceDirectMode.HOSTED,
	path: null,
	notice: null,
	screenHosted: false,
	eligible: false,
	consent: false,
	relayOnly: false,
	links: Object.freeze([]),
});

export interface FluxerVoiceDirectPump {
	readonly directCapable: boolean;
	sendDirect(kind: DirectPayloadCommandKind, payload: string): boolean;
	setDirectConsent(consent: boolean, relayOnly: boolean): boolean;
	closeDirect(directId: string, generation: number): void;
}

export interface FluxerVoiceDirectSocket {
	readonly directNegotiated: boolean;
	sendDirectOffer(payload: Readonly<Record<string, unknown>>): boolean;
	sendDirectCandidate(payload: Readonly<Record<string, unknown>>): boolean;
	sendDirectStatus(payload: Readonly<Record<string, unknown>>): boolean;
	sendDirectConsent(consent: VoiceDirectConsent): boolean;
}

export interface FluxerVoiceDirectOptions {
	readonly claim: VoiceDirectClaim | null;
	readonly native: boolean;
	readonly logger: VoiceClientLogger;
	readonly timers: VoiceTimers;
	readonly socket: () => FluxerVoiceDirectSocket | null;
	readonly screenOnLink: () => boolean;
	readonly onChange: (snapshot: FluxerVoiceDirectSnapshot) => void;
}

const LinkPhase = Object.freeze({
	PREPARING: 'preparing',
	CONNECTED: 'connected',
	DIRECT: 'direct',
	HOSTED: 'hosted',
} as const);
type LinkPhase = (typeof LinkPhase)[keyof typeof LinkPhase];

interface DirectLink {
	readonly key: VoiceDirectAttemptKey;
	readonly mode: VoiceDirectMode;
	readonly peer: VoiceDirectPeer;
	readonly prepare: string;
	delivered: boolean;
	phase: LinkPhase;
	iceGeneration: number;
	serversRev: number;
	grantRev: number;
	path: VoiceDirectPath | null;
	switchMode: VoiceDirectSwitchMode | null;
	lastStatus: Readonly<Record<string, unknown>> | null;
	lastStatusKey: string | null;
	lastState: VoiceDirectState | null;
	pending: Array<readonly [DirectPayloadCommandKind, string]>;
	offer: Readonly<Record<string, unknown>> | null;
	candidates: Array<Readonly<Record<string, unknown>>>;
}

interface UnreachablePeer {
	readonly peer: VoiceDirectPeer;
	readonly key: VoiceDirectAttemptKey;
}

function statusKey(status: ReturnType<typeof decodeVoiceDirectStatus>): string {
	return status === null
		? ''
		: `${status.iceGeneration}:${status.state}:${status.path ?? ''}:${status.family ?? ''}:${status.reason ?? ''}`;
}

function linkUp(link: DirectLink): boolean {
	return link.phase === LinkPhase.CONNECTED || link.phase === LinkPhase.DIRECT;
}

function failureNotice(
	state: VoiceDirectState,
	reason: VoiceDirectStatusReason | null,
): FluxerVoiceDirectNotice | null {
	if (reason === VoiceDirectStatusReason.CONSENT || reason === VoiceDirectStatusReason.MOVING) {
		return null;
	}
	return state === VoiceDirectState.LOST ? FluxerVoiceDirectNotice.LOST : FluxerVoiceDirectNotice.FAILED;
}

function meshPath(links: ReadonlyArray<FluxerVoiceDirectPeerLink>): VoiceDirectPath | null {
	const up = links.filter((link) => link.state === FluxerVoiceDirectLinkState.UP);
	if (up.length === 0) {
		return null;
	}
	return up.some((link) => link.relayed) ? VoiceDirectPath.RELAY : VoiceDirectPath.HOST;
}

function endNotice(reason: VoiceDirectEndReason): FluxerVoiceDirectNotice | null {
	switch (reason) {
		case VoiceDirectEndReason.THIRD_MEMBER:
			return FluxerVoiceDirectNotice.THIRD_MEMBER;
		case VoiceDirectEndReason.FAILED:
		case VoiceDirectEndReason.TIMEOUT:
		case VoiceDirectEndReason.ATTEMPTS:
		case VoiceDirectEndReason.UNREACHABLE:
			return FluxerVoiceDirectNotice.FAILED;
		case VoiceDirectEndReason.LOST:
			return FluxerVoiceDirectNotice.LOST;
		case VoiceDirectEndReason.MOVING:
			return FluxerVoiceDirectNotice.MOVING;
		case VoiceDirectEndReason.WITHDRAWN:
			return FluxerVoiceDirectNotice.CONSENT;
		case VoiceDirectEndReason.DISABLED:
			return FluxerVoiceDirectNotice.DISABLED;
		case VoiceDirectEndReason.GRANT:
			return FluxerVoiceDirectNotice.GRANT;
		case VoiceDirectEndReason.LEFT:
		case VoiceDirectEndReason.REPLACED:
		case VoiceDirectEndReason.BUDGET:
			return null;
	}
}

export class FluxerVoiceDirect {
	private readonly links = new Map<string, DirectLink>();
	private readonly unreachable = new Map<string, UnreachablePeer>();
	private orphaned: Array<Readonly<Record<string, unknown>>> = [];
	private pump: FluxerVoiceDirectPump | null = null;
	private consent: boolean;
	private relayOnly: boolean;
	private consentSeq = 0;
	private consentDirty = false;
	private consentTimer: number | null = null;
	private availability: VoiceDirectAvailability | null = null;
	private notice: FluxerVoiceDirectNotice | null = null;
	private dropped = 0;
	private disposed = false;
	private published: FluxerVoiceDirectSnapshot = FLUXER_VOICE_DIRECT_IDLE;
	private wants: string | null = null;

	constructor(private readonly options: FluxerVoiceDirectOptions) {
		this.consent = options.claim?.consent === true;
		this.relayOnly = options.claim?.relayOnly === true;
		this.publish();
	}

	get enabled(): boolean {
		return this.options.native && this.options.claim !== null;
	}

	get snapshot(): FluxerVoiceDirectSnapshot {
		return this.published;
	}

	get framesDropped(): number {
		return this.dropped;
	}

	attachPump(pump: FluxerVoiceDirectPump): void {
		if (this.disposed || !this.enabled || !pump.directCapable || this.pump === pump) {
			return;
		}
		this.pump = pump;
		pump.setDirectConsent(this.consent, this.relayOnly);
		this.flushWants();
		for (const link of this.links.values()) {
			this.deliverPrepare(link);
		}
		this.publish();
	}

	detachPump(): void {
		if (this.pump === null) {
			return;
		}
		this.pump = null;
		for (const link of this.links.values()) {
			if (link.delivered) this.sendWithdrawn(link, VoiceDirectStatusReason.CLOSED);
		}
		this.links.clear();
		this.publish();
	}

	setConsent(consent: boolean, relayOnly: boolean, seq: number): void {
		if (this.disposed || seq <= this.consentSeq || !Number.isSafeInteger(seq)) {
			return;
		}
		this.consentSeq = seq;
		if (consent === this.consent && relayOnly === this.relayOnly) {
			this.consentDirty = true;
			this.flushConsent();
			return;
		}
		const withdrawn = (this.consent && !consent) || (relayOnly && !this.relayOnly);
		this.consent = consent;
		this.relayOnly = relayOnly;
		if (withdrawn) {
			for (const link of this.links.values()) {
				this.sendWithdrawn(link, VoiceDirectStatusReason.CONSENT);
			}
		}
		this.pump?.setDirectConsent(consent, relayOnly);
		if (withdrawn) {
			this.releaseLinks();
		} else {
			this.orphaned = this.orphaned.map((payload) =>
				payload.reason === VoiceDirectStatusReason.CONSENT
					? {...payload, reason: VoiceDirectStatusReason.CLOSED}
					: payload,
			);
		}
		this.consentDirty = true;
		this.flushConsent();
		this.publish();
	}

	setWants(layers: ReadonlyArray<VoiceMediaSinkWantLayer>, audioPaused: boolean): void {
		if (this.disposed || !this.enabled) {
			return;
		}
		const wants = JSON.stringify({
			layers: layers.slice(0, DIRECT_WANT_LAYERS_MAX).map((layer) => ({
				ssrc: layer.ssrc,
				quality: layer.quality,
				pixel_count: layer.pixelCount,
				max_fps: layer.maxFps ?? null,
			})),
			audio_paused: audioPaused,
		});
		if (wants === this.wants) {
			return;
		}
		this.wants = wants;
		this.flushWants();
	}

	private flushWants(): void {
		if (this.wants !== null) {
			this.pump?.sendDirect(MediaPumpCommandKind.DIRECT_WANTS, this.wants);
		}
	}

	peerLeft(connectionId: string): void {
		if (this.unreachable.delete(connectionId)) {
			this.publish();
		}
	}

	onPrepare(prepare: VoiceDirectPrepare): void {
		if (!this.admits()) {
			this.drop('prepare_refused');
			return;
		}
		if (!this.consent) {
			this.drop('prepare_without_consent');
			return;
		}
		const existing = this.links.get(prepare.directId);
		if (existing !== undefined && existing.key.generation >= prepare.generation) {
			this.drop('prepare_stale');
			return;
		}
		if (existing !== undefined) {
			this.closeLink(existing);
		}
		if (prepare.mode === VoiceDirectMode.PAIR) {
			for (const link of [...this.links.values()]) {
				if (link.mode === VoiceDirectMode.PAIR) this.closeLink(link);
			}
		}
		if (this.links.size >= VOICE_DIRECT_LINKS_MAX) {
			this.drop('prepare_over_cap');
			return;
		}
		const link: DirectLink = {
			key: {directId: prepare.directId, generation: prepare.generation},
			mode: prepare.mode,
			peer: prepare.peer,
			prepare: prepare.raw,
			delivered: false,
			phase: LinkPhase.PREPARING,
			iceGeneration: 1,
			serversRev: prepare.serversRev,
			grantRev: prepare.grantRev,
			path: null,
			switchMode: null,
			lastStatus: null,
			lastStatusKey: null,
			lastState: null,
			pending: [],
			offer: null,
			candidates: [],
		};
		this.links.set(prepare.directId, link);
		this.unreachable.delete(prepare.peer.connectionId);
		this.deliverPrepare(link);
		this.publish();
	}

	onRemoteOffer(offer: VoiceDirectIceMessage): void {
		this.forwardIce(offer, MediaPumpCommandKind.DIRECT_REMOTE_OFFER);
	}

	onRemoteCandidate(candidate: VoiceDirectIceMessage): void {
		this.forwardIce(candidate, MediaPumpCommandKind.DIRECT_REMOTE_CANDIDATE);
	}

	onSwitch(directSwitch: VoiceDirectSwitch): void {
		const link = this.live(directSwitch);
		if (link === null || link.mode !== VoiceDirectMode.PAIR) {
			this.drop('switch_stale');
			return;
		}
		link.switchMode = directSwitch.mode;
		if (directSwitch.mode === VoiceDirectSwitchMode.HOSTED && link.phase === LinkPhase.DIRECT) {
			link.phase = LinkPhase.CONNECTED;
		}
		this.toPump(link, MediaPumpCommandKind.DIRECT_SWITCH, directSwitch.raw);
		this.publish();
	}

	onEnd(end: VoiceDirectEnd): void {
		const link = this.live(end);
		if (link === null) {
			this.drop('end_stale');
			return;
		}
		this.toPump(link, MediaPumpCommandKind.DIRECT_END, end.raw);
		this.links.delete(link.key.directId);
		if (end.reason === VoiceDirectEndReason.UNREACHABLE && link.mode === VoiceDirectMode.MESH) {
			this.unreachable.set(link.peer.connectionId, {peer: link.peer, key: link.key});
		}
		const notice = endNotice(end.reason);
		if (link.mode === VoiceDirectMode.PAIR || notice === FluxerVoiceDirectNotice.DISABLED) {
			this.notice = notice;
		}
		this.publish();
	}

	onIceServers(servers: VoiceDirectIceServers): void {
		const link = this.live(servers);
		if (link === null || servers.serversRev <= link.serversRev) {
			this.drop('ice_servers_stale');
			return;
		}
		link.serversRev = servers.serversRev;
		this.toPump(link, MediaPumpCommandKind.DIRECT_ICE_SERVERS, servers.raw);
	}

	onGrant(grant: VoiceDirectGrant): void {
		const link = this.live(grant);
		if (link === null || grant.grantRev <= link.grantRev) {
			this.drop('grant_stale');
			return;
		}
		link.grantRev = grant.grantRev;
		this.toPump(link, MediaPumpCommandKind.DIRECT_GRANT, grant.raw);
	}

	onAvailability(availability: VoiceDirectAvailability): void {
		if (!this.enabled) {
			return;
		}
		this.availability = availability;
		this.publish();
	}

	onPumpEvent(pump: FluxerVoiceDirectPump, event: PumpDirectEvent): void {
		if (this.disposed || pump !== this.pump) {
			return;
		}
		switch (event.kind) {
			case MediaPumpEventKind.DIRECT_SUPPORTED:
				return;
			case MediaPumpEventKind.DIRECT_LOCAL_OFFER:
				this.onLocalOffer(event.payload);
				return;
			case MediaPumpEventKind.DIRECT_LOCAL_CANDIDATE:
				this.onLocalCandidate(event.payload);
				return;
			case MediaPumpEventKind.DIRECT_STATUS:
				this.onLocalStatus(event.payload);
				return;
		}
	}

	established(): void {
		if (!this.disposed) {
			this.flushOrphaned();
			this.flushConsent();
		}
	}

	resend(ownerChanged: boolean): void {
		if (this.disposed || !this.enabled) {
			return;
		}
		if (ownerChanged) {
			this.consentDirty = true;
		}
		this.flushOrphaned();
		this.flushConsent();
		const socket = this.options.socket();
		if (socket === null || !socket.directNegotiated) {
			return;
		}
		for (const link of this.links.values()) {
			if (link.phase === LinkPhase.PREPARING) {
				if (link.offer !== null) socket.sendDirectOffer(link.offer);
				for (const candidate of link.candidates) socket.sendDirectCandidate(candidate);
			}
			if (link.lastStatus !== null) {
				socket.sendDirectStatus(link.lastStatus);
			}
		}
	}

	dispose(): void {
		if (this.disposed) {
			return;
		}
		for (const link of this.links.values()) {
			this.sendWithdrawn(link, VoiceDirectStatusReason.CLOSED);
		}
		this.releaseLinks();
		this.disposed = true;
		this.pump = null;
		this.unreachable.clear();
		this.orphaned = [];
		if (this.consentTimer !== null) {
			this.options.timers.clearTimeout(this.consentTimer);
			this.consentTimer = null;
		}
		this.published = FLUXER_VOICE_DIRECT_IDLE;
		this.options.onChange(this.published);
	}

	private admits(): boolean {
		return !this.disposed && this.enabled;
	}

	private live(key: VoiceDirectAttemptKey): DirectLink | null {
		const link = this.links.get(key.directId);
		return link !== undefined && sameVoiceDirectAttempt(link.key, key) ? link : null;
	}

	private forwardIce(
		message: VoiceDirectIceMessage,
		kind: typeof MediaPumpCommandKind.DIRECT_REMOTE_OFFER | typeof MediaPumpCommandKind.DIRECT_REMOTE_CANDIDATE,
	): void {
		const link = this.live(message);
		if (link === null || message.iceGeneration < link.iceGeneration || !this.consent) {
			this.drop('ice_stale');
			return;
		}
		link.iceGeneration = message.iceGeneration;
		this.toPump(link, kind, message.raw);
	}

	private deliverPrepare(link: DirectLink): void {
		if (link.delivered || this.pump === null) {
			return;
		}
		link.delivered = true;
		this.toPump(link, MediaPumpCommandKind.DIRECT_PREPARE, link.prepare);
		const pending = link.pending;
		link.pending = [];
		for (const [kind, payload] of pending) {
			this.toPump(link, kind, payload);
		}
	}

	private toPump(link: DirectLink, kind: DirectPayloadCommandKind, payload: string): void {
		if (!link.delivered || this.pump === null) {
			if (link.pending.length < DIRECT_PENDING_INPUTS_MAX) {
				link.pending.push([kind, payload]);
			} else {
				this.drop('pending_over_cap');
			}
			return;
		}
		if (!this.pump.sendDirect(kind, payload)) {
			this.drop('pump_refused');
		}
	}

	private onLocalOffer(payload: string): void {
		const record = voiceDirectPayloadRecord(payload);
		const offer = record === null ? null : decodeVoiceDirectIceMessage(record);
		const link = offer === null ? null : this.live(offer);
		if (record === null || offer === null || link === null || offer.iceGeneration < link.iceGeneration) {
			this.drop('local_offer_stale');
			return;
		}
		if (offer.iceGeneration > link.iceGeneration || link.offer === null) {
			link.candidates = [];
		}
		link.iceGeneration = offer.iceGeneration;
		link.offer = record;
		this.options.socket()?.sendDirectOffer(record);
	}

	private onLocalCandidate(payload: string): void {
		const record = voiceDirectPayloadRecord(payload);
		const candidate = record === null ? null : decodeVoiceDirectIceMessage(record);
		const link = candidate === null ? null : this.live(candidate);
		if (record === null || candidate === null || link === null || candidate.iceGeneration !== link.iceGeneration) {
			this.drop('local_candidate_stale');
			return;
		}
		if (link.candidates.length <= VOICE_DIRECT_LOCAL_CANDIDATES_MAX) {
			link.candidates.push(record);
		}
		this.options.socket()?.sendDirectCandidate(record);
	}

	private onLocalStatus(payload: string): void {
		const status = decodeVoiceDirectStatus(voiceDirectPayloadRecord(payload));
		const link = status === null ? null : this.live(status);
		if (status !== null && link === null && this.forwardNetwork(status)) {
			return;
		}
		if (status === null || link === null || status.iceGeneration < link.iceGeneration) {
			this.drop('local_status_stale');
			return;
		}
		const key = statusKey(status);
		if (key === link.lastStatusKey) {
			return;
		}
		link.iceGeneration = status.iceGeneration;
		link.lastStatusKey = key;
		link.lastStatus = status.payload;
		link.lastState = status.state;
		this.applyStatus(link, status.state, status.path, status.reason);
		this.options.socket()?.sendDirectStatus(status.payload);
		this.publish();
	}

	private forwardNetwork(status: VoiceDirectStatus): boolean {
		if (status.state !== VoiceDirectState.CHECKING || status.reason !== VoiceDirectStatusReason.NETWORK) {
			return false;
		}
		for (const record of this.unreachable.values()) {
			if (sameVoiceDirectAttempt(record.key, status)) {
				this.options.socket()?.sendDirectStatus(status.payload);
				return true;
			}
		}
		return false;
	}

	private applyStatus(
		link: DirectLink,
		state: VoiceDirectState,
		path: VoiceDirectPath | null,
		reason: VoiceDirectStatusReason | null,
	): void {
		if (path !== null) {
			link.path = path;
		}
		switch (state) {
			case VoiceDirectState.CONNECTED:
			case VoiceDirectState.UP:
				link.phase = LinkPhase.CONNECTED;
				return;
			case VoiceDirectState.SWITCHED:
				link.phase = LinkPhase.DIRECT;
				this.notice = null;
				return;
			case VoiceDirectState.PATH:
			case VoiceDirectState.CHECKING:
				return;
			case VoiceDirectState.HOSTED:
				link.phase = LinkPhase.HOSTED;
				return;
			case VoiceDirectState.LOST:
			case VoiceDirectState.FAILED:
			case VoiceDirectState.WITHDRAWN:
				link.phase = LinkPhase.HOSTED;
				if (link.mode === VoiceDirectMode.PAIR) {
					this.notice = failureNotice(state, reason);
				}
				return;
		}
	}

	private sendWithdrawn(link: DirectLink, reason: VoiceDirectStatusReason): void {
		if (link.lastState === VoiceDirectState.WITHDRAWN) {
			return;
		}
		const payload = {
			direct_id: link.key.directId,
			generation: link.key.generation,
			ice_generation: link.iceGeneration,
			state: VoiceDirectState.WITHDRAWN,
			reason,
		};
		link.lastStatus = payload;
		link.lastStatusKey = statusKey(decodeVoiceDirectStatus(payload));
		link.lastState = VoiceDirectState.WITHDRAWN;
		const socket = this.options.socket();
		if (socket === null || !socket.sendDirectStatus(payload)) {
			if (this.orphaned.length >= VOICE_DIRECT_LINKS_MAX) {
				this.orphaned.shift();
			}
			this.orphaned.push(payload);
		}
	}

	private flushOrphaned(): void {
		const socket = this.options.socket();
		if (socket === null || !socket.directNegotiated) {
			return;
		}
		while (this.orphaned.length > 0) {
			const payload = this.orphaned[0];
			if (payload === undefined || !socket.sendDirectStatus(payload)) {
				return;
			}
			this.orphaned.shift();
		}
	}

	private closeLink(link: DirectLink): void {
		this.links.delete(link.key.directId);
		if (link.delivered) {
			this.pump?.closeDirect(link.key.directId, link.key.generation);
		}
	}

	private releaseLinks(): void {
		for (const link of [...this.links.values()]) {
			this.closeLink(link);
		}
	}

	private flushConsent(): void {
		if (!this.consentDirty || this.consentTimer !== null || !this.enabled) {
			return;
		}
		const socket = this.options.socket();
		if (socket === null || !socket.directNegotiated) {
			return;
		}
		if (this.consentSeq === 0) {
			this.consentDirty = false;
			return;
		}
		if (socket.sendDirectConsent({consent: this.consent, relayOnly: this.relayOnly, seq: this.consentSeq})) {
			this.consentDirty = false;
			return;
		}
		this.consentTimer = this.options.timers.setTimeout(() => {
			this.consentTimer = null;
			this.flushConsent();
		}, DIRECT_CONSENT_RETRY_MS);
	}

	private drop(reason: string): void {
		this.dropped += 1;
		this.options.logger.debug('voice.direct.dropped', {reason, dropped: this.dropped});
	}

	private publish(): void {
		if (this.disposed) {
			return;
		}
		const next = this.compute();
		const previous = this.published;
		if (
			previous.mode === next.mode &&
			previous.path === next.path &&
			previous.notice === next.notice &&
			previous.screenHosted === next.screenHosted &&
			previous.eligible === next.eligible &&
			previous.consent === next.consent &&
			previous.relayOnly === next.relayOnly &&
			previous.links.length === next.links.length &&
			previous.links.every((link, index) => {
				const other = next.links[index];
				return (
					other !== undefined &&
					other.connectionId === link.connectionId &&
					other.state === link.state &&
					other.relayed === link.relayed
				);
			})
		) {
			return;
		}
		this.published = next;
		this.options.onChange(next);
	}

	private compute(): FluxerVoiceDirectSnapshot {
		const claim = this.options.claim;
		if (claim === null || (!claim.eligible && !claim.mesh)) {
			return FLUXER_VOICE_DIRECT_IDLE;
		}
		const base = {eligible: true, consent: this.consent, relayOnly: this.relayOnly};
		if (!this.options.native) {
			return {
				...base,
				mode: FluxerVoiceDirectMode.HOSTED,
				path: null,
				notice: FluxerVoiceDirectNotice.WEB,
				screenHosted: false,
				links: [],
			};
		}
		if (claim.mesh) {
			const links: Array<FluxerVoiceDirectPeerLink> = [];
			for (const link of this.links.values()) {
				links.push({
					userId: link.peer.userId,
					connectionId: link.peer.connectionId,
					state: linkUp(link) ? FluxerVoiceDirectLinkState.UP : FluxerVoiceDirectLinkState.CONNECTING,
					relayed: link.path === VoiceDirectPath.RELAY,
				});
			}
			for (const {peer} of this.unreachable.values()) {
				links.push({
					userId: peer.userId,
					connectionId: peer.connectionId,
					state: FluxerVoiceDirectLinkState.UNREACHABLE,
					relayed: false,
				});
			}
			links.sort((left, right) => left.connectionId.localeCompare(right.connectionId));
			return {
				...base,
				mode: FluxerVoiceDirectMode.MESH,
				path: meshPath(links),
				notice: this.consent ? this.notice : FluxerVoiceDirectNotice.CONSENT,
				screenHosted: false,
				links,
			};
		}
		const direct = [...this.links.values()].find(
			(link) => link.phase === LinkPhase.DIRECT && link.switchMode === VoiceDirectSwitchMode.DIRECT,
		);
		if (direct !== undefined) {
			return {
				...base,
				mode: FluxerVoiceDirectMode.DIRECT,
				path: direct.path,
				notice: null,
				screenHosted: !this.options.screenOnLink(),
				links: [],
			};
		}
		return {
			...base,
			mode: FluxerVoiceDirectMode.HOSTED,
			path: null,
			notice: this.hostedNotice(),
			screenHosted: false,
			links: [],
		};
	}

	private hostedNotice(): FluxerVoiceDirectNotice | null {
		if (!this.consent) {
			return FluxerVoiceDirectNotice.CONSENT;
		}
		const availability = this.availability;
		if (availability !== null && availability.state === VoiceDirectAvailabilityState.UNAVAILABLE) {
			return availability.reason ?? FluxerVoiceDirectNotice.PEER_UNSUPPORTED;
		}
		return this.notice;
	}
}

export class FluxerVoiceDirectView {
	private readonly listeners = new Set<() => void>();
	private snapshotValue: FluxerVoiceDirectSnapshot = FLUXER_VOICE_DIRECT_IDLE;
	private target: {
		readonly setDirectConsent: (consent: boolean, relayOnly: boolean, seq: number) => void;
	} | null = null;
	private consent: boolean | null = null;
	private relayOnly = false;
	private seq = 0;

	get snapshot(): FluxerVoiceDirectSnapshot {
		return this.snapshotValue;
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	setConsent(consent: boolean, relayOnly: boolean, seq: number): void {
		this.consent = consent;
		this.relayOnly = relayOnly;
		this.seq = seq;
		this.target?.setDirectConsent(consent, relayOnly, seq);
	}

	attach<Pump extends FluxerVoiceSessionPump>(session: FluxerVoiceSession<Pump>): void {
		this.target = session;
		session.on('direct', (snapshot) => {
			if (this.target === session) this.update(snapshot);
		});
		session.on('closed', () => {
			if (this.target !== session) return;
			this.target = null;
			this.update(FLUXER_VOICE_DIRECT_IDLE);
		});
		if (this.consent !== null) {
			session.setDirectConsent(this.consent, this.relayOnly, this.seq);
		}
		this.update(session.directSnapshot);
	}

	dispose(): void {
		this.target = null;
		this.snapshotValue = FLUXER_VOICE_DIRECT_IDLE;
		this.listeners.clear();
	}

	private update(snapshot: FluxerVoiceDirectSnapshot): void {
		if (snapshot === this.snapshotValue) {
			return;
		}
		this.snapshotValue = snapshot;
		for (const listener of [...this.listeners]) {
			listener();
		}
	}
}
