// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceCallSlot} from '@app/features/voice/engine/VoiceCallSlot';
import {makeObservable, observableRef, runInAction} from 'mobx';

export type CallRingStage = 'pending' | 'sending' | 'ringing' | 'answered' | 'unanswered' | 'refused' | 'ended';

export type CallRingOrigin = 'start' | 'later';

export interface CallRingRecord {
	readonly id: number;
	readonly channelId: string;
	readonly recipients: ReadonlyArray<string>;
	readonly ringTo: ReadonlyArray<string>;
	readonly origin: CallRingOrigin;
	readonly fallback: CallRingRecord | null;
	readonly notBefore: number;
	readonly attemptStartedAt: number | null;
	readonly attached: boolean;
	readonly ringingSeen: boolean;
	readonly stage: CallRingStage;
	readonly fluxerVoice: boolean;
}

export type CallRingEngine = 'unknown' | 'fluxer_voice' | 'other';

export interface CallRingbackInput {
	readonly slot: VoiceCallSlot;
	readonly engine: CallRingEngine;
	readonly calleeJoined: boolean;
	readonly serverRinging: ReadonlyArray<string> | null;
	readonly deafened: boolean;
	readonly soundEnabled: boolean;
}

export type CallRingFailure = 'refused' | 'other';

export type CallRingOutcome =
	| {readonly kind: 'rung'}
	| {readonly kind: 'cancelled'}
	| {readonly kind: 'refused'; readonly error: unknown}
	| {readonly kind: 'failed'; readonly error: unknown};

type CallRingSettle = (outcome: CallRingOutcome) => void;

interface DeferredCallRing {
	readonly request: CallRingRequest;
	readonly settle: CallRingSettle;
}

export interface CallRingbackHost {
	readonly ring: (
		channelId: string,
		recipients: ReadonlyArray<string>,
		signal: AbortSignal,
		retry: boolean,
	) => Promise<void>;
	readonly ringOutsideCall: (channelId: string, recipients: ReadonlyArray<string>) => Promise<void>;
	readonly stopRinging: (channelId: string, recipients: ReadonlyArray<string>) => void;
	readonly classifyFailure: (error: unknown) => CallRingFailure;
	readonly refused: (channelId: string, attemptStartedAt: number, error: unknown) => void;
	readonly refusedOutsideFluxerVoice: (channelId: string, error: unknown) => void;
	readonly startSound: () => void;
	readonly stopSound: () => void;
	readonly releaseJoinSound: (channelId: string) => void;
	readonly markRingSent: () => void;
	readonly markRingbackStarted: () => void;
	readonly now: () => number;
	readonly schedule: (delayMs: number, callback: () => void) => () => void;
}

export const CALL_RING_UNSEEN_TIMEOUT_MS = 5000;

export interface CallRingRequest {
	readonly channelId: string;
	readonly recipients: ReadonlyArray<string>;
	readonly notBefore: number;
}

export function isCallRunningIn(slot: VoiceCallSlot, channelId: string): boolean {
	if (slot.phase === 'idle' || slot.phase === 'failed') return false;
	return slot.target !== null && slot.target.channelId === channelId && slot.target.guildId === null;
}

function isFailedIn(slot: VoiceCallSlot, channelId: string): boolean {
	return slot.phase === 'failed' && slot.target?.channelId === channelId && slot.target.guildId === null;
}

function isConnected(slot: VoiceCallSlot): boolean {
	return slot.phase === 'connected' || slot.phase === 'audible';
}

function isOutstanding(stage: CallRingStage): boolean {
	return stage === 'sending' || stage === 'ringing';
}

function isLive(stage: CallRingStage): boolean {
	return stage === 'pending' || isOutstanding(stage);
}

function holdsLaterRing(record: CallRingRecord | null, channelId: string): boolean {
	if (record === null || record.channelId !== channelId) return false;
	return record.stage === 'sending' || (record.stage === 'pending' && record.origin === 'start');
}

function isAttemptRefused(record: CallRingRecord | null, channelId: string, slot: VoiceCallSlot): boolean {
	if (record === null || record.channelId !== channelId || record.stage !== 'refused') return false;
	return record.attemptStartedAt === slot.attemptStartedAt;
}

function isRingbackAudible(record: CallRingRecord | null): boolean {
	if (record === null) return false;
	if (record.stage === 'ringing') return true;
	return record.origin === 'later' && isLive(record.stage) && record.fallback?.stage === 'ringing';
}

export class CallRingback {
	private record: CallRingRecord | null = null;
	private nextId = 0;
	private soundOn = false;
	private ringbackMarked = -1;
	private lastInput: CallRingbackInput | null = null;
	private readonly stoppedInFlight = new Set<number>();
	private readonly inFlight = new Map<number, AbortController>();
	private cancelUnseenTimer: (() => void) | null = null;
	private joinWithheld: string | null = null;
	private readonly settlers = new Map<number, CallRingSettle>();
	private deferred: Array<DeferredCallRing> = [];

	constructor(private readonly host: CallRingbackHost) {
		makeObservable<this, 'record'>(this, {record: observableRef});
	}

	get current(): CallRingRecord | null {
		return this.record;
	}

	request(request: CallRingRequest): void {
		const previous = this.record;
		if (previous !== null && previous.channelId === request.channelId && isLive(previous.stage)) return;
		if (previous?.fluxerVoice) {
			if (isOutstanding(previous.stage)) this.stopOutstanding(previous);
			if (previous.channelId !== request.channelId) this.releaseAnswered(previous, this.lastInput);
		}
		if (previous !== null && previous.channelId !== request.channelId) this.joinWithheld = null;
		this.settleDeferred((deferred) => deferred.request.channelId !== request.channelId);
		this.commit({
			id: ++this.nextId,
			channelId: request.channelId,
			recipients: [...request.recipients],
			ringTo: [...request.recipients],
			origin: 'start',
			fallback: null,
			notBefore: request.notBefore,
			attemptStartedAt: null,
			attached: false,
			ringingSeen: false,
			stage: 'pending',
			fluxerVoice: false,
		});
		if (this.lastInput !== null) this.sync(this.lastInput);
	}

	ringLater(request: CallRingRequest): Promise<CallRingOutcome> {
		return new Promise((settle) => this.startLater(request, settle));
	}

	cancel(channelId: string): void {
		this.settleDeferred((deferred) => deferred.request.channelId === channelId);
		const record = this.record;
		if (record === null || record.channelId !== channelId) return;
		if (record.fluxerVoice) {
			if (isOutstanding(record.stage)) this.stopOutstanding(record);
			this.releaseAnswered(record, this.lastInput);
		}
		this.commit(null);
		this.syncSound(false);
	}

	dropPending(channelId: string): void {
		const record = this.record;
		if (record === null || record.channelId !== channelId) return;
		if (record.stage === 'pending' && !record.attached) this.commit(null);
	}

	owns(channelId: string): boolean {
		const record = this.record;
		return record !== null && record.channelId === channelId && record.fluxerVoice && record.stage !== 'pending';
	}

	withholdJoinSound(channelId: string): boolean {
		const record = this.record;
		const input = this.lastInput;
		if (record === null || record.channelId !== channelId || !isOutstanding(record.stage)) return false;
		if (record.recipients.length === 0) return false;
		if (input === null || input.engine !== 'fluxer_voice' || input.deafened || !input.soundEnabled) return false;
		if (record.stage === 'sending') this.joinWithheld = channelId;
		return true;
	}

	ringingRecipients(channelId: string): ReadonlyArray<string> | null {
		const record = this.record;
		if (record === null || record.channelId !== channelId) return null;
		return record.stage === 'ringing' || record.stage === 'answered' || record.stage === 'unanswered'
			? record.recipients
			: [];
	}

	sync(input: CallRingbackInput): void {
		this.lastInput = input;
		const record = this.record;
		if (record === null) {
			this.syncSound(false);
			return;
		}
		switch (record.stage) {
			case 'pending':
				this.syncPending(record, input);
				break;
			case 'sending':
			case 'ringing': {
				if (!record.fluxerVoice && !isCallRunningIn(input.slot, record.channelId)) {
					this.commit({...record, stage: 'ended'});
					break;
				}
				if (isFailedIn(input.slot, record.channelId)) {
					this.stopOutstanding(record);
					this.commit({
						...record,
						id: ++this.nextId,
						ringTo: record.recipients,
						origin: 'start',
						fallback: null,
						attemptStartedAt: null,
						notBefore: input.slot.phaseSince,
						ringingSeen: false,
						stage: 'pending',
					});
					break;
				}
				if (!isCallRunningIn(input.slot, record.channelId)) {
					this.stopOutstanding(record);
					this.commit({...record, stage: 'ended'});
					break;
				}
				const seen = this.noteRinging(record, input.serverRinging);
				if (input.calleeJoined) {
					this.commit({...seen, stage: 'answered'});
				} else if (seen.stage === 'ringing' && this.ringingEmptied(seen, input.serverRinging)) {
					this.commit({...seen, stage: 'unanswered'});
				} else if (seen !== record) {
					this.commit(seen);
				}
				break;
			}
			default:
				if (!isCallRunningIn(input.slot, record.channelId)) {
					this.releaseAnswered(record, input);
					this.commit(null);
				}
		}
		this.syncSound(
			isRingbackAudible(this.record) && input.engine === 'fluxer_voice' && !input.deafened && input.soundEnabled,
		);
		this.settleWithheldJoin(input);
		this.flushDeferred(input);
	}

	dispose(): void {
		this.settleDeferred(() => true);
		this.clearUnseenTimer();
		this.joinWithheld = null;
		this.stoppedInFlight.clear();
		for (const controller of this.inFlight.values()) controller.abort();
		this.inFlight.clear();
		this.commit(null);
		for (const settle of this.settlers.values()) settle({kind: 'cancelled'});
		this.settlers.clear();
		this.lastInput = null;
		this.syncSound(false);
	}

	private startLater(request: CallRingRequest, settle: CallRingSettle): void {
		const input = this.lastInput;
		if (input === null || input.engine !== 'fluxer_voice') {
			this.ringOutsideFluxerVoice(request, settle);
			return;
		}
		if (!isCallRunningIn(input.slot, request.channelId)) {
			this.ringWithoutRingback(request, settle);
			return;
		}
		const previous = this.record;
		if (isAttemptRefused(previous, request.channelId, input.slot)) {
			settle({kind: 'cancelled'});
			return;
		}
		if (holdsLaterRing(previous, request.channelId)) {
			this.deferred.push({request, settle});
			return;
		}
		const sameChannel = previous !== null && previous.channelId === request.channelId;
		if (previous !== null && !sameChannel) {
			if (previous.fluxerVoice) {
				if (isOutstanding(previous.stage)) this.stopOutstanding(previous);
				this.releaseAnswered(previous, input);
			}
			this.joinWithheld = null;
		}
		const kept = sameChannel ? this.keptRecipients(previous, input.serverRinging) : [];
		const recipients = [...new Set([...kept, ...request.recipients])];
		const id = ++this.nextId;
		this.settlers.set(id, settle);
		this.commit({
			id,
			channelId: request.channelId,
			recipients,
			ringTo: [...request.recipients],
			origin: 'later',
			fallback: sameChannel ? {...previous, fallback: null} : null,
			notBefore: request.notBefore,
			attemptStartedAt: null,
			attached: false,
			ringingSeen: false,
			stage: 'pending',
			fluxerVoice: false,
		});
		if (this.lastInput !== null) this.sync(this.lastInput);
	}

	private keptRecipients(previous: CallRingRecord, serverRinging: ReadonlyArray<string> | null): ReadonlyArray<string> {
		if (isLive(previous.stage)) return previous.recipients;
		if (serverRinging === null) return [];
		return previous.recipients.filter((userId) => serverRinging.includes(userId));
	}

	private ringWithoutRingback(request: CallRingRequest, settle: CallRingSettle): void {
		this.host.ringOutsideCall(request.channelId, request.recipients).then(
			() => settle({kind: 'rung'}),
			(error: unknown) => settle(this.failureOutcome(error)),
		);
	}

	private ringOutsideFluxerVoice(request: CallRingRequest, settle: CallRingSettle): void {
		this.host.ringOutsideCall(request.channelId, request.recipients).then(
			() => settle({kind: 'rung'}),
			(error: unknown) => settle({kind: 'failed', error}),
		);
	}

	private failureOutcome(error: unknown): CallRingOutcome {
		return this.host.classifyFailure(error) === 'refused' ? {kind: 'refused', error} : {kind: 'failed', error};
	}

	private settle(id: number, outcome: CallRingOutcome): void {
		const settle = this.settlers.get(id);
		if (settle === undefined) return;
		this.settlers.delete(id);
		settle(outcome);
	}

	private flushDeferred(input: CallRingbackInput): void {
		if (this.deferred.length === 0) return;
		this.settleDeferred((deferred) => !isCallRunningIn(input.slot, deferred.request.channelId));
		const ready = this.deferred.filter((deferred) => !holdsLaterRing(this.record, deferred.request.channelId));
		if (ready.length === 0) return;
		this.deferred = this.deferred.filter((deferred) => !ready.includes(deferred));
		for (const deferred of ready) this.startLater(deferred.request, deferred.settle);
	}

	private settleDeferred(matches: (deferred: DeferredCallRing) => boolean): void {
		const cancelled = this.deferred.filter(matches);
		if (cancelled.length === 0) return;
		this.deferred = this.deferred.filter((deferred) => !matches(deferred));
		for (const deferred of cancelled) deferred.settle({kind: 'cancelled'});
	}

	private syncPending(record: CallRingRecord, input: CallRingbackInput): void {
		const running = isCallRunningIn(input.slot, record.channelId);
		const ready = input.engine === 'fluxer_voice' || (input.engine === 'other' && isConnected(input.slot));
		if (running && ready && (input.slot.attemptStartedAt >= record.notBefore || !record.attached)) {
			this.send(record, input.slot.attemptStartedAt, input.engine === 'fluxer_voice');
			return;
		}
		if (running || isFailedIn(input.slot, record.channelId)) {
			if (!record.attached) this.commit({...record, attached: true});
			return;
		}
		if (record.attached) this.commit(null);
	}

	private noteRinging(record: CallRingRecord, serverRinging: ReadonlyArray<string> | null): CallRingRecord {
		if (record.ringingSeen || serverRinging === null) return record;
		return record.recipients.some((userId) => serverRinging.includes(userId)) ? {...record, ringingSeen: true} : record;
	}

	private ringingEmptied(record: CallRingRecord, serverRinging: ReadonlyArray<string> | null): boolean {
		if (!record.ringingSeen || serverRinging === null) return false;
		return !record.recipients.some((userId) => serverRinging.includes(userId));
	}

	private armUnseenTimer(record: CallRingRecord): void {
		this.clearUnseenTimer();
		this.cancelUnseenTimer = this.host.schedule(CALL_RING_UNSEEN_TIMEOUT_MS, () => {
			this.cancelUnseenTimer = null;
			const current = this.record;
			const fallback = current === null ? null : current.fallback;
			if (current !== null && fallback !== null && fallback.id === record.id && !fallback.ringingSeen) {
				this.commit({...current, fallback: {...fallback, ringingSeen: true}});
				return;
			}
			if (current === null || current.id !== record.id || current.ringingSeen || !isOutstanding(current.stage)) return;
			this.commit({...current, ringingSeen: true});
			if (this.lastInput !== null) this.sync(this.lastInput);
		});
	}

	private clearUnseenTimer(): void {
		this.cancelUnseenTimer?.();
		this.cancelUnseenTimer = null;
	}

	private settleWithheldJoin(input: CallRingbackInput): void {
		const channelId = this.joinWithheld;
		if (channelId === null) return;
		const record = this.record;
		const stage =
			record !== null && record.channelId === channelId && isCallRunningIn(input.slot, channelId) ? record.stage : null;
		if (stage === 'sending') return;
		this.joinWithheld = null;
		if (stage === 'pending' || stage === 'unanswered') this.host.releaseJoinSound(channelId);
	}

	private releaseAnswered(record: CallRingRecord, input: CallRingbackInput | null): void {
		if (record.stage !== 'answered' || input === null || input.calleeJoined) return;
		const serverRinging = input.serverRinging;
		if (serverRinging === null) return;
		const stillRinging = record.recipients.filter((userId) => serverRinging.includes(userId));
		if (stillRinging.length > 0) this.host.stopRinging(record.channelId, stillRinging);
	}

	private send(record: CallRingRecord, attemptStartedAt: number, fluxerVoice: boolean): void {
		const sending: CallRingRecord = {...record, attemptStartedAt, attached: true, stage: 'sending', fluxerVoice};
		const controller = new AbortController();
		this.inFlight.set(sending.id, controller);
		this.commit(sending);
		if (record.origin === 'start') this.host.markRingSent();
		this.host.ring(record.channelId, record.ringTo, controller.signal, fluxerVoice).then(
			() => this.handleRingSucceeded(sending),
			(error: unknown) => this.handleRingFailed(sending, error),
		);
	}

	private handleRingSucceeded(sent: CallRingRecord): void {
		this.inFlight.delete(sent.id);
		this.settle(sent.id, {kind: 'rung'});
		if (this.stoppedInFlight.delete(sent.id)) {
			this.stopLandedRing(sent);
			return;
		}
		const record = this.record;
		if (record === null || record.id !== sent.id || record.stage !== 'sending') return;
		if (record.recipients.length === 0) {
			this.commit({...record, fallback: null, stage: 'unanswered'});
		} else {
			const ringing: CallRingRecord = {...record, fallback: null, stage: 'ringing'};
			this.commit(ringing);
			if (!ringing.ringingSeen) this.armUnseenTimer(ringing);
		}
		if (this.lastInput !== null) this.sync(this.lastInput);
	}

	private stopLandedRing(sent: CallRingRecord): void {
		const current = this.record;
		const rungAgain = current !== null && current.channelId === sent.channelId && isOutstanding(current.stage);
		if (!rungAgain && sent.recipients.length > 0) this.host.stopRinging(sent.channelId, sent.recipients);
	}

	private handleRingFailed(sent: CallRingRecord, error: unknown): void {
		this.inFlight.delete(sent.id);
		if (this.stoppedInFlight.delete(sent.id)) {
			this.stopLandedRing(sent);
			return;
		}
		const record = this.record;
		if (sent.origin === 'later') {
			this.settle(sent.id, this.failureOutcome(error));
			if (record === null || record.id !== sent.id || record.stage !== 'sending') return;
			this.commit(record.fallback);
			if (this.lastInput !== null) this.sync(this.lastInput);
			return;
		}
		if (record === null || record.id !== sent.id || record.stage !== 'sending') return;
		if (!record.fluxerVoice) {
			const refused = this.host.classifyFailure(error) === 'refused';
			this.commit({...record, stage: refused ? 'refused' : 'unanswered'});
			if (refused) this.host.refusedOutsideFluxerVoice(record.channelId, error);
			if (this.lastInput !== null) this.sync(this.lastInput);
			return;
		}
		if (this.host.classifyFailure(error) === 'refused' && record.attemptStartedAt !== null) {
			this.commit({...record, stage: 'refused'});
			this.host.refused(record.channelId, record.attemptStartedAt, error);
		} else {
			this.commit({
				...record,
				id: ++this.nextId,
				attemptStartedAt: null,
				notBefore: this.host.now(),
				ringingSeen: false,
				stage: 'pending',
			});
		}
		if (this.lastInput !== null) this.sync(this.lastInput);
	}

	private stopOutstanding(record: CallRingRecord): void {
		if (record.recipients.length > 0) this.host.stopRinging(record.channelId, record.recipients);
		if (record.stage !== 'sending') return;
		this.stoppedInFlight.add(record.id);
		this.inFlight.get(record.id)?.abort();
	}

	private syncSound(on: boolean): void {
		if (on === this.soundOn) return;
		this.soundOn = on;
		if (!on) {
			this.host.stopSound();
			return;
		}
		this.host.startSound();
		const record = this.record;
		if (record !== null && record.origin === 'start' && this.ringbackMarked !== record.id) {
			this.ringbackMarked = record.id;
			this.host.markRingbackStarted();
		}
	}

	private commit(record: CallRingRecord | null): void {
		const previous = this.record;
		if (previous !== null && previous.id !== record?.id) this.settle(previous.id, {kind: 'cancelled'});
		runInAction(() => {
			this.record = record;
		});
	}
}
