// SPDX-License-Identifier: AGPL-3.0-or-later

import {DAVEInboundKind, DAVEOutboundKind} from '../protocol/VoiceProtocol';

const UINT16_MAX = 0xffff;
const NO_SEQUENCE = -1;
const VOICE_SEQUENCE_APPLICATIONS_MAX = 256;
const VOICE_DAVE_OUTBOUND_JOURNAL_MAX = 256;

export type VoiceSequenceFailure =
	| {
			readonly reason: 'unexpected-sequence';
			readonly sequence: number;
			readonly expected: number;
			readonly lastReceivedSeq: number;
	  }
	| {
			readonly reason: 'sequence-application-overflow';
			readonly sequence: number;
			readonly limit: number;
	  };

interface VoiceGatewaySequenceJournalOptions {
	readonly onFailure: (failure: VoiceSequenceFailure) => void;
}

export class VoiceGatewaySequenceJournal {
	private readonly onFailure: (failure: VoiceSequenceFailure) => void;
	private readonly sequences = new Uint16Array(VOICE_SEQUENCE_APPLICATIONS_MAX);
	private readonly receivedBefore = new Int32Array(VOICE_SEQUENCE_APPLICATIONS_MAX);
	private readonly applicationStates = new Uint8Array(VOICE_SEQUENCE_APPLICATIONS_MAX);
	private readonly outboundKinds = new Array<DAVEOutboundKind | null>(VOICE_DAVE_OUTBOUND_JOURNAL_MAX).fill(null);
	private sequenceHead = 0;
	private sequenceLength = 0;
	private outboundLength = 0;
	private lastAppliedSequence = NO_SEQUENCE;
	private lastReceivedSequence = NO_SEQUENCE;

	constructor(options: VoiceGatewaySequenceJournalOptions) {
		this.onFailure = options.onFailure;
	}

	get lastSequence(): number {
		return this.lastAppliedSequence;
	}

	get hasPendingApplication(): boolean {
		for (let offset = 0; offset < this.sequenceLength; offset += 1) {
			const index = (this.sequenceHead + offset) % VOICE_SEQUENCE_APPLICATIONS_MAX;
			if (this.applicationStates[index] === 0) {
				return true;
			}
		}
		return false;
	}

	get hasUnacknowledgedDAVEOutbound(): boolean {
		return this.outboundLength > 0;
	}

	expectedInboundSequence(): number {
		const nextSequence = this.lastReceivedSequence + 1;
		if (nextSequence > UINT16_MAX) {
			return 0;
		}
		return nextSequence;
	}

	get received(): boolean {
		return this.lastReceivedSequence !== NO_SEQUENCE;
	}

	continueAfter(sequence: number): void {
		this.lastReceivedSequence = sequence;
		this.lastAppliedSequence = sequence;
	}

	begin(sequence: number, applied: boolean): boolean {
		const expected = this.expectedInboundSequence();
		if (sequence !== expected) {
			this.onFailure({
				reason: 'unexpected-sequence',
				sequence,
				expected,
				lastReceivedSeq: this.lastReceivedSequence,
			});
			return false;
		}
		if (applied) {
			this.lastReceivedSequence = sequence;
			if (this.sequenceLength === 0) {
				this.lastAppliedSequence = sequence;
			}
			return true;
		}
		if (this.sequenceLength >= VOICE_SEQUENCE_APPLICATIONS_MAX) {
			this.onFailure({
				reason: 'sequence-application-overflow',
				sequence,
				limit: VOICE_SEQUENCE_APPLICATIONS_MAX,
			});
			return false;
		}
		const index = (this.sequenceHead + this.sequenceLength) % VOICE_SEQUENCE_APPLICATIONS_MAX;
		this.sequences[index] = sequence;
		this.receivedBefore[index] = this.lastReceivedSequence;
		this.applicationStates[index] = 0;
		this.sequenceLength += 1;
		this.lastReceivedSequence = sequence;
		return true;
	}

	complete(sequence: number): boolean {
		for (let offset = 0; offset < this.sequenceLength; offset += 1) {
			const index = (this.sequenceHead + offset) % VOICE_SEQUENCE_APPLICATIONS_MAX;
			if (this.sequences[index] === sequence) {
				return this.completeAtIndex(index);
			}
		}
		return false;
	}

	recordDAVEOutbound(kind: DAVEOutboundKind): boolean {
		if (this.outboundLength >= VOICE_DAVE_OUTBOUND_JOURNAL_MAX) {
			return false;
		}
		this.outboundKinds[this.outboundLength] = kind;
		this.outboundLength += 1;
		return true;
	}

	acknowledgeDAVEOutbound(controlKind: DAVEInboundKind): void {
		let writeIndex = 0;
		for (let readIndex = 0; readIndex < this.outboundLength; readIndex += 1) {
			const kind = this.outboundKinds[readIndex];
			if (kind == null || this.isAcknowledgedBy(kind, controlKind)) {
				continue;
			}
			this.outboundKinds[writeIndex] = kind;
			writeIndex += 1;
		}
		this.outboundKinds.fill(null, writeIndex, this.outboundLength);
		this.outboundLength = writeIndex;
	}

	reset(): void {
		this.applicationStates.fill(0);
		this.outboundKinds.fill(null, 0, this.outboundLength);
		this.sequenceHead = 0;
		this.sequenceLength = 0;
		this.outboundLength = 0;
		this.lastAppliedSequence = NO_SEQUENCE;
		this.lastReceivedSequence = NO_SEQUENCE;
	}

	private drain(): void {
		while (this.sequenceLength > 0 && this.applicationStates[this.sequenceHead] !== 0) {
			this.applicationStates[this.sequenceHead] = 0;
			this.sequenceHead = (this.sequenceHead + 1) % VOICE_SEQUENCE_APPLICATIONS_MAX;
			this.sequenceLength -= 1;
		}
		this.lastAppliedSequence =
			this.sequenceLength === 0 ? this.lastReceivedSequence : this.receivedBefore[this.sequenceHead];
	}

	private completeAtIndex(index: number): boolean {
		if (this.applicationStates[index] !== 0) {
			return false;
		}
		this.applicationStates[index] = 1;
		this.drain();
		return true;
	}

	private isAcknowledgedBy(kind: DAVEOutboundKind, controlKind: DAVEInboundKind): boolean {
		switch (controlKind) {
			case DAVEInboundKind.PROPOSALS:
			case DAVEInboundKind.WELCOME:
				return kind === DAVEOutboundKind.KEY_PACKAGE;
			case DAVEInboundKind.ANNOUNCE_COMMIT:
				return kind === DAVEOutboundKind.COMMIT_WELCOME;
			case DAVEInboundKind.EXECUTE_TRANSITION:
				return kind === DAVEOutboundKind.COMMIT_WELCOME || kind === DAVEOutboundKind.TRANSITION_READY;
			case DAVEInboundKind.PREPARE_EPOCH:
				return kind === DAVEOutboundKind.INVALID_COMMIT_WELCOME;
			default:
				return false;
		}
	}
}
