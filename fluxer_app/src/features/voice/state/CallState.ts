// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {ChannelMessages} from '@app/features/messaging/state/ChannelMessages';
import Messages from '@app/features/messaging/state/MessagingMessages';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import CallInitiator from '@app/features/voice/state/CallInitiator';
import {
	type Call,
	type CallStateEvent,
	type CallStateSnapshot,
	createCallStateSnapshot,
	type GatewayCallData,
	getActiveCallsFromSnapshot,
	getCallFromSnapshot,
	hasActiveCallInSnapshot,
	isDifferentCallInstance,
	isEndedCallInSnapshot,
	isUserPendingRingingInSnapshot,
	transitionCallStateSnapshot,
} from '@app/features/voice/state/CallStateMachine';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {ME} from '@fluxer/constants/src/AppConstants';
import {makeAutoObservable, observable} from 'mobx';

export type {Call, GatewayCallData};

interface CallMessageOrigin {
	readonly messageId: string;
	readonly authorId: string;
}

class CallState {
	calls = observable.map<string, Call>();
	callMessageOrigins = observable.map<string, CallMessageOrigin>();
	private snapshot: CallStateSnapshot = createCallStateSnapshot();

	constructor() {
		makeAutoObservable<CallState, 'snapshot' | 'transition' | 'syncCallsFromSnapshot' | 'releaseStaleInitiatorMark'>(
			this,
			{
				snapshot: false,
				transition: false,
				syncCallsFromSnapshot: false,
				getCall: false,
				getActiveCalls: false,
				hasActiveCall: false,
				getParticipants: false,
				isUserPendingRinging: false,
				isEndedCall: false,
				getCallerId: false,
				releaseStaleInitiatorMark: false,
			},
			{autoBind: true},
		);
	}

	getCall(channelId: string): Call | undefined {
		return this.calls.get(channelId);
	}

	getActiveCalls(): Array<Call> {
		const participantsByChannel: Record<string, Array<string>> = {};
		for (const call of this.calls.values()) {
			participantsByChannel[call.channelId] = this.getParticipants(call.channelId);
		}
		return getActiveCallsFromSnapshot(this.snapshot, participantsByChannel);
	}

	hasActiveCall(channelId: string): boolean {
		return hasActiveCallInSnapshot(this.snapshot, channelId, this.getParticipants(channelId));
	}

	getParticipants(channelId: string): Array<string> {
		const voiceStates = VoiceRuntime.getAllVoiceStatesInChannel(ME, channelId);
		const participantIds: Array<string> = [];
		const seenParticipantIds = new Set<string>();
		for (const connectionId in voiceStates) {
			const voiceState = voiceStates[connectionId];
			const userId = voiceState?.user_id;
			if (!userId || seenParticipantIds.has(userId)) continue;
			seenParticipantIds.add(userId);
			participantIds.push(userId);
		}
		return participantIds.sort();
	}

	noteCallMessage(channelId: string, messageId: string, authorId: string): void {
		const known = this.callMessageOrigins.get(channelId);
		if (known?.messageId === messageId && known.authorId === authorId) return;
		this.callMessageOrigins.set(channelId, {messageId, authorId});
	}

	getCallerId(channelId: string): string | null {
		const messageId = this.calls.get(channelId)?.messageId ?? null;
		if (messageId === null) return null;
		const origin = this.callMessageOrigins.get(channelId);
		if (origin?.messageId === messageId) return origin.authorId;
		void Messages.version;
		return ChannelMessages.get(channelId)?.get(messageId, true)?.author.id ?? null;
	}

	clearPendingRinging(channelId: string, userIds?: Array<string>): void {
		this.transition({type: 'ringing.clear', channelId, userIds});
	}

	isUserPendingRinging(channelId: string, userId?: string | null): boolean {
		return isUserPendingRingingInSnapshot(this.snapshot, channelId, userId);
	}

	isEndedCall(data: GatewayCallData): boolean {
		return isEndedCallInSnapshot(this.snapshot, data);
	}

	handleGatewayReady(currentUserId: string): void {
		for (const channelId of Object.keys(this.snapshot.context.pendingRinging)) {
			this.clearPendingRinging(channelId, isFluxerVoiceSwitchOn() ? [currentUserId] : undefined);
		}
	}

	handleCallCreate(data: {channelId: string; call?: GatewayCallData}): void {
		this.releaseStaleInitiatorMark(data.channelId, data.call);
		this.transition({type: 'call.create', channelId: data.channelId, call: data.call});
	}

	handleCallUpdate(data: GatewayCallData): void {
		this.releaseStaleInitiatorMark(data.channel_id, data);
		this.transition({type: 'call.update', call: data, dropEnded: isFluxerVoiceSwitchOn()});
	}

	handleCallDelete(data: {channelId: string}): void {
		CallInitiator.clearChannel(data.channelId);
		this.transition({type: 'call.delete', channelId: data.channelId});
	}

	handleCallParticipants(channelId: string, participants: Array<string>): void {
		this.transition({type: 'call.participants.update', channelId, participants});
	}

	private releaseStaleInitiatorMark(channelId: string, call: GatewayCallData | undefined): void {
		if (isDifferentCallInstance(this.calls.get(channelId), call)) {
			CallInitiator.clearChannel(channelId);
		} else if (!VoiceRuntime.isInDirectCall(channelId)) {
			CallInitiator.releaseLeftCall(channelId);
		}
	}

	private transition(event: CallStateEvent): void {
		this.snapshot = transitionCallStateSnapshot(this.snapshot, event);
		this.syncCallsFromSnapshot();
	}

	private syncCallsFromSnapshot(): void {
		const nextCalls = this.snapshot.context.calls;
		for (const channelId of Array.from(this.calls.keys())) {
			if (!getCallFromSnapshot(this.snapshot, channelId)) {
				this.calls.delete(channelId);
			}
		}
		for (const [channelId, call] of Object.entries(nextCalls)) {
			if (this.calls.get(channelId) !== call) {
				this.calls.set(channelId, call);
			}
		}
	}

	reset(): void {
		this.snapshot = createCallStateSnapshot();
		this.calls.clear();
		this.callMessageOrigins.clear();
	}
}

const callState = new CallState();

ResettableStates.register(callState, () => callState.reset());

export default callState;
