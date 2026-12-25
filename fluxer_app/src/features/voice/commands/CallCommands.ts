// SPDX-License-Identifier: AGPL-3.0-or-later

import {showDmActionErrorModal} from '@app/features/app/components/alerts/DmActionErrorModal';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import Channels from '@app/features/channel/state/Channels';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import Sound from '@app/features/ui/state/Sound';
import Users from '@app/features/user/state/Users';
import {currentGeoCoordinates, requestCallStopRinging} from '@app/features/voice/commands/CallRingRequests';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {requestVoiceStageFocus} from '@app/features/voice/presentation/VoiceStageFocusHandoff';
import CallInitiator from '@app/features/voice/state/CallInitiator';
import CallState from '@app/features/voice/state/CallState';
import RtcRegions from '@app/features/voice/state/RtcRegions';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {AUTOMATIC_VOICE_REGION_ID} from '@fluxer/constants/src/ChannelConstants';
import type {RtcRegionResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';

interface CallEligibilityResponse {
	ringable: boolean;
}

interface CallRegionPatch {
	region: string;
	latitude?: string;
	longitude?: string;
}

const logger = new Logger('CallCommands');

let callRingSourcesAttached = false;

function attachCallRingSources(): void {
	if (callRingSourcesAttached) return;
	callRingSourcesAttached = true;
	VoiceRuntime.attachCallRingSources({
		serverRinging: (channelId) => CallState.getCall(channelId)?.ringing ?? null,
		classifyFailure: (error) => (failureCode(error) === APIErrorCodes.NEW_CONVERSATIONS_LIMITED ? 'refused' : 'other'),
		onRefused: (error) => showDmActionErrorModal(error),
		leave: (channelId) => {
			void leaveCall(channelId);
		},
	});
}

function channelRecipientIds(channelId: string, currentUserId: string): Array<string> {
	const channel = Channels.getChannel(channelId);
	return channel ? channel.recipientIds.filter((id) => id !== currentUserId) : [];
}

function initiatedRingingRecipients(channelId: string): Array<string> {
	const callRinging = CallState.getCall(channelId)?.ringing ?? [];
	const initiatedRecipients = CallInitiator.getInitiatedRecipients(channelId);
	const initiatedSet = initiatedRecipients.length > 0 ? new Set(initiatedRecipients) : null;
	return initiatedSet ? callRinging.filter((userId) => initiatedSet.has(userId)) : callRinging;
}

function callRegionPatch(region: string): CallRegionPatch {
	return {
		region,
		...(region === AUTOMATIC_VOICE_REGION_ID ? currentGeoCoordinates() : {}),
	};
}

const CALL_ELIGIBILITY_PREFETCH_TTL_MS = 30_000;

interface PrefetchedCallEligibility {
	readonly at: number;
	readonly result: Promise<CallEligibilityResponse>;
}

const prefetchedCallEligibility = new Map<string, PrefetchedCallEligibility>();

async function fetchCallEligibility(channelId: string): Promise<CallEligibilityResponse> {
	const response = await http.get<CallEligibilityResponse>(Endpoints.CHANNEL_CALL(channelId));
	return response.body ?? {ringable: false};
}

export function prefetchCallEligibility(channelId: string): void {
	const cached = prefetchedCallEligibility.get(channelId);
	if (cached !== undefined && Date.now() - cached.at < CALL_ELIGIBILITY_PREFETCH_TTL_MS) return;
	const result = fetchCallEligibility(channelId);
	const entry = {at: Date.now(), result};
	prefetchedCallEligibility.set(channelId, entry);
	result.catch((error: unknown) => {
		if (prefetchedCallEligibility.get(channelId) === entry) prefetchedCallEligibility.delete(channelId);
		logger.debug('Call eligibility prefetch failed', {channelId, error});
	});
}

export function checkCallEligibility(channelId: string): Promise<CallEligibilityResponse> {
	const cached = prefetchedCallEligibility.get(channelId);
	prefetchedCallEligibility.delete(channelId);
	if (cached !== undefined && Date.now() - cached.at < CALL_ELIGIBILITY_PREFETCH_TTL_MS) return cached.result;
	return fetchCallEligibility(channelId);
}

export async function ringParticipants(channelId: string, recipients: ReadonlyArray<string>): Promise<void> {
	attachCallRingSources();
	const outcome = await VoiceRuntime.ringCallRecipients({channelId, recipients, notBefore: performance.now()});
	if (outcome.kind === 'refused') showDmActionErrorModal(outcome.error);
	if (outcome.kind === 'failed') throw outcome.error;
}

export async function stopRingingParticipants(channelId: string, recipients?: Array<string>): Promise<void> {
	return requestCallStopRinging(channelId, recipients);
}

export function startCall(
	channelId: string,
	{silent, inputTimeStamp}: {silent: boolean; inputTimeStamp?: number},
): void {
	const currentUser = Users.getCurrentUser();
	if (!currentUser) {
		return;
	}
	const recipients = channelRecipientIds(channelId, currentUser.id);
	const notBefore = inputTimeStamp ?? performance.now();
	attachCallRingSources();
	CallInitiator.markInitiated(channelId, recipients);
	VoiceRuntime.requestCallRing({channelId, recipients: silent ? [] : recipients, notBefore});
	void VoiceRuntime.joinVoiceChannel(null, channelId, {navigate: true, inputTimeStamp});
}

export function joinCall(channelId: string, inputTimeStamp?: number, options: {answer?: boolean} = {}): void {
	const currentUser = Users.getCurrentUser();
	if (!currentUser) {
		return;
	}
	if (options.answer === true) {
		VoiceRuntime.cancelCallRing(channelId);
		requestVoiceStageFocus(channelId);
	}
	CallState.clearPendingRinging(channelId, [currentUser.id]);
	Sound.stopIncomingRing();
	void VoiceRuntime.joinVoiceChannel(null, channelId, {navigate: true, inputTimeStamp});
	if (options.answer === true) VoiceRuntime.releaseJoinNavigation({guildId: null, channelId});
}

export async function leaveCall(channelId: string): Promise<void> {
	const currentUser = Users.getCurrentUser();
	if (!currentUser) {
		return;
	}
	Sound.stopIncomingRing();
	const ownedByRingback = VoiceRuntime.callRingback.owns(channelId);
	VoiceRuntime.cancelCallRing(channelId);
	const toStop = ownedByRingback ? [] : initiatedRingingRecipients(channelId);
	if (toStop.length > 0) {
		try {
			await requestCallStopRinging(channelId, toStop);
		} catch (error) {
			logger.error('Failed to stop ringing pending recipients:', error);
		}
	}
	CallInitiator.clearChannel(channelId);
	void VoiceRuntime.engine?.disconnectFromVoiceChannel('user');
}

export function rejectCall(channelId: string): void {
	const currentUser = Users.getCurrentUser();
	if (!currentUser) {
		return;
	}
	CallState.clearPendingRinging(channelId, [currentUser.id]);
	const connectedChannelId = VoiceRuntime.channelId;
	if (connectedChannelId === channelId) {
		void VoiceRuntime.engine?.disconnectFromVoiceChannel('user');
	}
	void requestCallStopRinging(channelId).catch((error) => {
		logger.error('Failed to stop ringing:', error);
	});
	CallInitiator.clearChannel(channelId);
}

export function ignoreCall(channelId: string): void {
	const currentUser = Users.getCurrentUser();
	if (!currentUser) {
		return;
	}
	CallState.clearPendingRinging(channelId, [currentUser.id]);
	void requestCallStopRinging(channelId, [currentUser.id]).catch((error) => {
		logger.error('Failed to stop ringing:', error);
	});
}

export async function fetchCallRegions(channelId: string): Promise<Array<RtcRegionResponse>> {
	const channel = Channels.getChannel(channelId);
	if (channel?.isPrivate()) {
		return RtcRegions.getRegions();
	}
	const response = await http.get<Array<RtcRegionResponse>>(Endpoints.CHANNEL_RTC_REGIONS(channelId));
	return response.body ?? [];
}

export async function updateCallRegion(channelId: string, region: string): Promise<void> {
	await http.patch(Endpoints.CHANNEL_CALL(channelId), {body: callRegionPatch(region)});
}
