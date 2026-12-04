// SPDX-License-Identifier: AGPL-3.0-or-later

import i18n from '@app/app/I18n';
import {
	GENERIC_ERROR_BODY_DESCRIPTOR,
	RATE_LIMITED_ERROR_BODY_DESCRIPTOR,
} from '@app/features/app/components/alerts/CommonErrorModalDescriptors';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import StageChannels from '@app/features/voice/state/StageChannels';
import type {StageInstanceWire} from '@app/features/voice/state/StageWireTypes';
import type {StageRole} from '@app/features/voice/utils/StageUtils';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {StageInstancePrivacyLevel} from '@fluxer/constants/src/StageConstants';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const logger = new Logger('StageCommands');

const STAGE_SPEAKERS_FULL_DESCRIPTOR = msg({
	message: 'The stage is full.',
	comment: 'Toast shown when inviting or promoting a stage speaker would go over the speaker limit.',
});
const STAGE_REQUEST_QUEUE_FULL_DESCRIPTOR = msg({
	message: 'Too many people are asking to speak right now.',
	comment: 'Toast shown when raising a hand in a stage fails because too many people are already asking to speak.',
});
const STAGE_NOT_LIVE_DESCRIPTOR = msg({
	message: "This stage isn't live.",
	comment:
		'Toast shown when a stage action needs a live stage, for example when the stage ended or has not started yet.',
});
const STAGE_UNAVAILABLE_DESCRIPTOR = msg({
	message: "Stages aren't available in this community right now.",
	comment: 'Toast shown when stage channels are turned off for the community or the instance.',
});
const STAGE_NOT_IN_STAGE_DESCRIPTOR = msg({
	message: "This member isn't in the stage anymore.",
	comment: 'Toast shown when a stage action targets someone who has left the stage.',
});
const STAGE_REQUEST_CLOCK_DESCRIPTOR = msg({
	message: "Your device's clock is set too far ahead. Check its date and time, then raise your hand again.",
	comment:
		'Toast shown when raising a hand in a stage fails because the time sent from the device is far in the future.',
});

const SELF_ACTION_WINDOW_MS = 10_000;
let expectedSelfRole: {role: StageRole; at: number} | null = null;

function resolveStageErrorMessage(code: string | undefined): MessageDescriptor {
	switch (code) {
		case APIErrorCodes.STAGE_SPEAKERS_FULL:
			return STAGE_SPEAKERS_FULL_DESCRIPTOR;
		case APIErrorCodes.STAGE_REQUEST_QUEUE_FULL:
			return STAGE_REQUEST_QUEUE_FULL_DESCRIPTOR;
		case APIErrorCodes.UNKNOWN_STAGE_INSTANCE:
			return STAGE_NOT_LIVE_DESCRIPTOR;
		case APIErrorCodes.STAGE_CHANNELS_UNAVAILABLE:
		case APIErrorCodes.STAGE_UNAVAILABLE:
			return STAGE_UNAVAILABLE_DESCRIPTOR;
		case APIErrorCodes.USER_NOT_IN_STAGE:
		case APIErrorCodes.UNKNOWN_VOICE_STATE:
			return STAGE_NOT_IN_STAGE_DESCRIPTOR;
		case APIErrorCodes.REQUEST_TO_SPEAK_TIMESTAMP_INVALID:
			return STAGE_REQUEST_CLOCK_DESCRIPTOR;
		case APIErrorCodes.RATE_LIMITED:
			return RATE_LIMITED_ERROR_BODY_DESCRIPTOR;
		default:
			return GENERIC_ERROR_BODY_DESCRIPTOR;
	}
}

export function showStageActionError(error: unknown): void {
	ToastCommands.createToast({type: 'error', children: i18n._(resolveStageErrorMessage(failureCode(error)))});
}

export function consumeSelfStageTransition(role: StageRole): boolean {
	const expected = expectedSelfRole;
	if (!expected || expected.role !== role || Date.now() - expected.at >= SELF_ACTION_WINDOW_MS) return false;
	expectedSelfRole = null;
	return true;
}

async function runStageAction(action: string, request: () => Promise<unknown>): Promise<boolean> {
	try {
		await request();
		return true;
	} catch (error) {
		logger.warn('Stage action failed', {action, error});
		showStageActionError(error);
		return false;
	}
}

export async function startStage(
	channelId: string,
	options: {topic: string; sendStartNotification: boolean},
): Promise<StageInstanceWire> {
	const response = await http.post<StageInstanceWire>(Endpoints.STAGE_INSTANCES, {
		body: {
			channel_id: channelId,
			topic: options.topic.trim(),
			privacy_level: StageInstancePrivacyLevel.GUILD_ONLY,
			send_start_notification: options.sendStartNotification,
		},
	});
	StageChannels.upsertInstance(response.body);
	return response.body;
}

export async function updateStageTopic(channelId: string, topic: string): Promise<StageInstanceWire> {
	const response = await http.patch<StageInstanceWire>(Endpoints.STAGE_INSTANCE(channelId), {
		body: {topic: topic.trim()},
	});
	StageChannels.upsertInstance(response.body);
	return response.body;
}

export async function endStage(channelId: string, options: {disconnectAll: boolean}): Promise<void> {
	await http.delete(Endpoints.STAGE_INSTANCE(channelId), {
		query: options.disconnectAll ? {disconnect_all: 'true'} : undefined,
	});
}

function patchOwnVoiceState(guildId: string, body: Record<string, unknown>): Promise<unknown> {
	return http.patch(Endpoints.GUILD_VOICE_STATE(guildId), {body});
}

function changeOwnRole(guildId: string, role: StageRole, body: Record<string, unknown>): Promise<unknown> {
	expectedSelfRole = {role, at: Date.now()};
	return patchOwnVoiceState(guildId, body);
}

function patchMemberVoiceState(guildId: string, userId: string, body: Record<string, unknown>): Promise<unknown> {
	return http.patch(Endpoints.GUILD_VOICE_STATE(guildId, userId), {body});
}

export function raiseHand(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction('raise', () =>
		patchOwnVoiceState(guildId, {channel_id: channelId, request_to_speak_timestamp: new Date().toISOString()}),
	);
}

export function lowerHand(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction('lower', () =>
		changeOwnRole(guildId, 'audience', {channel_id: channelId, request_to_speak_timestamp: null}),
	);
}

export function acceptSpeakerInvite(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction('accept', () =>
		changeOwnRole(guildId, 'speaker', {channel_id: channelId, suppress: false, request_to_speak_timestamp: null}),
	);
}

export function declineSpeakerInvite(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction('decline', () =>
		changeOwnRole(guildId, 'audience', {channel_id: channelId, suppress: true, request_to_speak_timestamp: null}),
	);
}

async function stopLocalStageMedia(): Promise<void> {
	const engine = VoiceRuntime.engine;
	if (!engine) return;
	if (LocalVoiceState.getSelfVideo()) await engine.setCameraEnabled(false);
	if (LocalVoiceState.getSelfStream()) await engine.setScreenShareEnabled(false);
}

export function moveSelfToAudience(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction('demote-self', async () => {
		await stopLocalStageMedia();
		return changeOwnRole(guildId, 'audience', {channel_id: channelId, suppress: true});
	});
}

export function speakOnStage(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction('promote-self', () =>
		changeOwnRole(guildId, 'speaker', {channel_id: channelId, suppress: false}),
	);
}

export function bringToStage(guildId: string, channelId: string, userId: string): Promise<boolean> {
	return runStageAction('bring-up', () =>
		patchMemberVoiceState(guildId, userId, {channel_id: channelId, suppress: false}),
	);
}

export function moveToAudience(guildId: string, channelId: string, userId: string): Promise<boolean> {
	return runStageAction('demote', () =>
		patchMemberVoiceState(guildId, userId, {channel_id: channelId, suppress: true}),
	);
}
