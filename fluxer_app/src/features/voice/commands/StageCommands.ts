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
import Users from '@app/features/user/state/Users';
import {confirmLeavingStageFor} from '@app/features/voice/commands/VoiceLeaveCommands';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {playSelfJoinChimeOnce} from '@app/features/voice/engine/VoiceSelfJoinChime';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import StageChannels from '@app/features/voice/state/StageChannels';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import type {StageInstanceWire} from '@app/features/voice/state/StageWireTypes';
import {isStageSpeakerState, type StageRole} from '@app/features/voice/utils/StageUtils';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {StageInstancePrivacyLevel} from '@fluxer/constants/src/StageConstants';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {when} from 'mobx';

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

const HAND_RAISED_DESCRIPTOR = msg({
	message: 'Hand raised. A stage moderator can invite you to speak.',
	comment: 'Toast shown right after a stage listener raises their hand while a stage moderator is in the stage.',
});
const HAND_RAISED_NO_MODERATOR_DESCRIPTOR = msg({
	message: 'Hand raised. No stage moderator is here right now.',
	comment:
		'Toast shown right after a stage listener raises their hand while nobody who can invite them to speak is in the stage.',
});

const HAND_RAISED_TOAST_MS = 5000;
const SELF_ACTION_WINDOW_MS = 10_000;
const STAGE_START_CONNECT_TIMEOUT_MS = 15_000;
const STAGE_START_PROMOTE_TIMEOUT_MS = 2_000;
const STAGE_START_LISTED_TIMEOUT_MS = 2_000;
const STAGE_START_COUNT_SETTLE_MS = 4_000;
let expectedSelfRole: {role: StageRole; at: number} | null = null;
let raisedHandToast: string | null = null;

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

interface StageMoveTarget {
	readonly guildId: string;
	readonly channelId: string;
	readonly connectionId: string;
	readonly userId: string;
	readonly role: StageRole;
}

function targetVoiceState(target: StageMoveTarget) {
	return VoiceRuntime.getAllVoiceStatesInChannel(target.guildId, target.channelId)[target.connectionId] ?? null;
}

async function runStageAction(
	action: string,
	request: () => Promise<unknown>,
	move: StageMoveTarget | null = null,
): Promise<boolean> {
	const token = move ? StageOptimisticRoles.begin(move.channelId, move.connectionId, move.userId, move.role) : null;
	try {
		await request();
		if (move && token !== null) StageOptimisticRoles.settleIfMatched(token, targetVoiceState(move));
		return true;
	} catch (error) {
		if (token !== null) StageOptimisticRoles.release(token);
		logger.warn('Stage action failed', {action, error});
		showStageActionError(error);
		return false;
	}
}

function ownMove(guildId: string, channelId: string, role: StageRole): StageMoveTarget | null {
	const connectionId = VoiceRuntime.connectionId;
	const userId = Users.getCurrentUser()?.id;
	if (!connectionId || !userId || VoiceRuntime.channelId !== channelId) return null;
	return {guildId, channelId, connectionId, userId, role};
}

function memberMove(guildId: string, channelId: string, userId: string, role: StageRole): StageMoveTarget | null {
	for (const [connectionId, voiceState] of Object.entries(
		VoiceRuntime.getAllVoiceStatesInChannel(guildId, channelId),
	)) {
		if (voiceState.user_id === userId) return {guildId, channelId, connectionId, userId, role};
	}
	const row = StageChannels.getAudienceView(channelId)?.items.find((item) => item?.userId === userId);
	return row ? {guildId, channelId, connectionId: row.connectionId, userId, role} : null;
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

export async function refreshStageInstance(channelId: string): Promise<void> {
	if (StageChannels.getInstance(channelId)) return;
	try {
		const response = await http.get<StageInstanceWire>(Endpoints.STAGE_INSTANCE(channelId));
		if (response.body && !StageChannels.getInstance(channelId)) StageChannels.upsertInstance(response.body);
	} catch (error) {
		if (failureCode(error) !== APIErrorCodes.UNKNOWN_STAGE_INSTANCE) logger.warn('Stage refresh failed', {error});
	}
}

function waitForVoice(predicate: () => boolean, timeout: number): Promise<boolean> {
	return when(
		() => {
			VoiceRuntime.getMobxSnapshot();
			return predicate();
		},
		{timeout},
	).then(
		() => true,
		() => false,
	);
}

function connectToStage(guildId: string, channelId: string): void {
	void VoiceRuntime.withEngine('join', (engine) => engine.connectToVoiceChannel(guildId, channelId));
}

function confirmLeavingStageForStart(channelId: string): Promise<boolean> {
	return new Promise((resolve) => {
		if (
			confirmLeavingStageFor(
				channelId,
				() => resolve(true),
				() => resolve(false),
			)
		)
			resolve(true);
	});
}

function isInStageVoice(guildId: string, channelId: string): boolean {
	return (
		VoiceRuntime.connected &&
		VoiceRuntime.channelId === channelId &&
		VoiceRuntime.getCurrentUserVoiceState(guildId)?.channel_id === channelId
	);
}

export function beginStartDraft(guildId: string, channelId: string): void {
	const idle = VoiceRuntime.channelId === null && !VoiceRuntime.connecting;
	StageStartDraft.begin(channelId, idle, StageChannels.getListenerCount(channelId), LocalVoiceState.getSelfMute());
	if (idle) connectToStage(guildId, channelId);
}

export async function cancelStartDraft(channelId: string): Promise<void> {
	if (!StageStartDraft.isDrafting(channelId)) return;
	if (StageStartDraft.ownsConnection && VoiceRuntime.channelId === channelId) {
		await VoiceRuntime.withEngine('action', (engine) => engine.disconnectFromVoiceChannel('user'));
	}
	if (!StageStartDraft.isDrafting(channelId)) return;
	StageStartDraft.end();
	const held = StageStartDraft.listeners(channelId, 0);
	await waitForVoice(() => StageChannels.getListenerCount(channelId) <= held, STAGE_START_COUNT_SETTLE_MS);
	StageStartDraft.releaseListeners(channelId);
}

export async function startStageFromDraft(
	guildId: string,
	channelId: string,
	options: {topic: string; sendStartNotification: boolean},
): Promise<boolean> {
	if (!(await confirmLeavingStageForStart(channelId))) return false;
	const ownsConnection = StageStartDraft.hidesConnection(channelId);
	if (
		VoiceRuntime.channelId !== channelId ||
		(!VoiceRuntime.connected && !VoiceRuntime.connecting && !VoiceRuntime.reconnecting)
	) {
		connectToStage(guildId, channelId);
	}
	if (!(await waitForVoice(() => isInStageVoice(guildId, channelId), STAGE_START_CONNECT_TIMEOUT_MS))) {
		throw new Error('Stage connection timed out');
	}
	const connectionId = VoiceRuntime.connectionId;
	if (connectionId && !isStageSpeakerState(VoiceRuntime.getCurrentUserVoiceState(guildId))) {
		await waitForVoice(() => StageChannels.isAudienceListed(channelId, connectionId), STAGE_START_LISTED_TIMEOUT_MS);
	}
	const move = ownMove(guildId, channelId, 'speaker');
	const token = move ? StageOptimisticRoles.begin(move.channelId, move.connectionId, move.userId, move.role) : null;
	StageStartDraft.setConfirming(channelId, true);
	try {
		await startStage(channelId, options);
	} catch (error) {
		StageStartDraft.setConfirming(channelId, false);
		if (token !== null) StageOptimisticRoles.release(token);
		throw error;
	}
	const onStage = () => isStageSpeakerState(VoiceRuntime.getCurrentUserVoiceState(guildId));
	if (!(await waitForVoice(onStage, STAGE_START_PROMOTE_TIMEOUT_MS))) {
		await changeOwnRole(guildId, 'speaker', {channel_id: channelId, suppress: false}).catch((error) =>
			logger.warn('Stage start self promote failed', {error}),
		);
		await waitForVoice(onStage, STAGE_START_PROMOTE_TIMEOUT_MS);
	}
	if (token !== null) StageOptimisticRoles.settleIfMatched(token, VoiceRuntime.getCurrentUserVoiceState(guildId));
	if (!StageStartDraft.isDrafting(channelId)) return true;
	StageStartDraft.end();
	StageStartDraft.releaseListeners(channelId);
	if (ownsConnection) void playSelfJoinChimeOnce(VoiceRuntime.connectionId);
	return true;
}

export async function updateStageTopic(channelId: string, topic: string): Promise<StageInstanceWire> {
	const response = await http.patch<StageInstanceWire>(Endpoints.STAGE_INSTANCE(channelId), {
		body: {topic: topic.trim()},
	});
	StageChannels.upsertInstance(response.body);
	return response.body;
}

export async function endStage(channelId: string, options: {disconnectAll: boolean}): Promise<void> {
	if (!options.disconnectAll) StageChannels.setEndingInPlace(channelId, true);
	try {
		await http.delete(Endpoints.STAGE_INSTANCE(channelId), {
			query: options.disconnectAll ? {disconnect_all: 'true'} : undefined,
		});
	} finally {
		StageChannels.setEndingInPlace(channelId, false);
	}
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
	const result = runStageAction(
		'raise',
		() => patchOwnVoiceState(guildId, {channel_id: channelId, request_to_speak_timestamp: new Date().toISOString()}),
		ownMove(guildId, channelId, 'requesting'),
	);
	const message = StageChannels.hasModeratorHere(guildId, channelId)
		? HAND_RAISED_DESCRIPTOR
		: HAND_RAISED_NO_MODERATOR_DESCRIPTOR;
	raisedHandToast = ToastCommands.createToast({type: 'info', timeout: HAND_RAISED_TOAST_MS, children: i18n._(message)});
	return result;
}

export function clearRaisedHandToast(): void {
	if (raisedHandToast === null) return;
	ToastCommands.destroyToast(raisedHandToast);
	raisedHandToast = null;
}

export function lowerHand(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction(
		'lower',
		() => changeOwnRole(guildId, 'audience', {channel_id: channelId, request_to_speak_timestamp: null}),
		ownMove(guildId, channelId, 'audience'),
	);
}

export function acceptSpeakerInvite(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction(
		'accept',
		() => changeOwnRole(guildId, 'speaker', {channel_id: channelId, suppress: false, request_to_speak_timestamp: null}),
		ownMove(guildId, channelId, 'speaker'),
	);
}

export function declineSpeakerInvite(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction(
		'decline',
		() => changeOwnRole(guildId, 'audience', {channel_id: channelId, suppress: true, request_to_speak_timestamp: null}),
		ownMove(guildId, channelId, 'audience'),
	);
}

async function stopLocalStageMedia(): Promise<void> {
	const engine = VoiceRuntime.engine;
	if (!engine) return;
	if (LocalVoiceState.getSelfVideo()) await engine.setCameraEnabled(false);
	if (LocalVoiceState.getSelfStream()) await engine.setScreenShareEnabled(false);
}

export function moveSelfToAudience(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction(
		'demote-self',
		async () => {
			await stopLocalStageMedia();
			return changeOwnRole(guildId, 'audience', {channel_id: channelId, suppress: true});
		},
		ownMove(guildId, channelId, 'audience'),
	);
}

export function speakOnStage(guildId: string, channelId: string): Promise<boolean> {
	return runStageAction(
		'promote-self',
		() => changeOwnRole(guildId, 'speaker', {channel_id: channelId, suppress: false}),
		ownMove(guildId, channelId, 'speaker'),
	);
}

export function bringToStage(guildId: string, channelId: string, userId: string): Promise<boolean> {
	const bot = Users.getUser(userId)?.bot ?? false;
	return runStageAction(
		'bring-up',
		() => patchMemberVoiceState(guildId, userId, {channel_id: channelId, suppress: false}),
		memberMove(guildId, channelId, userId, bot ? 'speaker' : 'invited'),
	);
}

export function moveToAudience(guildId: string, channelId: string, userId: string): Promise<boolean> {
	return runStageAction(
		'demote',
		() => patchMemberVoiceState(guildId, userId, {channel_id: channelId, suppress: true}),
		memberMove(guildId, channelId, userId, 'audience'),
	);
}
