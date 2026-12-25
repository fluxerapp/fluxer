// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {
	ListParticipantsParams,
	ListParticipantsResult,
	LiveKitParticipantRef,
	SetParticipantPermissionParams,
	VoiceParticipantRemovalCause,
} from '@app/api/infrastructure/ILiveKitService';
import {isDMRoom, parseParticipantMetadataWithRaw, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import {
	voiceParticipantConfirmUnavailableTotal,
	voiceParticipantsDisconnectedTotal,
} from '@app/api/voice/VoiceParticipantMetrics';
import {ms} from 'itty-time';
import type {ParticipantPermission} from 'livekit-server-sdk';

export interface VoiceParticipantSource {
	regionId: string;
	serverId: string;
}

export interface VoiceParticipantEvent {
	readonly event: 'participant_joined' | 'participant_left' | 'participant_connection_aborted';
	readonly room: string | null;
	readonly identity: string;
	readonly metadata: string;
	readonly permission: Partial<ParticipantPermission> | undefined;
}

export type VoiceParticipantBackend = 'livekit' | 'fluxer_voice';

export interface VoiceParticipantEventRules {
	readonly backend: VoiceParticipantBackend;
	resolveSource(raw: {region_id?: string; server_id?: string} | undefined): VoiceParticipantSource | undefined;
	isFromPinnedServer(
		guildId: GuildID | undefined,
		channelId: ChannelID,
		source: VoiceParticipantSource | undefined,
	): Promise<boolean>;
	deleteRoomServer(guildId: GuildID | undefined, channelId: ChannelID): Promise<void>;
	locateParticipant(params: {
		roomName: string | null;
		identity: string;
		metadata: string;
	}): Promise<Array<LiveKitParticipantRef>>;
	removeParticipant(ref: LiveKitParticipantRef, cause?: VoiceParticipantRemovalCause): Promise<void>;
	setParticipantPermission(params: SetParticipantPermissionParams): Promise<void>;
	listParticipants(params: ListParticipantsParams): Promise<ListParticipantsResult>;
	onConfirmed?(context: ParticipantContext, raw: ParticipantRaw): void;
}

interface VoiceWebhookParticipantContext {
	readonly type: 'dm' | 'guild';
	readonly channelId: ChannelID;
	readonly guildId?: GuildID;
}

type ParticipantContext = NonNullable<ReturnType<typeof parseParticipantMetadataWithRaw>>['context'];
type ParticipantRaw = NonNullable<ReturnType<typeof parseParticipantMetadataWithRaw>>['raw'];

type ConfirmOutcome =
	| {status: 'confirmed'}
	| {status: 'rejected'; error: string | undefined}
	| {status: 'unavailable'; error: unknown};

const CONFIRM_ATTEMPTS = 2;
const PENDING_EXPIRED = 'voice_pending_expired';
const DM_CONFIRM_RECHECK_DELAYS_MS = [ms('5 seconds'), ms('10 seconds')];

function engineName(rules: VoiceParticipantEventRules): string {
	return rules.backend === 'livekit' ? 'LiveKit' : 'fluxer_voice';
}

export function voiceParticipantMetricLabels(backend: VoiceParticipantBackend, labels: string): string {
	if (backend === 'livekit') return labels;
	return labels === '' ? 'backend="fluxer_voice"' : `${labels},backend="fluxer_voice"`;
}

function sleep(durationMs: number): Promise<void> {
	return new Promise((resolve) => {
		setTimeout(resolve, durationMs);
	});
}

export class VoiceParticipantEventService {
	constructor(private gatewayService: IGatewayService) {}

	async handleRoomFinished(roomName: string, rules: VoiceParticipantEventRules): Promise<void> {
		const context = parseRoomName(roomName);
		if (!context) {
			Logger.warn({roomName}, 'Unknown room name format');
			return;
		}
		const guildId = isDMRoom(context) ? undefined : context.guildId;
		Logger.debug(
			{roomName, contextType: context.type, guildId: guildId?.toString(), channelId: context.channelId.toString()},
			`Processing ${engineName(rules)} room_finished event`,
		);
		const source = rules.resolveSource(undefined);
		if (!(await rules.isFromPinnedServer(guildId, context.channelId, source))) {
			return;
		}
		await rules.deleteRoomServer(guildId, context.channelId);
		Logger.debug(
			{guildId: guildId?.toString(), channelId: context.channelId.toString()},
			'Cleared voice room server pinning',
		);
	}

	async handleParticipantJoined(participant: VoiceParticipantEvent, rules: VoiceParticipantEventRules): Promise<void> {
		const {room: roomName, identity, metadata} = participant;
		const parsed = metadata ? parseParticipantMetadataWithRaw(metadata) : null;
		if (!parsed) {
			Logger.warn(
				{participantIdentity: identity, roomName, hasMetadata: Boolean(metadata)},
				`${engineName(rules)} participant_joined without usable metadata - disconnecting participant`,
			);
			await this.removeJoinedParticipant(
				rules,
				await rules.locateParticipant({roomName, identity, metadata}),
				'unidentified',
			);
			return;
		}
		const {context, raw} = parsed;
		const outcome = await this.confirmWithRetry(context, raw.token_nonce);
		const logContext = {
			type: context.type,
			guildId: context.type === 'guild' ? context.guildId.toString() : undefined,
			channelId: context.channelId.toString(),
			connectionId: context.connectionId,
			participantIdentity: identity,
			roomName,
		};
		if (outcome.status === 'confirmed') {
			rules.onConfirmed?.(context, raw);
			return;
		}
		if (outcome.status === 'unavailable') {
			voiceParticipantConfirmUnavailableTotal.inc(voiceParticipantMetricLabels(rules.backend, ''));
			Logger.warn(
				{...logContext, error: outcome.error},
				`${engineName(rules)} participant_joined confirm unavailable - leaving participant for the sweep`,
			);
			return;
		}
		const located = await rules.locateParticipant({roomName, identity, metadata});
		if (context.type === 'dm' && participant.permission && outcome.error !== PENDING_EXPIRED) {
			void this.holdDmJoin(rules, context, raw.token_nonce, located, participant.permission, logContext);
			return;
		}
		await this.closeRefusedJoin(rules, located, outcome.error, logContext);
	}

	private async closeRefusedJoin(
		rules: VoiceParticipantEventRules,
		located: Array<LiveKitParticipantRef>,
		error: string | undefined,
		logContext: Record<string, unknown>,
	): Promise<void> {
		if (error === PENDING_EXPIRED) {
			Logger.warn(
				logContext,
				`${engineName(rules)} participant_joined after its pending join lapsed - closing it as a session expiry`,
			);
			await this.removeJoinedParticipant(rules, located, 'expired');
			return;
		}
		Logger.warn({...logContext, error}, `${engineName(rules)} participant_joined rejected - disconnecting participant`);
		await this.removeJoinedParticipant(rules, located, 'rejected');
	}

	async handleParticipantLeft(participant: VoiceParticipantEvent, rules: VoiceParticipantEventRules): Promise<void> {
		if (!participant.metadata) {
			Logger.debug('Participant left without metadata, skipping');
			return;
		}
		const parsed = parseParticipantMetadataWithRaw(participant.metadata);
		if (!parsed) {
			Logger.warn({metadata: participant.metadata}, 'Failed to parse participant metadata');
			return;
		}
		const {context, raw} = parsed;
		const source = rules.resolveSource(raw);
		Logger.debug(
			{
				type: context.type,
				participantIdentity: participant.identity,
				roomName: participant.room,
				channelId: context.channelId.toString(),
				guildId: context.type === 'guild' ? context.guildId.toString() : undefined,
				userId: context.userId.toString(),
				connectionId: context.connectionId,
			},
			`Processing ${engineName(rules)} ${participant.event} event`,
		);
		try {
			const guildIdForPin = context.type === 'guild' ? context.guildId : undefined;
			if (!source || !(await rules.isFromPinnedServer(guildIdForPin, context.channelId, source))) {
				return;
			}
			const presenceStatus = await this.isParticipantStillInRoom(rules, {
				participantIdentity: participant.identity,
				context,
				source,
			});
			if (presenceStatus === 'present') {
				Logger.warn(
					{
						type: context.type,
						participantIdentity: participant.identity,
						channelId: context.channelId.toString(),
						guildId: context.type === 'guild' ? context.guildId.toString() : undefined,
						connectionId: context.connectionId,
					},
					'Ignoring stale participant_left event because participant is still present in room',
				);
				return;
			}
			if (presenceStatus === 'unknown') {
				Logger.warn(
					{
						type: context.type,
						participantIdentity: participant.identity,
						channelId: context.channelId.toString(),
						guildId: context.type === 'guild' ? context.guildId.toString() : undefined,
						connectionId: context.connectionId,
					},
					'Skipping participant_left disconnect because participant presence is uncertain',
				);
				return;
			}
			const guildId = context.type === 'guild' ? context.guildId : undefined;
			Logger.info(
				{
					type: context.type,
					guildId: guildId?.toString(),
					userId: context.userId.toString(),
					channelId: context.channelId.toString(),
					connectionId: context.connectionId,
				},
				`${engineName(rules)} participant_left - disconnecting voice user`,
			);
			const result = await this.gatewayService.disconnectVoiceUserIfInChannel({
				guildId,
				channelId: context.channelId,
				userId: context.userId,
				connectionId: context.connectionId,
				tokenNonce: raw.token_nonce,
			});
			Logger.debug(
				{
					type: context.type,
					guildId: guildId?.toString(),
					userId: context.userId.toString(),
					channelId: context.channelId.toString(),
					connectionId: context.connectionId,
					result,
				},
				`${engineName(rules)} participant_left voice disconnect result`,
			);
		} catch (error) {
			Logger.error({error, type: context.type}, 'Error processing participant_left');
		}
	}

	private async holdDmJoin(
		rules: VoiceParticipantEventRules,
		context: ParticipantContext,
		tokenNonce: string,
		located: Array<LiveKitParticipantRef>,
		permission: Partial<ParticipantPermission>,
		logContext: Record<string, unknown>,
	): Promise<void> {
		const setPermission = async (next: Partial<ParticipantPermission>) => {
			for (const ref of located) {
				await rules.setParticipantPermission({...ref, permission: next});
			}
		};
		try {
			await setPermission({...permission, canSubscribe: false});
			let error: string | undefined;
			for (const delayMs of DM_CONFIRM_RECHECK_DELAYS_MS) {
				await sleep(delayMs);
				const outcome = await this.confirmWithRetry(context, tokenNonce);
				if (outcome.status !== 'rejected') {
					await setPermission(permission);
					return;
				}
				error = outcome.error;
				if (error === PENDING_EXPIRED) {
					break;
				}
			}
			await this.closeRefusedJoin(rules, located, error, logContext);
		} catch (error) {
			Logger.error({...logContext, error}, `Failed to recheck ${engineName(rules)} call participant`);
		}
	}

	private async confirmWithRetry(context: ParticipantContext, tokenNonce: string): Promise<ConfirmOutcome> {
		let lastError: unknown = null;
		for (let attempt = 0; attempt < CONFIRM_ATTEMPTS; attempt += 1) {
			try {
				const result = await this.gatewayService.confirmVoiceConnection({
					guildId: context.type === 'guild' ? context.guildId : undefined,
					channelId: context.channelId,
					connectionId: context.connectionId,
					tokenNonce,
				});
				return result.success ? {status: 'confirmed'} : {status: 'rejected', error: result.error};
			} catch (error) {
				lastError = error;
			}
		}
		return {status: 'unavailable', error: lastError};
	}

	private async removeJoinedParticipant(
		rules: VoiceParticipantEventRules,
		located: Array<LiveKitParticipantRef>,
		reason: 'unidentified' | 'rejected' | 'expired',
	): Promise<void> {
		if (located.length === 0) {
			return;
		}
		voiceParticipantsDisconnectedTotal.inc(voiceParticipantMetricLabels(rules.backend, `reason="${reason}"`));
		const cause: VoiceParticipantRemovalCause = reason === 'expired' ? 'session_expired' : 'removed';
		for (const ref of located) {
			await rules.removeParticipant(ref, cause);
		}
	}

	private async isParticipantStillInRoom(
		rules: VoiceParticipantEventRules,
		params: {
			participantIdentity: string;
			context: VoiceWebhookParticipantContext;
			source: VoiceParticipantSource;
		},
	): Promise<'present' | 'absent' | 'unknown'> {
		const {participantIdentity, context} = params;
		const guildId = context.type === 'guild' ? context.guildId : undefined;
		const {regionId, serverId} = params.source;
		const result = await rules.listParticipants({
			guildId,
			channelId: context.channelId,
			regionId,
			serverId,
		});
		if (result.status === 'error') {
			Logger.warn(
				{errorCode: result.errorCode, retryable: result.retryable, participantIdentity},
				`Cannot determine participant presence due to ${engineName(rules)} lookup failure`,
			);
			return 'unknown';
		}
		return result.participants.some((p) => p.identity === participantIdentity) ? 'present' : 'absent';
	}
}
