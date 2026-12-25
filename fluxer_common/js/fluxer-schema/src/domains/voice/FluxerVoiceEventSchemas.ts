// SPDX-License-Identifier: AGPL-3.0-or-later

import {z} from 'zod';

const FluxerVoiceEventReason = z.enum([
	'client_left',
	'media_lost',
	'removed',
	'timeout',
	'media_unreachable',
	'server_shutdown',
]);

const FluxerVoiceEventServer = z.object({
	region_id: z.string().min(1).max(64),
	server_id: z.string().min(1).max(64),
});

const FluxerVoiceEventParticipant = z.object({
	identity: z.string().min(1).max(256),
	metadata: z.string().max(4096),
	joined_at_ms: z.number().int().nonnegative(),
});

const eventFields = {
	v: z.literal(1),
	id: z.string().min(1).max(128),
	boot_id: z.string().regex(/^[0-9a-f]{1,64}$/),
	server: FluxerVoiceEventServer,
	at_ms: z.number().int().nonnegative(),
	room: z.string().min(1).max(128),
	reason: FluxerVoiceEventReason.optional(),
	topology_epoch: z.number().int().min(0).optional(),
	owner_epoch: z.number().int().min(0).optional(),
};

export const FluxerVoiceEventBody = z.discriminatedUnion('event', [
	z.object({...eventFields, event: z.literal('participant_joined'), participant: FluxerVoiceEventParticipant}),
	z.object({...eventFields, event: z.literal('participant_left'), participant: FluxerVoiceEventParticipant}),
	z.object({...eventFields, event: z.literal('room_finished'), participant: FluxerVoiceEventParticipant.optional()}),
]);

export type FluxerVoiceEventBody = z.infer<typeof FluxerVoiceEventBody>;
