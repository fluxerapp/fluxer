// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	RTC_REGION_ID_MAX_LENGTH,
	RTC_REGION_ID_MIN_LENGTH,
	VOICE_P2P_MAX_PARTICIPANTS,
} from '@fluxer/constants/src/LimitConstants';
import {FORUM_UNREAD_COUNT_CAP, FORUM_UNREADS_MAX_THREADS} from '@fluxer/constants/src/ThreadConstants';
import {AccountTierSchema} from '@fluxer/schema/src/domains/account/AccountTierSchemas';
import {FluxerVoiceClientOsSchema} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';
import {GatewayRolloutWire} from '@fluxer/schema/src/domains/admin/GatewayRolloutSchemas';
import {LegacyPushServiceDeliveryWire} from '@fluxer/schema/src/domains/admin/PushRelaySchemas';
import {StageChannelsConfigResponse} from '@fluxer/schema/src/domains/admin/StageChannelsSchemas';
import {WebAuthnCredentialResponse} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {ChannelResponse, RtcRegionResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';
import {
	ThreadMemberRpcResponse,
	ThreadParentSettingsRpcResponse,
} from '@fluxer/schema/src/domains/channel/ThreadSchemas';
import {FavoritesStateResponse} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import {VoiceStateResponse} from '@fluxer/schema/src/domains/gateway/GatewaySchemas';
import {GuildEmojiResponse, GuildStickerResponse} from '@fluxer/schema/src/domains/guild/GuildEmojiSchemas';
import {GuildMemberResponse} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';
import {GuildResponse} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';
import {GuildRoleResponse} from '@fluxer/schema/src/domains/guild/GuildRoleSchemas';
import {SoundboardSoundResponse} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';
import {FavoriteMemeResponse} from '@fluxer/schema/src/domains/meme/MemeSchemas';
import {StageInstanceResponse} from '@fluxer/schema/src/domains/stage/StageInstanceSchemas';
import {CustomStatusPayload} from '@fluxer/schema/src/domains/user/UserRequestSchemas';
import {
	CustomStatusResponse,
	RelationshipResponse,
	UserGuildSettingsResponse,
	UserPrivateResponse,
	UserSettingsResponse,
} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {
	createStringType,
	SnowflakeStringType,
	SnowflakeType,
	UnsignedInt64StringType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const RPC_USER_BATCH_MAX = 1000;
const VOICE_ROOM_COUNT_MAX = 65535;

export const RpcGuildCollectionType = z.enum([
	'guild',
	'roles',
	'channels',
	'emojis',
	'stickers',
	'soundboard_sounds',
	'members',
	'voice_states',
	'stage_instances',
]);

export type RpcGuildCollectionType = z.infer<typeof RpcGuildCollectionType>;

const ReadStateResponse = z.object({
	id: SnowflakeStringType.describe('The channel ID for this read state'),
	mention_count: z.number().describe('Number of unread mentions in the channel'),
	last_message_id: SnowflakeStringType.nullish().describe('ID of the last read message'),
	last_pin_timestamp: z.string().nullish().describe('Timestamp of the last pinned message'),
	version: UnsignedInt64StringType.optional().describe('Read-state version for ordering updates as a decimal uint64'),
	flags: z.number().int().min(0).optional().describe('Server-stamped read state flags'),
});

const RPC_THREAD_MEMBERS_PAGE_MAX = 1000;
const RPC_THREAD_MEMBERS_THREADS_MAX = 100;

const RPC_STAGE_TOKEN_BATCH_MAX = 1000;
const RPC_STAGE_BULK_MAX = 10000;
const RPC_STAGE_CHECK_MAX = 500;

const StageTokenRequestItem = z.object({
	user_id: SnowflakeType.describe('ID of the listener joining the stage'),
	connection_id: createStringType(1, 128).describe('Connection ID the gateway assigned to the listener'),
	session_id: createStringType(1, 128).describe('Gateway session ID of the listener'),
	region: createStringType(RTC_REGION_ID_MIN_LENGTH, RTC_REGION_ID_MAX_LENGTH)
		.nullish()
		.describe('Voice region the listener prefers'),
	shard: z
		.string()
		.regex(/^\d{1,6}$/u)
		.nullish()
		.describe('Shard the listener had before it left, as a decimal string, tried first while it has room'),
	latitude: createStringType(1, 32).optional().describe('Client latitude for region selection'),
	longitude: createStringType(1, 32).optional().describe('Client longitude for region selection'),
	country_code: z
		.string()
		.regex(/^[A-Z]{2}$/u)
		.optional()
		.describe('ISO 3166-1 alpha-2 country code of the session, omitted when unknown'),
	nonce: createStringType(1, 64).describe('Token nonce for webhook confirmation'),
	deaf: z.boolean().describe('Whether the listener is server deafened'),
	fluxer_voice_capable: z
		.boolean()
		.optional()
		.describe("Whether the listener's session can join rooms on Fluxer's new voice system"),
	voice_client_os: FluxerVoiceClientOsSchema.optional().describe(
		'Operating system the session reported in IDENTIFY, normalised by the gateway',
	),
	held_region_id: createStringType(1, 64)
		.nullish()
		.describe('Voice region of the stage tree node the listener connection is attached to, sent when it is re-tokened'),
	held_server_id: createStringType(1, 128)
		.nullish()
		.describe('Stage tree node the listener connection is attached to, sent when it is re-tokened'),
});

const StageTokenResult = z.union([
	z.object({
		connection_id: z.string().describe('Connection ID of the listener'),
		token: z.string().describe('Voice server token'),
		endpoint: z.string().describe('Voice server endpoint URL'),
		room: z.string().describe('LiveKit room the listener joins'),
		shard: z.string().regex(/^\d+$/u).describe('Shard of the room as a decimal string, 0 for the origin room'),
		region_id: createStringType(1, 64).optional().describe('Voice region of the room'),
		server_id: createStringType(1, 128).optional().describe('Voice server of the room'),
	}),
	z.object({
		connection_id: z.string().describe('Connection ID of the listener'),
		fluxer_voice: z.literal(true).describe("Marks a listener grant on Fluxer's new voice system"),
		token: z.string().describe('Voice server token with subscribe-only grants and the audience stage role'),
		endpoint: z.string().describe('Voice server endpoint URL'),
		token_nonce: z.string().describe('Token nonce for event confirmation'),
		region_id: createStringType(1, 64).describe('Voice region of the stage tree node the listener joins'),
		server_id: createStringType(1, 128).describe('Stage tree node the listener joins'),
		native_desktop: z
			.literal(true)
			.optional()
			.describe('Marks a listener in the native desktop cohort for its operating system'),
		media_transport: z
			.object({
				v: z.literal(1),
				hostname: z.string(),
				quic_port: z.number().int(),
				quic_tls_authentication: z.union([
					z.object({mode: z.literal('web_pki')}),
					z.object({mode: z.literal('certificate_hash'), leaf_certificate_sha256s: z.array(z.string())}),
				]),
			})
			.optional()
			.describe('QUIC media transport of the node, when it advertises one'),
	}),
	z.object({
		connection_id: z.string().describe('Connection ID of the listener'),
		error: z
			.enum([
				'stage_full',
				'no_server',
				'token_failed',
				'not_stage',
				'unclaimed',
				'verification_required',
				'age_restricted',
				'engine_unavailable',
				'engine_unsupported',
			])
			.describe('Why no token was issued'),
	}),
]);

const PersistedVoiceState = VoiceStateResponse.extend({
	minor: z
		.boolean()
		.optional()
		.describe('Whether the gateway knew the user to be under 18 when it wrote this voice state'),
	region_id: z
		.string()
		.max(64)
		.nullable()
		.optional()
		.describe('Voice region the connection was placed in, read back when a restarted gateway restores it'),
	server_id: z
		.string()
		.max(128)
		.nullable()
		.optional()
		.describe('Voice server that hosts the connection, read back when a restarted gateway restores it'),
});

export type PersistedVoiceState = z.infer<typeof PersistedVoiceState>;

const PersistSeq = z
	.number()
	.int()
	.nonnegative()
	.optional()
	.describe('Write order of this connection snapshot within its epoch, so an older write never replaces a newer one');

const PersistEpoch = z
	.number()
	.int()
	.nonnegative()
	.optional()
	.describe('Guild ownership epoch the write was made under, compared before seq; 0 when the gateway has none');

const ThreadGateRpcResponse = z.object({
	active: z.boolean().describe('Whether the channel threads experiment is active for the guild'),
	config_version: z.number().int().min(0).describe('Channel threads config version this decision was made on'),
});

export const RpcRequest = z.discriminatedUnion('type', [
	z.object({
		type: z.literal('session').describe('Request type for session initialization'),
		token: createStringType().describe('Authentication token for the session'),
		version: z.literal(1).describe('RPC protocol version'),
		ip: createStringType(1, 45).optional().describe('Client IP address'),
		latitude: createStringType(1, 32).optional().describe('Client latitude for region selection'),
		longitude: createStringType(1, 32).optional().describe('Client longitude for region selection'),
		thread_channels_capable: z.boolean().optional().describe('Whether the session can handle thread channels'),
		guild_visits_capable: z.boolean().optional().describe('Whether the session can visit guilds without joining'),
		favorites_capable: z.boolean().optional().describe('Whether the session reads Favorites'),
	}),
	z.object({
		type: z.literal('guild_collection').describe('Request type for fetching a single guild collection chunk'),
		guild_id: SnowflakeType.describe('ID of the guild to fetch'),
		collection: RpcGuildCollectionType.describe('Guild collection to fetch'),
		limit: z.number().int().min(1).max(1000).optional().describe('Maximum number of items to return'),
		after_user_id: SnowflakeType.optional().describe('Cursor for member collection pagination'),
	}),
	z.object({
		type: z.literal('guild_member').describe('Request type for fetching one guild member'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		user_id: SnowflakeType.describe('ID of the user'),
	}),
	z.object({
		type: z.literal('voice_state_upsert').describe('Request type for persisting a guild voice state snapshot'),
		guild_id: SnowflakeType.describe('ID of the guild for this voice state'),
		voice_state: PersistedVoiceState.describe('Voice state payload to persist'),
		epoch: PersistEpoch,
		seq: PersistSeq,
	}),
	z.object({
		type: z.literal('voice_state_remove').describe('Request type for deleting a guild voice state snapshot'),
		guild_id: SnowflakeType.describe('ID of the guild for this voice state'),
		connection_id: createStringType(1, 255).describe('Connection ID to remove from the snapshot'),
		epoch: PersistEpoch,
		seq: PersistSeq,
	}),
	z.object({
		type: z
			.literal('voice_participants_present')
			.describe('Request type for checking whether voice servers still host guild voice connections'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		connections: z
			.array(
				z.object({
					channel_id: SnowflakeType.describe('ID of the voice channel'),
					user_id: SnowflakeType.describe('ID of the user'),
					connection_id: createStringType(1, 255).describe('Connection ID to look up'),
				}),
			)
			.min(1)
			.max(64)
			.describe('Connections to look up'),
	}),
	z.object({
		type: z.literal('get_user_guild_settings').describe('Request type for fetching user guild settings'),
		user_ids: z.array(SnowflakeType).max(RPC_USER_BATCH_MAX).describe('IDs of users to fetch settings for'),
		guild_id: SnowflakeType.describe('ID of the guild'),
	}),
	z.object({
		type: z.literal('get_push_subscriptions').describe('Request type for fetching push notification subscriptions'),
		user_ids: z.array(SnowflakeType).describe('IDs of users to fetch subscriptions for'),
		age_restricted: z
			.boolean()
			.optional()
			.describe('Leave out iOS app subscriptions of users who have not allowed 18+ content on iOS'),
	}),
	z.object({
		type: z.literal('get_badge_counts').describe('Request type for fetching notification badge counts'),
		user_ids: z.array(SnowflakeType).describe('IDs of users to fetch badge counts for'),
	}),
	z.object({
		type: z.literal('delete_push_subscriptions').describe('Request type for deleting push notification subscriptions'),
		subscriptions: z
			.array(
				z.object({
					user_id: SnowflakeType.describe('ID of the user'),
					subscription_id: createStringType().describe('ID of the subscription to delete'),
				}),
			)
			.describe('List of subscriptions to delete'),
	}),
	z.object({
		type: z.literal('get_user_blocked_ids').describe('Request type for fetching blocked user IDs'),
		user_ids: z.array(SnowflakeType).max(RPC_USER_BATCH_MAX).describe('IDs of users to fetch blocked lists for'),
	}),
	z.object({
		type: z
			.literal('get_users_adult_content_allowed')
			.describe('Request type for checking which users may see 18+ content'),
		user_ids: z.array(SnowflakeType).max(RPC_USER_BATCH_MAX).describe('IDs of users to check'),
	}),
	z.object({
		type: z.literal('voice_get_token').describe('Request type for getting voice connection token'),
		guild_id: SnowflakeType.optional().describe('ID of the guild for the voice channel'),
		channel_id: SnowflakeType.describe('ID of the voice channel'),
		user_id: SnowflakeType.describe('ID of the user joining voice'),
		connection_id: createStringType().optional().describe('Existing connection ID for reconnection'),
		rtc_region: createStringType(RTC_REGION_ID_MIN_LENGTH, RTC_REGION_ID_MAX_LENGTH)
			.optional()
			.describe(
				`Preferred voice region for the connection (${RTC_REGION_ID_MIN_LENGTH}-${RTC_REGION_ID_MAX_LENGTH} characters)`,
			),
		latitude: createStringType(1, 32).optional().describe('Client latitude for region selection'),
		longitude: createStringType(1, 32).optional().describe('Client longitude for region selection'),
		can_speak: z.boolean().optional().describe('Whether the user can speak in the channel'),
		can_stream: z.boolean().optional().describe('Whether the user can stream in the channel'),
		can_video: z.boolean().optional().describe('Whether the user can use video in the channel'),
		token_nonce: createStringType(1, 64).optional().describe('Token nonce for replay prevention'),
		p2p: z.boolean().optional().describe('Whether the gateway asks for a peer-to-peer grant for this connection'),
		p2p_initiator: z.boolean().optional().describe('Whether this connection would start the peer-to-peer call'),
		p2p_consent: z
			.boolean()
			.optional()
			.describe(
				'Whether this connection agreed to peer-to-peer for this join, sent on Fluxer voice server token requests of direct message, group direct message and peer-to-peer pinned guild channel calls',
			),
		p2p_participant_count: z
			.number()
			.int()
			.min(1)
			.max(VOICE_P2P_MAX_PARTICIPANTS)
			.optional()
			.describe('Peer-to-peer participants in the channel or call once this connection joins'),
		country_code: z
			.string()
			.regex(/^[A-Z]{2}$/u)
			.optional()
			.describe('ISO 3166-1 alpha-2 country code of the session, omitted when unknown'),
		fluxer_voice_capable: z
			.boolean()
			.optional()
			.describe("Whether the session can join rooms on Fluxer's new voice system"),
		voice_room_engine: z
			.enum(['empty', 'fluxer_voice', 'other'])
			.optional()
			.describe('Voice engine of the room the connection joins, from its active and pending voice states'),
		voice_room_users: z
			.number()
			.int()
			.min(0)
			.max(VOICE_ROOM_COUNT_MAX)
			.optional()
			.describe('Distinct users in the room before this connection joins'),
		voice_room_connections: z
			.number()
			.int()
			.min(0)
			.max(VOICE_ROOM_COUNT_MAX)
			.optional()
			.describe('Connections in the room before this connection joins'),
		voice_joiner_user_present: z
			.boolean()
			.optional()
			.describe('Whether the joining user already has a connection in the room'),
		voice_client_os: FluxerVoiceClientOsSchema.optional().describe(
			'Operating system the session reported in IDENTIFY, normalised by the gateway',
		),
		stage_role: z
			.literal('speaker')
			.optional()
			.describe('Set for a speaker joining a stage channel. Listeners use voice_get_tokens'),
	}),
	z.object({
		type: z.literal('voice_get_stream_token').describe('Request type for a Go Live stream connection token'),
		stream_key: createStringType(1, 256).describe('Stream key of the Go Live stream'),
		rtc_server_id: SnowflakeType.describe('rtc_server_id of the stream, one more than its media session id'),
		guild_id: SnowflakeType.optional().describe('ID of the guild for a guild stream'),
		channel_id: SnowflakeType.describe('ID of the voice channel or call the stream is in'),
		user_id: SnowflakeType.describe('ID of the user connecting to the stream'),
		connection_id: createStringType(1, 128).describe('Voice connection of the user in the channel'),
		role: z.enum(['publisher', 'viewer']).describe('Whether the user sends the stream or watches it'),
		region_id: createStringType(0, 64).describe('Voice region of the stream'),
		server_id: createStringType(1, 128).optional().describe('Voice server that hosts the stream'),
		authorized_us: z
			.number()
			.int()
			.nonnegative()
			.optional()
			.describe('Unix time in microseconds at which the gateway authorized this stream connection'),
	}),
	z.object({
		type: z
			.literal('voice_close_stream')
			.describe('Request type for closing one stream connection of a Go Live stream'),
		stream_key: createStringType(1, 256).describe('Stream key of the Go Live stream'),
		rtc_server_id: SnowflakeType.describe('rtc_server_id of the stream, one more than its media session id'),
		guild_id: SnowflakeType.optional().describe('ID of the guild for a guild stream'),
		channel_id: SnowflakeType.describe('ID of the voice channel or call the stream is in'),
		user_id: SnowflakeType.describe('ID of the user whose stream connection closes'),
		connection_id: createStringType(1, 128).describe('Voice connection of the user in the channel'),
		region_id: createStringType(0, 64).describe('Voice region of the stream'),
		server_id: createStringType(1, 128)
			.optional()
			.describe('Voice server of the stream owner, absent while the owner has none'),
		decided_us: z
			.number()
			.int()
			.nonnegative()
			.optional()
			.describe('Unix time in microseconds at which the gateway decided to close the stream connection'),
	}),
	z.object({
		type: z.literal('voice_get_tokens').describe('Request type for a batch of stage listener tokens'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the stage channel'),
		requests: z.array(StageTokenRequestItem).min(1).max(RPC_STAGE_TOKEN_BATCH_MAX).describe('Listener joins'),
		voice_room_engine: z
			.enum(['empty', 'fluxer_voice', 'other'])
			.optional()
			.describe('Voice engine of the stage from its speakers, sent by gateways that report fluxer_voice facts'),
	}),
	z.object({
		type: z.literal('voice_state_bulk').describe('Request type for persisting stage listener voice states in bulk'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		upserts: z.array(VoiceStateResponse).max(RPC_STAGE_BULK_MAX).describe('Voice states to write'),
		removes: z
			.array(
				z.object({
					user_id: SnowflakeType.describe('ID of the user'),
					connection_id: createStringType(1, 128).describe('Connection ID to remove'),
				}),
			)
			.max(RPC_STAGE_BULK_MAX)
			.describe('Voice states to remove'),
	}),
	z.object({
		type: z.literal('stage_instance_auto_close').describe('Request type for ending a stage that has had no speakers'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the stage channel'),
		instance_id: SnowflakeType.describe('ID of the stage instance the gateway saw idle'),
	}),
	z.object({
		type: z.literal('stage_instance_check').describe('Request type for checking which live stages the API still holds'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		instances: z
			.array(
				z.object({
					channel_id: SnowflakeType.describe('ID of the stage channel'),
					instance_id: SnowflakeType.describe('ID of the stage instance the gateway holds'),
				}),
			)
			.max(RPC_STAGE_CHECK_MAX)
			.describe('Stage instances the gateway holds'),
	}),
	z.object({
		type: z.literal('stage_rooms_close').describe('Request type for closing the voice rooms of an ended stage'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the stage channel'),
		since: z
			.number()
			.int()
			.nonnegative()
			.optional()
			.describe('Unix time in milliseconds. The rooms stay open when a room place was given at or after it'),
	}),
	z.object({
		type: z
			.literal('stage_listeners_remove')
			.describe('Request type for disconnecting stage listeners and freeing their room places'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the stage channel'),
		listeners: z
			.array(
				z.object({
					user_id: SnowflakeType.describe('ID of the listener'),
					connection_id: createStringType(1, 128).describe('Connection ID of the listener'),
					room: createStringType(1, 256).nullish().describe('Room the listener was given, null before a grant'),
					region_id: createStringType(1, 64).nullish().describe('Voice region of the room'),
					server_id: createStringType(1, 128).nullish().describe('Voice server of the room'),
					token_nonce: createStringType(1, 64)
						.optional()
						.describe('Token nonce of the session to remove, so a later session of the same connection stays'),
				}),
			)
			.min(1)
			.max(RPC_STAGE_TOKEN_BATCH_MAX)
			.describe('Listeners to disconnect'),
		reason: z
			.enum(['moved'])
			.optional()
			.describe(
				"Why the gateway removes the listeners: moved when a moderator move took them to another channel, sent only for Fluxer's new voice system",
			),
	}),
	z.object({
		type: z.literal('get_stage_channels_config').describe('Request type for fetching stage channel settings'),
	}),
	z.object({
		type: z
			.literal('prune_missing_guild_member')
			.describe('Request type for removing a membership whose guild no longer exists'),
		guild_id: SnowflakeType.describe('ID of the guild the gateway could not find'),
		user_id: SnowflakeType.describe('ID of the user whose membership to remove'),
	}),
	z.object({
		type: z.literal('kick_temporary_member').describe('Request type for kicking temporary guild members'),
		user_id: SnowflakeType.describe('ID of the user to kick'),
		guild_ids: z.array(SnowflakeType).describe('IDs of guilds to kick the user from'),
	}),
	z.object({
		type: z
			.literal('voice_force_disconnect_participant')
			.describe('Request type for force disconnecting a voice participant'),
		guild_id: SnowflakeType.optional().describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the voice channel'),
		user_id: SnowflakeType.describe('ID of the user to disconnect'),
		connection_id: createStringType().describe('Connection ID of the user'),
		token_nonce: createStringType(1, 64)
			.optional()
			.describe("Token nonce of the connection's voice session, sent only for Fluxer's new voice system"),
		reason: z
			.enum(['session_expired', 'moved'])
			.optional()
			.describe(
				"Why the gateway removes the participant: session_expired when the gateway session that owned the connection closed and no new session rebound it within the grace window, moved when a moderator move reached its target channel, sent only for Fluxer's new voice system",
			),
	}),
	z.object({
		type: z
			.literal('voice_replace_result')
			.describe("Request type for the outcome of a gateway voice server replace on Fluxer's new voice system"),
		guild_id: SnowflakeType.optional().describe('ID of the guild, absent for a DM call'),
		channel_id: SnowflakeType.describe('ID of the voice channel'),
		user_id: SnowflakeType.describe('ID of the user whose connection was replaced'),
		connection_id: createStringType().describe('Connection ID that kept its voice state'),
		replace_epoch: z.number().int().min(1).describe('Replace epoch the API sent with the replace'),
		move_id: createStringType(1, 64).optional().describe('Move the replace belongs to'),
		outcome: z.enum(['replaced', 'replace_failed']).describe('Whether the gateway sent the new voice server'),
		region_id: createStringType().optional().describe('Region of the new voice server'),
		server_id: createStringType().optional().describe('ID of the new voice server'),
	}),
	z.object({
		type: z.literal('voice_update_participant').describe('Request type for updating voice participant state'),
		guild_id: SnowflakeType.optional().describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the voice channel'),
		user_id: SnowflakeType.describe('ID of the user to update'),
		mute: z.boolean().describe('Whether the user is muted'),
		deaf: z.boolean().describe('Whether the user is deafened'),
		can_speak: z.boolean().optional().describe('Whether the user can speak'),
		can_stream: z.boolean().optional().describe('Whether the user can stream'),
		can_video: z.boolean().optional().describe('Whether the user can use video'),
		hidden: z.boolean().optional().describe('Whether the participant is hidden from other participants'),
		can_publish_data: z.boolean().optional().describe('Whether the participant can send data messages'),
		stage_role: z.enum(['speaker', 'audience']).optional().describe('Stage role of the participant'),
	}),
	z.object({
		type: z
			.literal('voice_direct_consent_set')
			.describe('Request type for withdrawing or giving peer-to-peer consent of one connection mid-call'),
		guild_id: SnowflakeType.optional().describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the voice channel'),
		user_id: SnowflakeType.describe('ID of the user'),
		connection_id: createStringType(1, 32).describe('Connection ID of the user'),
		consent: z.boolean().describe('Whether the connection agrees to send media directly to the other people'),
		seq: z
			.number()
			.int()
			.min(1)
			.max(Number.MAX_SAFE_INTEGER)
			.optional()
			.describe('Client consent sequence; the voice server ignores a change older than the last one it applied'),
	}),
	z.object({
		type: z
			.literal('voice_update_participant_permissions')
			.describe('Request type for updating the voice permissions of one connection'),
		guild_id: SnowflakeType.optional().describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the voice channel'),
		user_id: SnowflakeType.describe('ID of the user to update'),
		connection_id: createStringType().describe('Connection ID of the user'),
		can_speak: z.boolean().describe('Whether the user can speak'),
		can_stream: z.boolean().describe('Whether the user can stream'),
		can_video: z.boolean().describe('Whether the user can use video'),
		deaf: z.boolean().describe('Whether the user is deafened'),
		hidden: z.boolean().optional().describe('Whether the connection is hidden from other participants'),
		can_publish_data: z.boolean().optional().describe('Whether the connection can send data messages'),
		stage_role: z.enum(['speaker', 'audience']).optional().describe('Stage role of the connection'),
		mute: z.boolean().optional().describe('Whether the user is server muted, kept as it is when omitted'),
		room: createStringType(1, 256).nullish().describe('Room of the connection, the channel room when omitted'),
		region_id: createStringType(1, 64).nullish().describe('Voice region of the room, the pinned one when omitted'),
		server_id: createStringType(1, 128).nullish().describe('Voice server of the room, the pinned one when omitted'),
	}),
	z.object({
		type: z.literal('call_ended').describe('Request type for notifying that a call has ended'),
		channel_id: SnowflakeType.describe('ID of the channel where the call ended'),
		message_id: SnowflakeType.describe('ID of the call start message'),
		participants: z.array(SnowflakeType).describe('IDs of users who participated in the call'),
		ended_timestamp: z.number().describe('Unix timestamp when the call ended'),
	}),
	z.object({
		type: z.literal('get_dm_channel').describe('Request type for fetching a DM channel'),
		channel_id: SnowflakeType.describe('ID of the DM channel'),
		user_id: SnowflakeType.describe('ID of the user requesting the channel'),
	}),
	z.object({
		type: z.literal('get_read_state').describe('Request type for fetching the read state of one channel'),
		user_id: SnowflakeType.describe('ID of the user who owns the read state'),
		channel_id: SnowflakeType.describe('ID of the channel'),
	}),
	z.object({
		type: z.literal('validate_custom_status').describe('Request type for validating a custom status'),
		user_id: SnowflakeType.describe('ID of the user'),
		custom_status: CustomStatusPayload.nullish().describe('Custom status data to validate'),
	}),
	z.object({
		type: z.literal('get_gateway_rollout_config').describe('Request type for fetching gateway rollout configuration'),
	}),
	z.object({
		type: z
			.literal('get_push_service_delivery_config')
			.describe('Request type for fetching push service delivery configuration'),
	}),
	z.object({
		type: z.literal('list_thread_members').describe('Request type for listing the members of a thread'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		thread_ids: z
			.array(SnowflakeType)
			.min(1)
			.max(RPC_THREAD_MEMBERS_THREADS_MAX)
			.describe('IDs of the threads, walked in order'),
		limit: z.number().int().min(1).max(RPC_THREAD_MEMBERS_PAGE_MAX).optional().describe('Maximum members to return'),
		after_user_id: SnowflakeType.optional().describe('Member cursor within the first thread'),
	}),
	z.object({
		type: z.literal('forum_unreads').describe('Request type for counting unread messages in forum posts'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		channel_id: SnowflakeType.describe('ID of the forum or media channel'),
		user_id: SnowflakeType.describe('ID of the requesting user'),
		threads: z
			.array(
				z.object({
					thread_id: SnowflakeType.describe('ID of the post'),
					ack_message_id: SnowflakeType.optional().describe('Last message the user has read in the post'),
				}),
			)
			.min(1)
			.max(FORUM_UNREADS_MAX_THREADS)
			.describe('Posts to count'),
	}),
	z.object({
		type: z.literal('guild_thread_flip_data').describe('Request type for re-evaluating the thread gate of a guild'),
		guild_id: SnowflakeType.describe('ID of the guild'),
		config_version: z.number().int().min(0).describe('Channel threads config version known to the gateway'),
		paged_members: z
			.boolean()
			.optional()
			.describe('Omit thread members so the gateway pages them through list_thread_members'),
	}),
]);

export type RpcRequest = z.infer<typeof RpcRequest>;

const GuildReadyResponse = z.object({
	id: SnowflakeStringType.describe('Guild ID for the gateway to hydrate from its in-memory guild state'),
});

export interface RpcTimingNode {
	duration_us: number;
	count?: number;
	min_us?: number;
	max_us?: number;
	steps?: Record<string, RpcTimingNode>;
}

export const RpcTimingNode: z.ZodType<RpcTimingNode> = z.lazy(() =>
	z.object({
		duration_us: z.number().int().min(0).describe('Elapsed time in microseconds'),
		count: z.number().int().min(1).optional().describe('Number of repeated operations aggregated into this node'),
		min_us: z.number().int().min(0).optional().describe('Shortest aggregated operation duration in microseconds'),
		max_us: z.number().int().min(0).optional().describe('Longest aggregated operation duration in microseconds'),
		steps: z.record(z.string(), RpcTimingNode).optional().describe('Nested timings keyed by measured step name'),
	}),
);

const RpcTimingRuntimeNode = z.object({
	operation: z.string().optional().describe('Logical operation or routing target that touched this runtime node'),
	pod_name: z.string().optional().describe('Kubernetes pod name for this runtime node'),
});

type RpcTimingRuntimeNode = z.infer<typeof RpcTimingRuntimeNode>;

interface RpcTimingTraceSpan {
	name: string;
	duration_us: number;
	remote?: RpcTimingRuntimeNode;
	children?: Array<RpcTimingTraceSpan>;
}

const RpcTimingTraceSpan: z.ZodType<RpcTimingTraceSpan> = z.lazy(() =>
	z.object({
		name: z.string().describe('Function or operation name measured by this span'),
		duration_us: z.number().int().min(0).describe('Elapsed time in microseconds'),
		remote: RpcTimingRuntimeNode.optional().describe('Remote runtime hit by this span, when applicable'),
		children: z.array(RpcTimingTraceSpan).optional().describe('Nested spans in call order'),
	}),
);

export const RpcSessionTimings = z.object({
	unit: z.literal('microseconds').describe('Timing unit for every duration in this object'),
	total_us: z.number().int().min(0).describe('Total session initialization duration in microseconds'),
	pod_name: z.string().optional().describe('Kubernetes pod name for the runtime that produced these timings'),
	nodes: z.array(RpcTimingRuntimeNode).optional().describe('Runtime nodes hit while producing these timings'),
	trace: z.array(RpcTimingTraceSpan).optional().describe('Ordered function trace for gateway-side timings'),
	steps: z
		.record(z.string(), RpcTimingNode)
		.optional()
		.describe('Session initialization timings keyed by measured step name'),
});

export type RpcSessionTimings = z.infer<typeof RpcSessionTimings>;

export const RpcResponseSessionData = z.object({
	_timings: RpcSessionTimings.optional().describe(
		'Structured server-side timings for this session initialization, sent to staff sessions only',
	),
	_timings_gw: RpcSessionTimings.optional().describe(
		'Structured gateway-side timings for this session initialization, sent to staff sessions only',
	),
	auth_session_id_hash: z.string().nullish().describe('Hash of the authentication session ID'),
	user: UserPrivateResponse.describe('Private user data for the authenticated user'),
	user_settings: UserSettingsResponse.nullish().describe('User settings configuration'),
	user_guild_settings: z.array(UserGuildSettingsResponse).describe('Per-guild settings for the user'),
	notes: z.record(SnowflakeStringType, z.string()).describe('User notes keyed by user ID'),
	read_states: z.array(ReadStateResponse).describe('Read state for each channel'),
	private_channels: z.array(ChannelResponse).describe('List of DM and group DM channels'),
	relationships: z.array(RelationshipResponse).describe('User relationships (friends, blocked, etc.)'),
	favorite_memes: z.array(FavoriteMemeResponse).optional().describe('List of user favorite memes'),
	favorites: FavoritesStateResponse.nullish().describe('Favorites state, sent to sessions that read Favorites'),
	guilds: z.array(GuildReadyResponse).describe('Guilds the user is a member of'),
	pinned_dms: z.array(SnowflakeStringType).describe('IDs of pinned DM channels'),
	country_code: z.string().describe('Two-letter country code from IP geolocation'),
	geoip_country_code: z
		.string()
		.nullable()
		.describe('Two-letter country code from IP geolocation, null when the lookup found none'),
	latitude: createStringType(1, 32).optional().describe('Latitude from IP geolocation'),
	longitude: createStringType(1, 32).optional().describe('Longitude from IP geolocation'),
	rtc_regions: z.array(RtcRegionResponse).describe('Available voice server regions'),
	webauthn_credentials: z
		.array(WebAuthnCredentialResponse)
		.describe('Registered WebAuthn credentials (passkeys) for the authenticated user'),
	version: z.number().int().describe('Session data version for cache invalidation'),
	visit_guild_ids: z
		.array(SnowflakeStringType)
		.optional()
		.describe('Guilds the user is visiting, only for sessions that can visit guilds'),
	operator_visit_guild_ids: z
		.array(SnowflakeStringType)
		.optional()
		.describe('Subset of visit_guild_ids opened by the instance operator entry, which ignore the guild visit setting'),
	adult_content_allowed: z.boolean().optional().describe('Whether the user may see adult channels while visiting'),
	account_tier: AccountTierSchema.optional().describe('Account tier of the user'),
	ip_key: z.string().nullish().describe('Address key of the identifying connection, used to evict visitors on IP bans'),
});

export type RpcResponseSessionData = z.infer<typeof RpcResponseSessionData>;

export const RpcResponseGuildCollectionData = z.object({
	collection: RpcGuildCollectionType.describe('Guild collection returned in this response'),
	guild: GuildResponse.nullish().describe('Guild information'),
	roles: z.array(GuildRoleResponse).nullish().describe('List of roles in the guild'),
	channels: z.array(ChannelResponse).nullish().describe('List of channels in the guild'),
	emojis: z.array(GuildEmojiResponse).nullish().describe('List of custom emojis in the guild'),
	stickers: z.array(GuildStickerResponse).nullish().describe('List of custom stickers in the guild'),
	soundboard_sounds: z
		.array(SoundboardSoundResponse)
		.nullish()
		.describe('List of soundboard sounds in the guild, with user_id as in soundboard gateway events'),
	members: z.array(GuildMemberResponse).nullish().describe('List of guild members in this chunk'),
	voice_states: z.array(PersistedVoiceState).nullish().describe('List of guild voice states in this chunk'),
	thread_gate: ThreadGateRpcResponse.optional().describe('Channel threads gate decision for the guild'),
	thread_tainted: z.boolean().optional().describe('Whether the guild has ever held thread data'),
	stage_instances: z
		.array(StageInstanceResponse)
		.optional()
		.describe('Live stage instances of the guild, sent with the stage_instances collection'),
	thread_only_channels: z
		.array(ChannelResponse)
		.optional()
		.describe('Forum and media channels of the guild, merged into channels when active'),
	has_more: z.boolean().describe('Whether more data is available for this collection'),
	next_after_user_id: SnowflakeStringType.nullish().describe('Cursor for the next member chunk'),
});

export type RpcResponseGuildCollectionData = z.infer<typeof RpcResponseGuildCollectionData>;

const RpcResponseValidateCustomStatus = z.object({
	custom_status: CustomStatusResponse.nullish().describe('Validated custom status or null if invalid'),
});

export const RpcResponse = z.discriminatedUnion('type', [
	z.object({
		type: z.literal('session').describe('Response type for session initialization'),
		data: RpcResponseSessionData.describe('Session initialization data'),
	}),
	z.object({
		type: z.literal('guild_collection').describe('Response type for guild collection chunks'),
		data: RpcResponseGuildCollectionData.describe('Guild collection chunk data'),
	}),
	z.object({
		type: z.literal('guild_member').describe('Response type for fetching one guild member'),
		data: z.object({
			member: GuildMemberResponse.nullable().describe('The guild member or null if the user is not a member'),
		}),
	}),
	z.object({
		type: z.literal('voice_state_upsert').describe('Response type for voice state persistence upsert'),
		data: z.object({success: z.boolean().describe('Whether the voice state was persisted')}),
	}),
	z.object({
		type: z.literal('voice_state_remove').describe('Response type for voice state persistence removal'),
		data: z.object({success: z.boolean().describe('Whether the voice state was removed')}),
	}),
	z.object({
		type: z.literal('voice_participants_present').describe('Response type for a voice connection presence lookup'),
		data: z.object({
			present: z
				.array(
					z.object({
						connection_id: z.string().describe('Connection ID that was looked up'),
						present: z
							.boolean()
							.nullable()
							.describe('Whether a voice server hosts the connection, or null when a server could not be queried'),
					}),
				)
				.describe('One answer per connection asked'),
		}),
	}),
	z.object({
		type: z.literal('get_user_guild_settings').describe('Response type for user guild settings'),
		data: z
			.object({
				user_guild_settings: z
					.array(UserGuildSettingsResponse.nullable())
					.describe('Guild settings for each requested user'),
			})
			.describe('User guild settings data'),
	}),
	z.object({
		type: z.literal('get_push_subscriptions').describe('Response type for push subscriptions'),
		data: z
			.record(
				SnowflakeStringType,
				z.array(
					z.object({
						subscription_id: z.string().describe('Unique identifier for the subscription'),
						endpoint: z.string().describe('Push notification endpoint URL'),
						p256dh_key: z.string().nullable().describe('P-256 Diffie-Hellman public key'),
						auth_key: z.string().nullable().describe('Authentication secret key'),
						platform: z.string().describe('Push provider platform for this subscription'),
						app_id: z.string().nullable().describe('Client app channel or bundle mapping identifier'),
						provider_environment: z.string().nullable().describe('Push provider environment'),
						thread_channels: z
							.literal(true)
							.optional()
							.describe('Present when the subscribing client can open thread channels from a push'),
					}),
				),
			)
			.describe('Push subscriptions keyed by user ID'),
	}),
	z.object({
		type: z.literal('delete_push_subscriptions').describe('Response type for push subscription deletion'),
		data: z.object({success: z.boolean().describe('Whether the deletion was successful')}).describe('Deletion result'),
	}),
	z.object({
		type: z.literal('get_user_blocked_ids').describe('Response type for blocked user IDs'),
		data: z.record(SnowflakeStringType, z.array(SnowflakeStringType)).describe('Blocked user IDs keyed by user ID'),
	}),
	z.object({
		type: z.literal('get_users_adult_content_allowed').describe('Response type for the 18+ content check'),
		data: z
			.object({user_ids: z.array(SnowflakeStringType).describe('IDs of the requested users who may see 18+ content')})
			.describe('Users who may see 18+ content'),
	}),
	z.object({
		type: z.literal('voice_get_token').describe('Response type for voice connection token'),
		data: z
			.union([
				z.object({
					fluxerVoice: z.literal(true).describe("Marks a grant on Fluxer's new voice system"),
					p2p: z.undefined().optional().describe("Absent on a grant on Fluxer's new voice system"),
					token: z.string().describe('Voice server authentication token'),
					endpoint: z.string().describe('Voice server endpoint URL'),
					connectionId: z.string().describe('Unique connection identifier'),
					tokenNonce: z.string().describe('Token nonce for webhook confirmation'),
					regionId: createStringType(1, 64).describe('Voice region selected for the connection'),
					serverId: createStringType(1, 128).optional().describe('Voice server selected for the connection'),
					nativeDesktop: z
						.literal(true)
						.optional()
						.describe('Marks a joiner in the native desktop cohort for its operating system'),
				}),
				z.object({
					fluxerVoice: z.literal(false).describe("Marks a declined grant on Fluxer's new voice system"),
					p2p: z.undefined().optional().describe("Absent on a declined grant on Fluxer's new voice system"),
					declineReason: z
						.enum([
							'engine_unsupported',
							'engine_unavailable',
							'channel_full',
							'not_configured',
							'p2p_native_required',
							'p2p_consent_required',
							'p2p_unavailable',
						])
						.describe(
							'Why the connection cannot join the room. p2p_native_required means the channel is pinned to peer-to-peer on the Fluxer voice server and the joiner is not on the desktop app. p2p_consent_required means the channel runs a peer-to-peer room on the Fluxer voice server and the joiner has not agreed to peer-to-peer. p2p_unavailable means the channel runs a peer-to-peer room on the Fluxer voice server while direct calls are switched off',
						),
				}),
				z.object({
					fluxerVoice: z.undefined().optional().describe('Absent on a LiveKit grant'),
					p2p: z.undefined().optional().describe('Absent on a LiveKit grant'),
					token: z.string().describe('Voice server authentication token'),
					endpoint: z.string().describe('Voice server endpoint URL'),
					connectionId: z.string().describe('Unique connection identifier'),
					tokenNonce: z.string().describe('Token nonce for webhook confirmation'),
					regionId: createStringType(1, 64).optional().describe('Voice region selected for the connection'),
					serverId: createStringType(1, 128).optional().describe('Voice server selected for the connection'),
					room: z.string().optional().describe('LiveKit room the connection joins'),
				}),
				z.object({
					p2p: z.literal(true).describe('Marks a peer-to-peer grant'),
					fluxerVoice: z.undefined().optional().describe('Absent on a peer-to-peer grant'),
					connectionId: z.string().describe('Unique connection identifier'),
					iceServers: z
						.array(z.object({urls: z.array(z.string()).describe('STUN URLs of the server')}))
						.describe('ICE servers the connection uses for its peer connections'),
					maxParticipants: z
						.number()
						.int()
						.min(1)
						.max(VOICE_P2P_MAX_PARTICIPANTS)
						.describe('Configured peer-to-peer participant cap the call enforces on this join'),
				}),
				z.object({
					p2p: z.literal(false).describe('Marks a declined peer-to-peer request'),
					fluxerVoice: z.undefined().optional().describe('Absent on a declined peer-to-peer request'),
					declineReason: z
						.literal('channel_full')
						.describe('The join would take the call past the configured peer-to-peer participant cap'),
				}),
			])
			.describe('Voice connection credentials'),
	}),
	z.object({
		type: z.literal('voice_get_stream_token').describe('Response type for a Go Live stream connection token'),
		data: z
			.object({
				token: z.string().describe('Stream connection token'),
				endpoint: z.string().describe('Voice server endpoint URL'),
			})
			.describe('Stream connection credentials'),
	}),
	z.object({
		type: z.literal('voice_close_stream').describe('Response type for closing a stream connection'),
		data: z
			.object({
				success: z.boolean().describe('Whether the close was sent'),
			})
			.describe('Close result'),
	}),
	z.object({
		type: z.literal('voice_get_tokens').describe('Response type for a batch of stage listener tokens'),
		data: z
			.object({results: z.array(StageTokenResult).describe('One result per requested listener')})
			.describe('Stage listener tokens'),
	}),
	z.object({
		type: z.literal('voice_state_bulk').describe('Response type for bulk stage voice state persistence'),
		data: z.object({ok: z.boolean().describe('Whether the voice states were written')}),
	}),
	z.object({
		type: z.literal('stage_instance_auto_close').describe('Response type for ending an idle stage'),
		data: z.object({deleted: z.boolean().describe('Whether the stage instance was deleted')}),
	}),
	z.object({
		type: z.literal('stage_instance_check').describe('Response type for checking live stages'),
		data: z.object({
			stale: z.array(SnowflakeStringType).describe('Stage channels whose instance no longer exists or has another ID'),
		}),
	}),
	z.object({
		type: z.literal('stage_rooms_close').describe('Response type for closing stage voice rooms'),
		data: z.object({ok: z.boolean().describe('Whether the rooms were closed')}),
	}),
	z.object({
		type: z.literal('stage_listeners_remove').describe('Response type for disconnecting stage listeners'),
		data: z.object({ok: z.boolean().describe('Whether the listeners were handled')}),
	}),
	z.object({
		type: z.literal('get_stage_channels_config').describe('Response type for stage channel settings'),
		data: z
			.object({config: StageChannelsConfigResponse.describe('Stage channel settings')})
			.describe('Stage channel settings result'),
	}),
	z.object({
		type: z
			.literal('prune_missing_guild_member')
			.describe('Response type for removing a membership of a missing guild'),
		data: z.object({
			pruned: z.boolean().describe('Whether the guild was confirmed missing and the membership was removed'),
		}),
	}),
	z.object({
		type: z.literal('kick_temporary_member').describe('Response type for temporary member kick'),
		data: z
			.object({
				success: z.boolean().describe('Whether the kick was successful'),
			})
			.describe('Kick result'),
	}),
	z.object({
		type: z.literal('get_badge_counts').describe('Response type for badge counts'),
		data: z
			.object({
				badge_counts: z.record(SnowflakeStringType, z.number().int().min(0)).describe('Badge counts keyed by user ID'),
			})
			.describe('Badge count data'),
	}),
	z.object({
		type: z.literal('voice_force_disconnect_participant').describe('Response type for force disconnect participant'),
		data: z
			.object({
				success: z.boolean().describe('Whether the disconnect was successful'),
			})
			.describe('Disconnect result'),
	}),
	z.object({
		type: z.literal('voice_replace_result').describe('Response type for a voice server replace outcome'),
		data: z
			.object({
				success: z.boolean().describe('Whether the outcome was recorded'),
			})
			.describe('Replace outcome result'),
	}),
	z.object({
		type: z.literal('voice_update_participant').describe('Response type for voice participant update'),
		data: z
			.object({
				success: z.boolean().describe('Whether the update was successful'),
			})
			.describe('Update result'),
	}),
	z.object({
		type: z.literal('voice_direct_consent_set').describe('Response type for a peer-to-peer consent change'),
		data: z
			.object({
				delivered: z.boolean().describe('Whether the voice server of the connection took the change'),
			})
			.describe('Consent change result'),
	}),
	z.object({
		type: z.literal('voice_update_participant_permissions').describe('Response type for voice permissions update'),
		data: z
			.object({
				success: z.boolean().describe('Whether the permissions update was successful'),
			})
			.describe('Permissions update result'),
	}),
	z.object({
		type: z.literal('call_ended').describe('Response type for call ended notification'),
		data: z
			.object({
				success: z.boolean().describe('Whether the notification was processed successfully'),
			})
			.describe('Call ended result'),
	}),
	z.object({
		type: z.literal('validate_custom_status').describe('Response type for custom status validation'),
		data: RpcResponseValidateCustomStatus.describe('Custom status validation result'),
	}),
	z.object({
		type: z.literal('get_dm_channel').describe('Response type for DM channel fetch'),
		data: z
			.object({
				channel: ChannelResponse.nullish().describe('The DM channel or null if not found'),
			})
			.describe('DM channel result'),
	}),
	z.object({
		type: z.literal('get_read_state').describe('Response type for a channel read state'),
		data: z
			.object({
				last_message_id: SnowflakeStringType.nullable().describe('ID of the last read message, or null if none'),
			})
			.describe('Channel read state result'),
	}),
	z.object({
		type: z.literal('get_gateway_rollout_config').describe('Response type for gateway rollout configuration'),
		data: z
			.object({
				config: GatewayRolloutWire.describe('Gateway rollout configuration'),
			})
			.describe('Gateway rollout config result'),
	}),
	z.object({
		type: z
			.literal('get_push_service_delivery_config')
			.describe('Response type for push service delivery configuration'),
		data: z
			.object({
				config: LegacyPushServiceDeliveryWire.describe('Push service delivery configuration'),
			})
			.describe('Push service delivery config result'),
	}),
	z.object({
		type: z.literal('list_thread_members').describe('Response type for a page of thread members'),
		data: z
			.object({
				members: z.array(ThreadMemberRpcResponse).describe('Thread members in this page'),
				has_more: z.boolean().describe('Whether more members are available'),
				next_thread_id: SnowflakeStringType.nullish().describe('Thread the next page starts in'),
				next_after_user_id: SnowflakeStringType.nullish().describe('Member cursor within that thread'),
			})
			.describe('Thread members result'),
	}),
	z.object({
		type: z.literal('forum_unreads').describe('Response type for forum post unread counts'),
		data: z
			.object({
				threads: z
					.array(
						z.object({
							thread_id: SnowflakeStringType.describe('ID of the post'),
							count: z
								.number()
								.int()
								.min(0)
								.max(FORUM_UNREAD_COUNT_CAP)
								.optional()
								.describe('Unread messages after the acknowledged message, capped'),
							missing: z.boolean().optional().describe('Whether the post has no acknowledged message'),
						}),
					)
					.describe('Unread counts of the posts that belong to the channel'),
			})
			.describe('Forum unreads result'),
	}),
	z.object({
		type: z.literal('guild_thread_flip_data').describe('Response type for a thread gate re-evaluation'),
		data: z
			.object({
				config_version: z.number().int().min(0).describe('Channel threads config version the api evaluated'),
				thread_gate: ThreadGateRpcResponse.describe('Channel threads gate decision for the guild'),
				thread_tainted: z.boolean().describe('Whether the guild has ever held thread data'),
				channels: z.array(ChannelResponse).describe('Guild channels, including forums when active'),
				roles: z.array(GuildRoleResponse).describe('Guild roles'),
				threads: z.array(ChannelResponse).optional().describe('Active threads when active'),
				thread_members: z.array(ThreadMemberRpcResponse).optional().describe('Active thread members when active'),
				thread_parent_settings: z
					.array(ThreadParentSettingsRpcResponse)
					.optional()
					.describe('Thread settings of parents when active'),
			})
			.describe('Thread gate re-evaluation result'),
	}),
]);

export type RpcResponse = z.infer<typeof RpcResponse>;
