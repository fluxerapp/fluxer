// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveDefaultAttachmentDecayConfig} from '@app/api/attachment/AttachmentDecayService';
import type {ChannelID, GuildID, MessageID, UserID} from '@app/api/BrandedTypes';
import {createUserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {requestSvcJson} from '@app/api/infrastructure/SvcErrorReply';
import {isApiProxiedAttachments} from '@app/api/instance/AttachmentAccessMode';
import {getInstanceProductName} from '@app/api/instance/ProductName';
import {Logger} from '@app/api/Logger';
import type {Channel} from '@app/api/models/Channel';
import type {Message} from '@app/api/models/Message';
import {isJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {MessageTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {ContentRefs} from '@fluxer/markdown_parser/ts/ContentRefs';
import type {MessageResponse} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {INatsConnectionManager} from '@pkgs/nats/src/INatsConnectionManager';
import {NatsConnectionManager} from '@pkgs/nats/src/NatsConnectionManager';

const MESSAGE_RESPONSE_SERVICE_SUBJECT = 'svc.messages';
const MESSAGE_RESPONSE_SERVICE_TIMEOUT_MS = 6000;
export const MESSAGE_BUILD_BATCH_MAX_BYTES = 262_144;
let messageResponseDataService: MessageResponseDataService | undefined;
let instanceLinkBases: Array<string> | undefined;

function endpointLinkBase(endpoint: string, path = ''): string | null {
	try {
		const url = new URL(endpoint);
		return `${url.host}${url.pathname.replace(/\/+$/, '')}${path}`;
	} catch {
		return null;
	}
}

export function getInstanceLinkBases(): Array<string> {
	instanceLinkBases ??= [
		...new Set(
			[
				endpointLinkBase(Config.endpoints.invite),
				endpointLinkBase(Config.endpoints.gift),
				endpointLinkBase(Config.endpoints.marketing, '/theme'),
				...Config.endpoints.webAppOrigins.flatMap((origin) => [
					endpointLinkBase(origin, '/invite'),
					endpointLinkBase(origin, '/gift'),
					endpointLinkBase(origin, '/theme'),
				]),
			].filter((base): base is string => base !== null),
		),
	];
	return instanceLinkBases;
}
let injectedMessageResponseDataService: MessageResponseDataService | undefined;

export interface MessageResponseAccessContext {
	sourceGuildId: GuildID | null;
	messageHistoryCutoff: string | null;
	canReadMessageHistory: boolean;
	includeHidden?: boolean;
	includeSaved?: boolean;
}

interface ExtractedMentions {
	users: Array<string>;
	roles: Array<string>;
	channels: Array<string>;
	everyone: boolean;
	here: boolean;
}

type MessageServiceResponse =
	| {
			FoundApi: MessageResponse;
	  }
	| {
			FoundApiMany: Array<MessageResponse>;
	  }
	| {
			FoundMentions: Array<ExtractedMentions>;
	  }
	| {
			FoundContentRefs: Array<ContentRefs>;
	  }
	| 'NotFound';

async function attachmentDecayEnabled(): Promise<boolean> {
	return (await resolveDefaultAttachmentDecayConfig()).enabled;
}

function isMessageResponse(value: unknown): value is MessageResponse {
	return isJsonRecord(value) && typeof value.id === 'string';
}

function isExtractedMentions(value: unknown): value is ExtractedMentions {
	if (!isJsonRecord(value)) return false;
	return (
		Array.isArray(value.users) &&
		value.users.every((entry) => typeof entry === 'string') &&
		Array.isArray(value.roles) &&
		value.roles.every((entry) => typeof entry === 'string') &&
		Array.isArray(value.channels) &&
		value.channels.every((entry) => typeof entry === 'string') &&
		typeof value.everyone === 'boolean' &&
		typeof value.here === 'boolean'
	);
}

const ANALYZE_CACHE_CAPACITY = 256;
const ANALYZE_CHUNK_MAX_CONTENTS = 500;
const ANALYZE_CHUNK_MAX_BYTES = 256 * 1024;

function chunkContents(contents: Array<string>): Array<Array<string>> {
	const chunks: Array<Array<string>> = [];
	let chunk: Array<string> = [];
	let bytes = 0;
	for (const content of contents) {
		const size = Buffer.byteLength(content);
		if (chunk.length > 0 && (chunk.length >= ANALYZE_CHUNK_MAX_CONTENTS || bytes + size > ANALYZE_CHUNK_MAX_BYTES)) {
			chunks.push(chunk);
			chunk = [];
			bytes = 0;
		}
		chunk.push(content);
		bytes += size;
	}
	if (chunk.length > 0) chunks.push(chunk);
	return chunks;
}

function isContentRefs(value: unknown): value is ContentRefs {
	if (!isJsonRecord(value)) return false;
	return (
		isExtractedMentions(value.mentions) &&
		Array.isArray(value.mention_tokens) &&
		Array.isArray(value.links) &&
		Array.isArray(value.custom_emoji) &&
		Array.isArray(value.standard_emoji) &&
		Array.isArray(value.timestamps)
	);
}

function isMessageServiceResponse(value: unknown): value is MessageServiceResponse {
	if (value === 'NotFound') return true;
	if (!isJsonRecord(value)) return false;
	if ('FoundApi' in value) {
		return isMessageResponse(value.FoundApi);
	}
	if ('FoundApiMany' in value) {
		return Array.isArray(value.FoundApiMany) && value.FoundApiMany.every(isMessageResponse);
	}
	if ('FoundMentions' in value) {
		return Array.isArray(value.FoundMentions) && value.FoundMentions.every(isExtractedMentions);
	}
	if ('FoundContentRefs' in value) {
		return Array.isArray(value.FoundContentRefs) && value.FoundContentRefs.every(isContentRefs);
	}
	return false;
}

export class MessageResponseDataService {
	private async accessEnvelope(access: MessageResponseAccessContext) {
		return {
			source_guild_id: access.sourceGuildId?.toString(),
			message_history_cutoff_ms: access.messageHistoryCutoff ? new Date(access.messageHistoryCutoff).getTime() : null,
			can_read_message_history: access.canReadMessageHistory,
			include_hidden: access.includeHidden ?? false,
			...(access.includeSaved === true ? {include_saved: true} : {}),
			media_endpoint: Config.endpoints.media,
			media_proxy_secret_key: Config.mediaProxy.secretKey,
			attachment_url_secret_base64: Config.mediaProxy.attachmentUrls.secretsBase64[0],
			attachment_decay: await attachmentDecayEnabled(),
			instance_name: getInstanceProductName(),
			...(isApiProxiedAttachments() && access.includeHidden !== true
				? {attachment_api_base: Config.endpoints.apiClient}
				: {}),
		};
	}
	private readonly analyzeCache = new Map<string, Promise<ContentRefs>>();

	constructor(private readonly connectionManager: INatsConnectionManager) {}

	async listMessages(params: {
		userId: UserID;
		channelId: ChannelID;
		limit: number;
		before?: MessageID;
		after?: MessageID;
		around?: MessageID;
		access: MessageResponseAccessContext;
		threadsMask?: boolean;
	}): Promise<Array<MessageResponse>> {
		const response = await this.request({
			...(params.threadsMask ? {threads_mask: true, exclude_types: [MessageTypes.THREAD_CREATED]} : {}),
			op: 'ListResponses',
			channel_id: params.channelId.toString(),
			viewer_user_id: params.userId.toString(),
			limit: params.limit,
			before_id: params.before?.toString(),
			after_id: params.after?.toString(),
			around_id: params.around?.toString(),
			...(await this.accessEnvelope(params.access)),
			include_reactions: true,
		});
		if (typeof response === 'object' && 'FoundApiMany' in response) {
			return response.FoundApiMany;
		}
		throw new Error(`[message-response-service] unexpected ListResponses response: ${JSON.stringify(response)}`);
	}

	async extractMentions(contents: Array<string>): Promise<Array<ExtractedMentions>> {
		if (contents.length === 0) return [];
		const response = await this.request({
			op: 'ExtractMentions',
			contents,
		});
		if (typeof response === 'object' && 'FoundMentions' in response) {
			return response.FoundMentions;
		}
		throw new Error(`[message-response-service] unexpected ExtractMentions response: ${JSON.stringify(response)}`);
	}

	async analyzeContents(
		contents: Array<string>,
		flags: number,
		options: {spans?: boolean} = {},
	): Promise<Array<ContentRefs>> {
		const spans = options.spans ?? true;
		if (contents.length === 0) return [];
		if (contents.length === 1) return [await this.analyzeCached(contents[0]!, flags, spans)];
		const refs: Array<ContentRefs> = [];
		for (const chunk of chunkContents(contents)) {
			refs.push(...(await this.requestContentRefs(chunk, flags, spans)));
		}
		return refs;
	}

	private analyzeCached(content: string, flags: number, spans: boolean): Promise<ContentRefs> {
		const key = `${flags}:${spans ? 1 : 0}:${content}`;
		const spannedKey = `${flags}:1:${content}`;
		const cachedKey = [key, spannedKey].find((candidate) => this.analyzeCache.has(candidate)) ?? null;
		const cached = cachedKey === null ? undefined : this.analyzeCache.get(cachedKey);
		if (cachedKey !== null && cached !== undefined) {
			this.analyzeCache.delete(cachedKey);
			this.analyzeCache.set(cachedKey, cached);
			return cached;
		}
		const pending = this.requestContentRefs([content], flags, spans).then(([refs]) => {
			if (refs === undefined) throw new Error('[message-response-service] AnalyzeContents returned no result');
			return refs;
		});
		pending.catch(() => {
			if (this.analyzeCache.get(key) === pending) this.analyzeCache.delete(key);
		});
		this.analyzeCache.set(key, pending);
		if (this.analyzeCache.size > ANALYZE_CACHE_CAPACITY) {
			const oldest = this.analyzeCache.keys().next().value;
			if (oldest !== undefined) this.analyzeCache.delete(oldest);
		}
		return pending;
	}

	protected async requestContentRefs(
		contents: Array<string>,
		flags: number,
		spans: boolean,
	): Promise<Array<ContentRefs>> {
		const response = await this.request({
			op: 'AnalyzeContents',
			contents,
			flags,
			spans,
			link_bases: getInstanceLinkBases(),
		});
		if (typeof response === 'object' && 'FoundContentRefs' in response) {
			return response.FoundContentRefs;
		}
		throw new Error(`[message-response-service] unexpected AnalyzeContents response: ${JSON.stringify(response)}`);
	}

	async getMessage(params: {
		userId: UserID;
		channelId: ChannelID;
		messageId: MessageID;
		access: MessageResponseAccessContext;
		threadsMask?: boolean;
	}): Promise<MessageResponse | null> {
		const response = await this.request({
			...(params.threadsMask ? {threads_mask: true} : {}),
			op: 'GetResponseById',
			channel_id: params.channelId.toString(),
			message_id: params.messageId.toString(),
			viewer_user_id: params.userId.toString(),
			...(await this.accessEnvelope(params.access)),
			include_reactions: true,
		});
		if (response === 'NotFound') return null;
		if (typeof response === 'object' && 'FoundApi' in response) {
			return response.FoundApi;
		}
		throw new Error(`[message-response-service] unexpected GetResponseById response: ${JSON.stringify(response)}`);
	}

	async buildMessage(params: {
		userId: UserID;
		message: Message;
		access: MessageResponseAccessContext;
		nonce?: string;
		tts?: boolean;
		includeReactions?: boolean;
	}): Promise<MessageResponse> {
		const response = await this.request({
			op: 'BuildResponse',
			message: serializeMessageForService(params.message),
			viewer_user_id: params.userId.toString(),
			...(await this.accessEnvelope(params.access)),
			include_reactions: params.includeReactions ?? true,
			nonce: params.nonce,
			tts: params.tts,
		});
		if (typeof response === 'object' && 'FoundApi' in response) {
			return response.FoundApi;
		}
		throw new Error(`[message-response-service] unexpected BuildResponse response: ${JSON.stringify(response)}`);
	}

	async buildBroadcastMessage(params: {
		channel: Pick<Channel, 'guildId'>;
		message: Message;
		userId?: UserID;
		nonce?: string;
		tts?: boolean;
		sourceGuildId?: GuildID | null;
	}): Promise<MessageResponse> {
		return this.buildMessage({
			userId: messageResponseViewerId(params.message, params.userId),
			message: params.message,
			access:
				params.sourceGuildId !== undefined
					? messageResponseAccessForGuild(params.sourceGuildId)
					: messageResponseAccessForChannel(params.channel),
			nonce: params.nonce,
			tts: params.tts,
			includeReactions: false,
		});
	}

	async buildMessages(params: {
		userId: UserID;
		messages: Array<Message>;
		access: MessageResponseAccessContext;
	}): Promise<Array<MessageResponse>> {
		if (params.messages.length === 0) return [];
		const responses: Array<MessageResponse> = [];
		for (const batch of chunkMessagesForService(params.messages)) {
			const response = await this.request({
				op: 'BuildResponses',
				messages: batch,
				viewer_user_id: params.userId.toString(),
				...(await this.accessEnvelope(params.access)),
				include_reactions: true,
			});
			if (typeof response !== 'object' || !('FoundApiMany' in response)) {
				throw new Error(`[message-response-service] unexpected BuildResponses response: ${JSON.stringify(response)}`);
			}
			responses.push(...response.FoundApiMany);
		}
		return responses;
	}

	async buildMessagesForChannels(params: {
		userId: UserID;
		messages: Array<Message>;
		channelById: ReadonlyMap<string, Pick<Channel, 'guildId'>>;
		includeSaved?: boolean;
	}): Promise<Array<MessageResponse>> {
		const responses = new Array<MessageResponse | undefined>(params.messages.length);
		const groups = new Map<
			string,
			{
				access: MessageResponseAccessContext;
				entries: Array<{index: number; message: Message}>;
			}
		>();
		for (const [index, message] of params.messages.entries()) {
			const channel = params.channelById.get(message.channelId.toString());
			const sourceGuildId = channel?.guildId ?? null;
			const key = sourceGuildId?.toString() ?? 'dm';
			let group = groups.get(key);
			if (!group) {
				group = {
					access: {...messageResponseAccessForGuild(sourceGuildId), includeSaved: params.includeSaved},
					entries: [],
				};
				groups.set(key, group);
			}
			group.entries.push({index, message});
		}
		await Promise.all(
			Array.from(groups.values()).map(async (group) => {
				const mapped = await this.buildMessages({
					userId: params.userId,
					messages: group.entries.map((entry) => entry.message),
					access: group.access,
				});
				const mappedByMessageId = new Map(mapped.map((response) => [response.id, response] as const));
				for (const entry of group.entries) {
					responses[entry.index] = mappedByMessageId.get(entry.message.id.toString());
				}
			}),
		);
		return responses.filter((response): response is MessageResponse => response !== undefined);
	}

	private async request(payload: Record<string, unknown>): Promise<MessageServiceResponse> {
		try {
			return await requestSvcJson(this.connectionManager, MESSAGE_RESPONSE_SERVICE_SUBJECT, payload, {
				timeoutMs: MESSAGE_RESPONSE_SERVICE_TIMEOUT_MS,
				guard: isMessageServiceResponse,
				service: 'message-response-service',
				invalidPayloadError: () => new Error('[message-response-service] invalid response payload'),
			});
		} catch (error) {
			Logger.error({error, op: payload.op}, '[message-response-service] request failed');
			throw error;
		}
	}
}

function messageResponseViewerId(message: Message, currentUserId?: UserID): UserID {
	return currentUserId ?? message.authorId ?? createUserID(0n);
}

function messageResponseAccessForChannel(channel: Pick<Channel, 'guildId'>): MessageResponseAccessContext {
	return messageResponseAccessForGuild(channel.guildId);
}

export function messageResponseAccessForGuild(sourceGuildId: GuildID | null): MessageResponseAccessContext {
	return {
		sourceGuildId,
		messageHistoryCutoff: null,
		canReadMessageHistory: true,
	};
}

export async function messageResponseAccessForAuth(
	authChannel: AuthenticatedChannel,
): Promise<MessageResponseAccessContext> {
	const canReadMessageHistory =
		!authChannel.guild || (await authChannel.hasPermission(Permissions.READ_MESSAGE_HISTORY));
	return {
		sourceGuildId: authChannel.channel.guildId,
		messageHistoryCutoff: canReadMessageHistory ? null : (authChannel.guild?.message_history_cutoff ?? null),
		canReadMessageHistory,
	};
}

function serializeMessageForService(message: Message): Record<string, unknown> {
	const row = serializeValue(message.toRow()) as Record<string, unknown>;
	row.pinned = message.pinnedTimestamp != null;
	return row;
}

function chunkMessagesForService(messages: Array<Message>): Array<Array<Record<string, unknown>>> {
	const batches: Array<Array<Record<string, unknown>>> = [];
	let batch: Array<Record<string, unknown>> = [];
	let batchBytes = 0;
	for (const message of messages) {
		const serialized = serializeMessageForService(message);
		const bytes = Buffer.byteLength(JSON.stringify(serialized));
		if (batch.length > 0 && batchBytes + bytes > MESSAGE_BUILD_BATCH_MAX_BYTES) {
			batches.push(batch);
			batch = [];
			batchBytes = 0;
		}
		batch.push(serialized);
		batchBytes += bytes;
	}
	if (batch.length > 0) {
		batches.push(batch);
	}
	return batches;
}

function serializeValue(value: unknown): unknown {
	if (value == null) return value;
	if (typeof value === 'bigint') return value.toString();
	if (value instanceof Date) return value.getTime();
	if (value instanceof Set) return Array.from(value, serializeValue);
	if (Array.isArray(value)) return value.map(serializeValue);
	if (typeof value === 'object') {
		return Object.fromEntries(Object.entries(value).map(([key, nestedValue]) => [key, serializeValue(nestedValue)]));
	}
	return value;
}

export function createMessageResponseDataService(): MessageResponseDataService {
	if (injectedMessageResponseDataService !== undefined) {
		return injectedMessageResponseDataService;
	}
	if (messageResponseDataService != null) return messageResponseDataService;
	const manager = new NatsConnectionManager({
		url: Config.nats.coreUrl,
		token: Config.nats.authToken || undefined,
		name: 'fluxer-api-message-responses',
	});
	void manager.connect().catch((error) => {
		Logger.error({error}, '[message-response-service] Failed to establish NATS connection');
	});
	messageResponseDataService = new MessageResponseDataService(manager);
	return messageResponseDataService;
}

export function setInjectedMessageResponseDataService(service: MessageResponseDataService | undefined): void {
	injectedMessageResponseDataService = service;
	messageResponseDataService = undefined;
}

export async function adminMessageResponseAccess(
	channelRepository: Pick<ChannelRepository, 'channelData'>,
	channelId: ChannelID,
): Promise<MessageResponseAccessContext> {
	const channel = await channelRepository.channelData.findUnique(channelId);
	return {...messageResponseAccessForGuild(channel?.guildId ?? null), includeHidden: true};
}
