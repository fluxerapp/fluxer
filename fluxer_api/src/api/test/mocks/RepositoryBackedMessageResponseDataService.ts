// SPDX-License-Identifier: AGPL-3.0-or-later

import {readFileSync} from 'node:fs';
import {fileURLToPath} from 'node:url';
import {AttachmentDecayRepository} from '@app/api/attachment/AttachmentDecayRepository';
import {AttachmentDecayService, resolveDefaultAttachmentDecayConfig} from '@app/api/attachment/AttachmentDecayService';
import {apiFormOfMediaUrl, makeApiAttachmentUrl, parseApiAttachmentUrl} from '@app/api/attachment/AttachmentPublicUrl';
import {makeSignedAttachmentCdnUrl, signAttachmentUrl} from '@app/api/attachment/AttachmentUrls';
import type {ChannelID, GuildID, MessageID, UserID} from '@app/api/BrandedTypes';
import {
	attachmentStorageChannelId,
	EMBED_MEDIA_OWNED_ATTACHMENT_FLAG,
	isCrosspostCopy,
	isOwnedEmbedAttachment,
} from '@app/api/channel/services/message/MessageHelpers';
import {
	getInstanceLinkBases,
	type MessageResponseAccessContext,
	MessageResponseDataService,
} from '@app/api/channel/services/message/MessageResponseDataService';
import {isApiProxiedAttachments} from '@app/api/instance/AttachmentAccessMode';
import {getChannelRepository, getUserRepository} from '@app/api/middleware/ServiceSingletons';
import type {Attachment} from '@app/api/models/Attachment';
import type {CallInfo} from '@app/api/models/CallInfo';
import type {Embed} from '@app/api/models/Embed';
import type {EmbedAuthor} from '@app/api/models/EmbedAuthor';
import type {EmbedField} from '@app/api/models/EmbedField';
import type {EmbedFooter} from '@app/api/models/EmbedFooter';
import type {EmbedMedia} from '@app/api/models/EmbedMedia';
import type {EmbedProvider} from '@app/api/models/EmbedProvider';
import type {Message} from '@app/api/models/Message';
import type {MessageSnapshot} from '@app/api/models/MessageSnapshot';
import type {StickerItem} from '@app/api/models/StickerItem';
import {mapUserToPartialResponse} from '@app/api/user/UserMappers';
import {assertSafeByteSize} from '@app/api/utils/ByteSizeUtils';
import {MessageFlags} from '@fluxer/constants/src/ChannelConstants';
import {PollResultsVisibility, pollResultsVisible} from '@fluxer/constants/src/PollConstants';
import {
	DELETED_USER_DISCRIMINATOR,
	DELETED_USER_GLOBAL_NAME,
	DELETED_USER_USERNAME,
} from '@fluxer/constants/src/UserConstants';
import type {ContentRefs} from '@fluxer/markdown_parser/ts/ContentRefs';
import {MESSAGE_MARKDOWN_PARSER_FLAGS} from '@fluxer/markdown_parser/ts/ParserFlags';
import type {MessageEmbedResponse} from '@fluxer/schema/src/domains/message/EmbedSchemas';
import type {
	MessageAttachmentResponse,
	MessageChannelMentionResponse,
	MessageReactionResponse,
	MessageResponse,
	MessageSnapshotResponse,
	MessageStickerResponse,
} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {MessagePollResponse} from '@fluxer/schema/src/domains/message/PollSchemas';
import type {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {NatsConnection} from '@nats-io/transport-node';
import type {INatsConnectionManager} from '@pkgs/nats/src/INatsConnectionManager';

class NoopNatsConnectionManager implements INatsConnectionManager {
	async connect(): Promise<void> {}

	async drain(): Promise<void> {}

	isClosed(): boolean {
		return false;
	}

	getConnection(): NatsConnection {
		throw new Error('RepositoryBackedMessageResponseDataService does not use NATS');
	}
}

function withoutMediaToken(url: string): string {
	if (parseApiAttachmentUrl(url) === null) return url;
	const parsed = new URL(url);
	parsed.searchParams.delete('mt');
	return parsed.toString();
}

function apiOwnMediaUrl(url: string, message: Message, owned: boolean): string {
	const owner = owned
		? {channelId: message.channelId, messageId: message.id, storageChannelId: attachmentStorageChannelId(message)}
		: null;
	return apiFormOfMediaUrl(url, owner) ?? withoutMediaToken(url);
}

function signOwnUrl(url: string | null | undefined, message: Message, owned = false): string | null {
	if (url == null) return null;
	if (isApiProxiedAttachments()) return apiOwnMediaUrl(url, message, owned);
	return signAttachmentUrl(url);
}

function mediaProxyUrl(url: string | null | undefined, message: Message, owned = false): string | null {
	if (!url?.startsWith('http')) return null;
	if (isApiProxiedAttachments()) return apiOwnMediaUrl(url, message, owned);
	return signAttachmentUrl(url);
}

const MARKDOWN_PARSER_WASM_PATH = fileURLToPath(
	new URL('../../../../../fluxer_app/pkgs/markdown_parser/markdown_parser.wasm', import.meta.url),
);
const WASM_RESULT_HEADER_BYTES = 16;

interface MarkdownParserWasm {
	memory: {buffer: ArrayBuffer};
	markdown_alloc(len: number): number;
	markdown_free(ptr: number, len: number): void;
	analyze_markdown(
		inputPtr: number,
		inputLen: number,
		flags: number,
		contextPtr: number,
		contextLen: number,
		outPtr: number,
	): number;
}

interface WasmRuntime {
	Module: new (bytes: Uint8Array) => object;
	Instance: new (module: object, imports: object) => {exports: unknown};
}

let markdownParserWasm: MarkdownParserWasm | null = null;

function loadMarkdownParserWasm(): MarkdownParserWasm {
	if (markdownParserWasm) return markdownParserWasm;
	const {WebAssembly: runtime} = globalThis as unknown as {WebAssembly: WasmRuntime};
	markdownParserWasm = new runtime.Instance(new runtime.Module(readFileSync(MARKDOWN_PARSER_WASM_PATH)), {})
		.exports as MarkdownParserWasm;
	return markdownParserWasm;
}

function passBytes(parser: MarkdownParserWasm, bytes: Uint8Array): number {
	const ptr = bytes.length > 0 ? parser.markdown_alloc(bytes.length) : 0;
	new Uint8Array(parser.memory.buffer).set(bytes, ptr);
	return ptr;
}

function analyzeWithParser(content: string, flags: number): ContentRefs {
	const parser = loadMarkdownParserWasm();
	const input = new TextEncoder().encode(content);
	const context = new TextEncoder().encode(
		getInstanceLinkBases()
			.map((base) => `L\t${base}\n`)
			.join(''),
	);
	const inputPtr = passBytes(parser, input);
	const contextPtr = passBytes(parser, context);
	const outPtr = parser.markdown_alloc(WASM_RESULT_HEADER_BYTES);
	try {
		parser.analyze_markdown(inputPtr, input.length, flags >>> 0, contextPtr, context.length, outPtr);
		const header = new DataView(parser.memory.buffer, outPtr, WASM_RESULT_HEADER_BYTES);
		const [dataPtr, dataLen, errPtr, errLen] = [0, 4, 8, 12].map((offset) => header.getUint32(offset, true));
		const read = (ptr: number, len: number) => {
			const text = new TextDecoder().decode(new Uint8Array(parser.memory.buffer, ptr, len));
			if (len > 0) parser.markdown_free(ptr, len);
			return text;
		};
		if (errLen > 0) throw new Error(read(errPtr!, errLen!));
		return JSON.parse(read(dataPtr!, dataLen!)) as ContentRefs;
	} finally {
		if (input.length > 0) parser.markdown_free(inputPtr, input.length);
		if (context.length > 0) parser.markdown_free(contextPtr, context.length);
		parser.markdown_free(outPtr, WASM_RESULT_HEADER_BYTES);
	}
}

export class RepositoryBackedMessageResponseDataService extends MessageResponseDataService {
	private readonly attachmentDecayRepository = new AttachmentDecayRepository();
	private readonly attachmentDecayService = new AttachmentDecayService(this.attachmentDecayRepository);

	constructor() {
		super(new NoopNatsConnectionManager());
	}

	override async listMessages(params: {
		userId: UserID;
		channelId: ChannelID;
		limit: number;
		before?: MessageID;
		after?: MessageID;
		around?: MessageID;
		access: MessageResponseAccessContext;
	}): Promise<Array<MessageResponse>> {
		const messages = params.around
			? await this.listMessagesAround(params.channelId, params.around, params.limit)
			: await getChannelRepository().messages.listMessages(params.channelId, params.before, params.limit, params.after);
		return this.buildMessages({
			userId: params.userId,
			messages: this.filterByAccess(messages, params.access),
			access: params.access,
		});
	}

	override async extractMentions(contents: Array<string>) {
		return contents.map((content) => analyzeWithParser(content, MESSAGE_MARKDOWN_PARSER_FLAGS).mentions);
	}

	protected override async requestContentRefs(contents: Array<string>, flags: number): Promise<Array<ContentRefs>> {
		return contents.map((content) => analyzeWithParser(content, flags));
	}

	override async getMessage(params: {
		userId: UserID;
		channelId: ChannelID;
		messageId: MessageID;
		access: MessageResponseAccessContext;
	}): Promise<MessageResponse | null> {
		const message = await getChannelRepository().messages.getMessage(params.channelId, params.messageId);
		if (!message || this.filterByAccess([message], params.access).length === 0) {
			return null;
		}
		return this.buildMessage({
			userId: params.userId,
			message,
			access: params.access,
		});
	}

	override async buildMessage(params: {
		userId: UserID;
		message: Message;
		access: MessageResponseAccessContext;
		nonce?: string;
		tts?: boolean;
		includeReactions?: boolean;
	}): Promise<MessageResponse> {
		return this.mapMessage(params.message, {
			currentUserId: params.userId,
			nonce: params.nonce,
			tts: params.tts,
			includeReactions: params.includeReactions ?? true,
			depth: 0,
		});
	}

	override async buildBroadcastMessage(params: {
		channel: {guildId: GuildID | null};
		message: Message;
		userId?: UserID;
		nonce?: string;
		tts?: boolean;
		sourceGuildId?: GuildID | null;
	}): Promise<MessageResponse> {
		return this.mapMessage(params.message, {
			currentUserId: params.userId ?? params.message.authorId ?? undefined,
			nonce: params.nonce,
			tts: params.tts,
			includeReactions: false,
			depth: 0,
		});
	}

	override async buildMessages(params: {
		userId: UserID;
		messages: Array<Message>;
		access: MessageResponseAccessContext;
		includeReactions?: boolean;
	}): Promise<Array<MessageResponse>> {
		return Promise.all(
			this.filterByAccess(params.messages, params.access).map((message) =>
				this.mapMessage(message, {
					currentUserId: params.userId,
					includeReactions: params.includeReactions ?? true,
					depth: 0,
				}),
			),
		);
	}

	override async buildMessagesForChannels(params: {
		userId: UserID;
		messages: Array<Message>;
		channelById: ReadonlyMap<string, {guildId: GuildID | null}>;
	}): Promise<Array<MessageResponse>> {
		return Promise.all(
			params.messages.map((message) =>
				this.mapMessage(message, {
					currentUserId: params.userId,
					includeReactions: true,
					depth: 0,
				}),
			),
		);
	}

	private async listMessagesAround(channelId: ChannelID, around: MessageID, limit: number): Promise<Array<Message>> {
		const beforeLimit = Math.floor((limit - 1) / 2);
		const afterLimit = Math.max(0, limit - beforeLimit - 1);
		const [before, current, after] = await Promise.all([
			getChannelRepository().messages.listMessages(channelId, around, beforeLimit),
			getChannelRepository().messages.getMessage(channelId, around),
			getChannelRepository().messages.listMessages(channelId, undefined, afterLimit, around),
		]);
		return [...before, ...(current ? [current] : []), ...after];
	}

	private filterByAccess(messages: Array<Message>, access: MessageResponseAccessContext): Array<Message> {
		if (access.canReadMessageHistory || !access.messageHistoryCutoff) {
			return messages;
		}
		const cutoff = new Date(access.messageHistoryCutoff).getTime();
		return messages.filter((message) => snowflakeToDate(message.id).getTime() >= cutoff);
	}

	private async mapMessage(
		message: Message,
		options: {
			currentUserId?: UserID;
			nonce?: string;
			tts?: boolean;
			includeReactions: boolean;
			depth: number;
		},
	): Promise<MessageResponse> {
		const [author, mentions, mentionChannels, reactions, referencedMessage, poll] = await Promise.all([
			this.resolveAuthor(message),
			this.resolveUserPartials([...message.mentionedUserIds]),
			this.resolveMentionChannels([...message.mentionedChannelIds]),
			options.includeReactions ? this.mapReactions(message, options.currentUserId) : Promise.resolve(null),
			this.resolveReferencedMessage(message, options),
			this.mapPoll(message, options.includeReactions ? options.currentUserId : undefined),
		]);
		const responseFields = {
			id: message.id.toString(),
			channel_id: message.channelId.toString(),
			author,
			webhook_id: message.webhookId?.toString() ?? null,
			type: message.type as MessageResponse['type'],
			flags: message.flags,
			content: message.content ?? '',
			timestamp: snowflakeToDate(message.id).toISOString(),
			edited_timestamp: message.editedTimestamp?.toISOString() ?? null,
			pinned: message.pinnedTimestamp != null,
			mention_everyone: message.mentionEveryone,
			tts: options.tts ?? false,
			mentions,
			mention_roles: [...message.mentionedRoleIds].map((id) => id.toString()),
			mention_channels: mentionChannels.length > 0 ? mentionChannels : null,
			embeds: this.mapEmbeds(message.embeds, message),
			attachments: await this.mapAttachments(message.attachments, message),
			stickers: this.mapStickers(message.stickers),
			reactions,
			...(poll ? {poll} : {}),
		};
		let messageReference: MessageResponse['message_reference'] = null;
		if (message.reference) {
			messageReference = {
				channel_id: message.reference.channelId.toString(),
				...(message.reference.messageId ? {message_id: message.reference.messageId.toString()} : {}),
				guild_id: message.reference.guildId?.toString() ?? null,
				type: message.reference.type,
			};
		}
		return {
			...responseFields,
			message_reference: messageReference,
			message_snapshots: await this.mapSnapshots(message.messageSnapshots, message),
			nonce: options.nonce ?? null,
			call: this.mapCall(message.call),
			referenced_message: referencedMessage,
		};
	}

	private async resolveAuthor(message: Message): Promise<UserPartialResponse> {
		if (message.authorId) {
			return this.resolveUserPartial(message.authorId);
		}
		return {
			id: message.webhookId?.toString() ?? '0',
			username: message.webhookName ?? DELETED_USER_USERNAME,
			discriminator: DELETED_USER_DISCRIMINATOR.toString().padStart(4, '0'),
			global_name: message.webhookName ?? DELETED_USER_GLOBAL_NAME,
			avatar: message.webhookAvatarHash,
			avatar_color: null,
			...(message.webhookId ? {bot: true} : {}),
			flags: 0,
		};
	}

	private async resolveUserPartials(userIds: Array<UserID>): Promise<Array<UserPartialResponse>> {
		return Promise.all(userIds.map((userId) => this.resolveUserPartial(userId)));
	}

	private async resolveUserPartial(userId: UserID): Promise<UserPartialResponse> {
		const user = await getUserRepository().findUnique(userId);
		if (user) {
			return mapUserToPartialResponse(user);
		}
		return {
			id: userId.toString(),
			username: DELETED_USER_USERNAME,
			discriminator: DELETED_USER_DISCRIMINATOR.toString().padStart(4, '0'),
			global_name: DELETED_USER_GLOBAL_NAME,
			avatar: null,
			avatar_color: null,
			flags: 0,
		};
	}

	private async resolveMentionChannels(channelIds: Array<ChannelID>): Promise<Array<MessageChannelMentionResponse>> {
		const channels = await Promise.all(
			channelIds.map((channelId) => getChannelRepository().channelData.findUnique(channelId)),
		);
		return channels.flatMap((channel) =>
			channel?.name
				? [
						{
							id: channel.id.toString(),
							name: channel.name,
							type: channel.type,
						},
					]
				: [],
		);
	}

	private async resolveReferencedMessage(
		message: Message,
		options: {currentUserId?: UserID; includeReactions: boolean; depth: number},
	): Promise<MessageResponse | null | undefined> {
		if (!message.reference?.messageId || (message.flags & MessageFlags.IS_CROSSPOST) !== 0 || options.depth > 0) {
			return undefined;
		}
		const referenced = await getChannelRepository().messages.getMessage(
			message.reference.channelId,
			message.reference.messageId,
		);
		if (!referenced) {
			return null;
		}
		return this.mapMessage(referenced, {
			currentUserId: options.currentUserId,
			includeReactions: options.includeReactions,
			depth: options.depth + 1,
		});
	}

	private mapAttachmentUrl(message: Message, attachment: Attachment): string {
		if (isApiProxiedAttachments()) {
			return makeApiAttachmentUrl(message.channelId, attachment.id, attachment.filename, message.id);
		}
		return makeSignedAttachmentCdnUrl(attachmentStorageChannelId(message), attachment.id, attachment.filename);
	}

	private async mapAttachments(
		attachments: Array<Attachment>,
		message: Message,
	): Promise<Array<MessageAttachmentResponse> | null> {
		if (attachments.length === 0) return null;
		const ownerMessageId = isCrosspostCopy(message) ? (message.reference?.messageId ?? message.id) : message.id;
		await this.attachmentDecayService.extendForAttachments(
			attachments.map((attachment) => ({
				attachmentId: attachment.id,
				channelId: attachmentStorageChannelId(message),
				messageId: ownerMessageId,
				filename: attachment.filename,
				sizeBytes: attachment.size,
				uploadedAt: snowflakeToDate(ownerMessageId),
			})),
		);
		const decayEnabled = (await resolveDefaultAttachmentDecayConfig()).enabled;
		return Promise.all(
			attachments.map(async (attachment) => {
				const decay = decayEnabled ? await this.attachmentDecayRepository.fetchById(attachment.id) : null;
				const url = this.mapAttachmentUrl(message, attachment);
				return {
					id: attachment.id.toString(),
					filename: attachment.filename,
					title: attachment.title,
					description: attachment.description,
					content_type: attachment.contentType,
					content_hash: attachment.contentHash,
					size: assertSafeByteSize(attachment.size, 'message attachment size'),
					url,
					proxy_url: url,
					width: attachment.width,
					height: attachment.height,
					placeholder: attachment.placeholder,
					flags: attachment.flags,
					nsfw: attachment.nsfw,
					duration: attachment.duration,
					waveform: attachment.waveform,
					expires_at: decay?.expires_at.toISOString() ?? null,
					expired: decay ? decay.expires_at.getTime() <= Date.now() : undefined,
				};
			}),
		);
	}

	private mapEmbeds(embeds: Array<Embed>, message: Message): Array<MessageEmbedResponse> | null {
		if ((message.flags & MessageFlags.SUPPRESS_EMBEDS) !== 0) return [];
		if (embeds.length === 0) return null;
		return embeds.map((embed) => this.mapEmbed(embed, message));
	}

	private mapEmbed(embed: Embed, message: Message): MessageEmbedResponse {
		return {
			type: embed.type ?? 'rich',
			url: signOwnUrl(embed.url, message),
			title: embed.title,
			color: embed.color,
			timestamp: embed.timestamp?.toISOString() ?? null,
			description: embed.description,
			author: this.mapEmbedAuthor(embed.author, message),
			image: this.mapEmbedMedia(embed.image, message),
			thumbnail: this.mapEmbedMedia(embed.thumbnail, message),
			footer: this.mapEmbedFooter(embed.footer, message),
			fields: embed.fields.length > 0 ? embed.fields.map((field) => this.mapEmbedField(field)) : null,
			provider: this.mapEmbedProvider(embed.provider, message),
			video: this.mapEmbedMedia(embed.video, message),
			audio: this.mapEmbedMedia(embed.audio, message),
			html: embed.html,
			html_width: embed.htmlWidth,
			html_height: embed.htmlHeight,
			nsfw: embed.nsfw,
			children: embed.children.length > 0 ? embed.children.map((child) => this.mapEmbed(child, message)) : null,
		};
	}

	private mapEmbedAuthor(author: EmbedAuthor | null, message: Message) {
		if (!author?.name) return null;
		return {
			name: author.name,
			url: signOwnUrl(author.url, message),
			icon_url: signOwnUrl(author.iconUrl, message),
			proxy_icon_url: mediaProxyUrl(author.iconUrl, message),
		};
	}

	private mapEmbedProvider(provider: EmbedProvider | null, message: Message) {
		if (!provider?.name) return null;
		return {
			name: provider.name,
			url: signOwnUrl(provider.url, message),
		};
	}

	private mapEmbedFooter(footer: EmbedFooter | null, message: Message) {
		if (!footer?.text) return null;
		return {
			text: footer.text,
			icon_url: signOwnUrl(footer.iconUrl, message),
			proxy_icon_url: mediaProxyUrl(footer.iconUrl, message),
		};
	}

	private mapEmbedField(field: EmbedField) {
		return {
			name: field.name,
			value: field.value,
			inline: field.inline,
		};
	}

	private mapEmbedMedia(media: EmbedMedia | null, message: Message) {
		if (!media?.url) return null;
		const resolved = this.resolveAttachmentUrl(media.url, message);
		const owned = isOwnedEmbedAttachment(media);
		return {
			url: signOwnUrl(resolved, message, owned) ?? resolved,
			proxy_url: mediaProxyUrl(resolved, message, owned),
			content_type: media.contentType,
			content_hash: media.contentHash,
			width: media.width,
			height: media.height,
			description: media.description,
			placeholder: media.placeholder,
			duration: media.duration,
			flags: media.flags & ~EMBED_MEDIA_OWNED_ATTACHMENT_FLAG,
		};
	}

	private resolveAttachmentUrl(url: string, message: Message): string {
		if (!url.startsWith('attachment://')) {
			return url;
		}
		const filename = decodeURIComponent(url.slice('attachment://'.length));
		const attachment = message.attachments.find((entry) => entry.filename === filename);
		return attachment ? this.mapAttachmentUrl(message, attachment) : url;
	}

	private mapStickers(stickers: Array<StickerItem>): Array<MessageStickerResponse> | null {
		if (stickers.length === 0) return null;
		return stickers.map((sticker) => ({
			id: sticker.id.toString(),
			name: sticker.name,
			animated: sticker.animated,
		}));
	}

	private async mapSnapshots(
		snapshots: Array<MessageSnapshot>,
		sourceMessage: Message,
	): Promise<Array<MessageSnapshotResponse> | null> {
		if (snapshots.length === 0) return null;
		return Promise.all(
			snapshots.map(async (snapshot) => ({
				content: snapshot.content,
				timestamp: snapshot.timestamp.toISOString(),
				edited_timestamp: snapshot.editedTimestamp?.toISOString() ?? null,
				mentions: [...snapshot.mentionedUserIds].map((id) => id.toString()),
				mention_roles: [...snapshot.mentionedRoleIds].map((id) => id.toString()),
				mention_channels: await this.resolveMentionChannels([...snapshot.mentionedChannelIds]),
				embeds:
					(snapshot.flags & MessageFlags.SUPPRESS_EMBEDS) === 0 && snapshot.embeds.length > 0
						? snapshot.embeds.map((embed) => this.mapEmbed(embed, sourceMessage))
						: null,
				attachments: await this.mapAttachments(snapshot.attachments, sourceMessage),
				stickers: this.mapStickers(snapshot.stickers),
				type: snapshot.type as MessageSnapshotResponse['type'],
				flags: snapshot.flags,
			})),
		);
	}

	private mapCall(call: CallInfo | null) {
		if (!call) return null;
		return {
			participants: [...call.participantIds].map((id) => id.toString()),
			ended_timestamp: call.endedTimestamp?.toISOString() ?? null,
		};
	}

	private async mapPoll(message: Message, viewerId?: UserID): Promise<MessagePollResponse | null> {
		const poll = message.poll;
		if (!poll) return null;
		const polls = getChannelRepository().polls;
		const answerIds = (poll.answers ?? []).map((answer) => answer.answer_id);
		const state = await polls.getFinalState(message.channelId, message.id);
		const counts = state.finalized
			? state.finalCounts
			: await polls.countAnswers(message.channelId, message.id, answerIds);
		const mine = viewerId
			? new Set(
					(await polls.getUserVotes(message.channelId, message.id, viewerId, answerIds)).map((vote) => vote.answerId),
				)
			: null;
		const visibility = (poll.results_visibility ?? PollResultsVisibility.ALWAYS) as PollResultsVisibility;
		const ended = state.finalized || (poll.expiry?.getTime() ?? 0) <= Date.now();
		const visible = pollResultsVisible(visibility, ended, (mine?.size ?? 0) > 0);
		const pollResults = () => {
			const answerCounts = answerIds.flatMap((answerId) => {
				const count = counts?.get(answerId) ?? 0;
				if (count <= 0) return [];
				return [{id: answerId, count, ...(mine ? {me_voted: mine.has(answerId)} : {})}];
			});
			const totalVotes = answerCounts.reduce((sum, answer) => sum + answer.count, 0);
			if (visible) return {is_finalized: state.finalized, total_votes: totalVotes, answer_counts: answerCounts};
			return {
				is_finalized: state.finalized,
				total_votes: totalVotes,
				...(mine ? {me_answer_ids: answerIds.filter((answerId) => mine.has(answerId))} : {}),
			};
		};
		return {
			question: {text: poll.question?.text ?? ''},
			answers: (poll.answers ?? []).map((answer) => {
				const emoji = answer.poll_media?.emoji;
				return {
					answer_id: answer.answer_id,
					poll_media: {
						text: answer.poll_media?.text ?? '',
						...(emoji?.name
							? {
									emoji: {
										id: emoji.id?.toString() ?? null,
										name: emoji.name,
										...(emoji.id != null ? {animated: emoji.animated ?? false} : {}),
									},
								}
							: {}),
					},
				};
			}),
			expiry: (poll.expiry ?? new Date(0)).toISOString(),
			allow_multiselect: poll.allow_multiselect ?? false,
			anonymous_voting: poll.anonymous_voting ?? false,
			moderators_see_votes: poll.moderators_see_votes ?? false,
			results_visibility: visibility,
			layout_type: poll.layout_type ?? 1,
			...(counts ? {results: pollResults()} : {}),
		};
	}

	private async mapReactions(message: Message, currentUserId?: UserID): Promise<Array<MessageReactionResponse> | null> {
		const reactions = await getChannelRepository().messageInteractions.listMessageReactions(
			message.channelId,
			message.id,
		);
		if (reactions.length === 0) return null;
		const byEmoji = new Map<
			string,
			{
				id: string | null;
				name: string;
				animated: boolean;
				count: number;
				me: boolean;
			}
		>();
		for (const reaction of reactions) {
			const emojiId = reaction.emojiId.toString() === '0' ? null : reaction.emojiId.toString();
			const key = emojiId ? `custom_${emojiId}` : `unicode_${reaction.emojiName}`;
			const entry = byEmoji.get(key) ?? {
				id: emojiId,
				name: reaction.emojiName,
				animated: reaction.isEmojiAnimated,
				count: 0,
				me: false,
			};
			entry.count += 1;
			entry.me = entry.me || reaction.userId === currentUserId;
			byEmoji.set(key, entry);
		}
		return [...byEmoji.values()].map((entry) => ({
			emoji: {
				id: entry.id,
				name: entry.name,
				animated: entry.animated || undefined,
			},
			count: entry.count,
			me: entry.me,
		}));
	}
}
