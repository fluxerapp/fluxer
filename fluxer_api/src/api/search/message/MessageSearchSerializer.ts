// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {createMessageResponseDataService} from '@app/api/channel/services/message/MessageResponseDataService';
import type {Attachment} from '@app/api/models/Attachment';
import type {Embed} from '@app/api/models/Embed';
import type {Message} from '@app/api/models/Message';
import type {ContentRefs} from '@fluxer/markdown_parser/ts/ContentRefs';
import {MESSAGE_MARKDOWN_PARSER_FLAGS} from '@fluxer/markdown_parser/ts/ParserFlags';
import {resolveLinkUrl} from '@fluxer/markdown_parser/ts/ResolveLinkUrl';
import type {SearchableMessage} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';

function webLinkHostnames(refs: ContentRefs | undefined): Array<string> {
	const hostnames: Array<string> = [];
	for (const link of refs?.links ?? []) {
		const resolved = resolveLinkUrl(link.raw_url, link.text_plain ?? '');
		if (resolved === null) continue;
		try {
			const url = new URL(resolved);
			if ((url.protocol === 'http:' || url.protocol === 'https:') && url.hostname) {
				pushUnique(hostnames, url.hostname);
			}
		} catch {}
	}
	return hostnames;
}

function getAuthorType(message: Message, authorIsBot?: boolean): 'user' | 'bot' | 'webhook' {
	if (message.webhookId) {
		return 'webhook';
	}
	if (authorIsBot) {
		return 'bot';
	}
	return 'user';
}

function attachmentHasPrefix(attachments: Array<Attachment>, prefix: string): boolean {
	return attachments.some((att) => att.contentType.trim().toLowerCase().startsWith(prefix));
}

function collectEmbedText(embed: Embed, sink: Array<string>): void {
	if (embed.title) sink.push(embed.title);
	if (embed.description) sink.push(embed.description);
	if (embed.url) sink.push(embed.url);
	if (embed.author?.name) sink.push(embed.author.name);
	if (embed.provider?.name) sink.push(embed.provider.name);
	if (embed.footer?.text) sink.push(embed.footer.text);
	for (const field of embed.fields) {
		if (field.name) sink.push(field.name);
		if (field.value) sink.push(field.value);
	}
	for (const child of embed.children) {
		collectEmbedText(child, sink);
	}
}

function extractEmbedLinkHostnames(embeds: Array<Embed>, sink: Array<string>): void {
	for (const embed of embeds) {
		if (!embed.url) {
			continue;
		}
		try {
			const url = new URL(embed.url);
			if (!sink.includes(url.hostname)) {
				sink.push(url.hostname);
			}
		} catch {}
	}
}

function pushUnique(sink: Array<string>, value: string): void {
	if (value && !sink.includes(value)) {
		sink.push(value);
	}
}

function pushAttachmentExtension(sink: Array<string>, filename: string): void {
	const parts = filename.split('.');
	if (parts.length <= 1) {
		return;
	}
	const ext = parts[parts.length - 1]!.toLowerCase();
	if (ext.length > 0 && ext.length <= 10) {
		pushUnique(sink, ext);
	}
}

interface IndexAccumulator {
	contentChunks: Array<string>;
	embedTypes: Array<string>;
	embedProviders: Array<string>;
	embedContent: Array<string>;
	linkHostnames: Array<string>;
	attachmentFilenames: Array<string>;
	attachmentExtensions: Array<string>;
	mentionedUserIds: Array<string>;
	hasLink: boolean;
	hasEmbed: boolean;
	hasFile: boolean;
	hasImage: boolean;
	hasVideo: boolean;
	hasSound: boolean;
	hasSticker: boolean;
}

function emptyAccumulator(): IndexAccumulator {
	return {
		contentChunks: [],
		embedTypes: [],
		embedProviders: [],
		embedContent: [],
		linkHostnames: [],
		attachmentFilenames: [],
		attachmentExtensions: [],
		mentionedUserIds: [],
		hasLink: false,
		hasEmbed: false,
		hasFile: false,
		hasImage: false,
		hasVideo: false,
		hasSound: false,
		hasSticker: false,
	};
}

function accumulateContent(
	acc: IndexAccumulator,
	content: string | null,
	contentLinkHostnames: ReadonlyArray<string>,
	embeds: Array<Embed>,
	attachments: Array<Attachment>,
	mentionedUserIds: Iterable<UserID>,
	stickerCount: number,
): void {
	if (content) {
		acc.contentChunks.push(content);
	}
	if (contentLinkHostnames.length > 0) {
		acc.hasLink = true;
	}
	if (embeds.length > 0) {
		acc.hasEmbed = true;
		for (const embed of embeds) {
			if (embed.type) {
				pushUnique(acc.embedTypes, embed.type);
			}
			if (embed.provider?.name) {
				pushUnique(acc.embedProviders, embed.provider.name);
			}
			collectEmbedText(embed, acc.embedContent);
		}
	}
	if (attachments.length > 0) {
		acc.hasFile = true;
		if (attachmentHasPrefix(attachments, 'image/')) acc.hasImage = true;
		if (attachmentHasPrefix(attachments, 'video/')) acc.hasVideo = true;
		if (attachmentHasPrefix(attachments, 'audio/')) acc.hasSound = true;
		for (const attachment of attachments) {
			pushUnique(acc.attachmentFilenames, attachment.filename);
			pushAttachmentExtension(acc.attachmentExtensions, attachment.filename);
		}
	}
	if (stickerCount > 0) {
		acc.hasSticker = true;
	}
	for (const hostname of contentLinkHostnames) {
		pushUnique(acc.linkHostnames, hostname);
	}
	extractEmbedLinkHostnames(embeds, acc.linkHostnames);
	for (const userId of mentionedUserIds) {
		pushUnique(acc.mentionedUserIds, userId.toString());
	}
}

function isForward(message: Message): boolean {
	return message.reference?.type === 1;
}

function indexedContents(message: Message): Array<string> {
	const snapshots = isForward(message) ? message.messageSnapshots : [];
	return [message.content ?? '', ...snapshots.map((snapshot) => snapshot.content ?? '')];
}

function buildSearchableMessage(
	message: Message,
	authorIsBot: boolean | undefined,
	linkHostnames: ReadonlyArray<ReadonlyArray<string>>,
): SearchableMessage {
	const createdAt = Math.floor(snowflakeToDate(BigInt(message.id)).getTime() / 1000);
	const editedAt = message.editedTimestamp ? Math.floor(message.editedTimestamp.getTime() / 1000) : null;
	const authorType = getAuthorType(message, authorIsBot);
	const acc = emptyAccumulator();
	accumulateContent(
		acc,
		message.content,
		linkHostnames[0] ?? [],
		message.embeds,
		message.attachments,
		message.mentionedUserIds,
		message.stickers.length,
	);
	const forward = isForward(message);
	if (forward) {
		message.messageSnapshots.forEach((snapshot, index) => {
			accumulateContent(
				acc,
				snapshot.content,
				linkHostnames[index + 1] ?? [],
				snapshot.embeds,
				snapshot.attachments,
				snapshot.mentionedUserIds,
				snapshot.stickers.length,
			);
		});
	}
	const content = acc.contentChunks.length > 0 ? acc.contentChunks.join('\n') : null;
	return {
		id: message.id.toString(),
		channelId: message.channelId.toString(),
		guildId: null,
		authorId: message.authorId?.toString() ?? null,
		authorType,
		content,
		createdAt,
		editedAt,
		isPinned: message.pinnedTimestamp !== null,
		mentionedUserIds: acc.mentionedUserIds,
		mentionEveryone: message.mentionEveryone,
		hasLink: acc.hasLink,
		hasEmbed: acc.hasEmbed,
		hasPoll: message.poll !== null,
		hasFile: acc.hasFile,
		hasVideo: acc.hasVideo,
		hasImage: acc.hasImage,
		hasSound: acc.hasSound,
		hasSticker: acc.hasSticker,
		hasForward: forward,
		embedTypes: acc.embedTypes,
		embedProviders: acc.embedProviders,
		embedContent: acc.embedContent,
		linkHostnames: acc.linkHostnames,
		attachmentFilenames: acc.attachmentFilenames,
		attachmentExtensions: acc.attachmentExtensions,
	};
}

async function contentLinkHostnames(contents: Array<string>): Promise<Array<Array<string>>> {
	const hostnames: Array<Array<string>> = contents.map(() => []);
	const linked = contents.flatMap((content, index) => (content.includes(':') || content.includes('/') ? [index] : []));
	if (linked.length === 0) return hostnames;
	const refs = await createMessageResponseDataService().analyzeContents(
		linked.map((index) => contents[index]!),
		MESSAGE_MARKDOWN_PARSER_FLAGS,
		{spans: false},
	);
	linked.forEach((contentIndex, refIndex) => {
		hostnames[contentIndex] = webLinkHostnames(refs[refIndex]);
	});
	return hostnames;
}

export async function convertMessagesToSearchableMessages(
	messages: Array<Message>,
	authorBotMap?: Map<UserID, boolean>,
): Promise<Array<SearchableMessage>> {
	const contents = messages.map(indexedContents);
	const hostnames = await contentLinkHostnames(contents.flat());
	let offset = 0;
	return messages.map((message, index) => {
		const count = contents[index]!.length;
		const messageHostnames = hostnames.slice(offset, offset + count);
		offset += count;
		const authorIsBot = message.authorId ? (authorBotMap?.get(message.authorId) ?? false) : false;
		return buildSearchableMessage(message, authorIsBot, messageHostnames);
	});
}

export async function convertToSearchableMessage(message: Message, authorIsBot?: boolean): Promise<SearchableMessage> {
	return buildSearchableMessage(message, authorIsBot, await contentLinkHostnames(indexedContents(message)));
}
