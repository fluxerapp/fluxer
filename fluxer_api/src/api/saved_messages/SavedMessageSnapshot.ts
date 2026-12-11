// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MessageEmbedChildResponse, MessageEmbedResponse} from '@fluxer/schema/src/domains/message/EmbedSchemas';
import type {
	MessageAttachmentResponse,
	MessageResponse,
} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {MessagePollResponse} from '@fluxer/schema/src/domains/message/PollSchemas';
import type {UserPartialResponse} from '@fluxer/schema/src/domains/user/UserResponseSchemas';

const SNAPSHOT_MAX_BYTES = 64 * 1024;

export type SnapshotMessage = Omit<
	MessageResponse,
	'referenced_message' | 'reactions' | 'poll' | 'thread' | 'saved' | 'nonce'
> & {poll_question: string | null};

export interface SnapshotChannelRef {
	id: string;
	name: string | null;
	type: number;
}

interface SnapshotUser {
	id: string;
	username: string;
	global_name: string | null;
}

export interface SnapshotOrigin {
	kind: 'guild' | 'dm' | 'group_dm';
	guild: {id: string; name: string} | null;
	channel: SnapshotChannelRef;
	thread_parent: SnapshotChannelRef | null;
	recipients: Array<SnapshotUser> | null;
	age_restricted: boolean;
}

interface SnapshotRole {
	id: string;
	name: string;
	color: number;
}

export interface SavedMessageSnapshot {
	v: 1;
	source: 'save' | 'backfill';
	message: SnapshotMessage;
	roles: Array<SnapshotRole>;
	origin: SnapshotOrigin;
	embeds_truncated?: true;
}

function frozenAttachment(attachment: MessageAttachmentResponse): MessageAttachmentResponse {
	const {
		url: _url,
		proxy_url: _proxy,
		content_hash: _hash,
		expires_at: _expires,
		expired: _expired,
		...rest
	} = attachment;
	return rest;
}

function frozenEmbed<T extends MessageEmbedChildResponse>(embed: T): T {
	const media = (value: T['image']) => {
		if (!value) return value;
		const {proxy_url: _proxy, content_hash: _hash, ...rest} = value;
		return rest;
	};
	const next: T = {
		...embed,
		html: null,
		image: media(embed.image),
		thumbnail: media(embed.thumbnail),
		video: media(embed.video),
		audio: media(embed.audio),
		author: embed.author ? {...embed.author, proxy_icon_url: null} : embed.author,
		footer: embed.footer ? {...embed.footer, proxy_icon_url: null} : embed.footer,
	};
	return next;
}

function frozenEmbeds(embeds: Array<MessageEmbedResponse> | null | undefined): Array<MessageEmbedResponse> {
	return (embeds ?? []).map((embed) => ({
		...frozenEmbed(embed),
		children: embed.children ? embed.children.map(frozenEmbed) : embed.children,
	}));
}

export function freezeMessage(message: MessageResponse): SnapshotMessage {
	const {
		referenced_message: _referenced,
		reactions: _reactions,
		poll,
		thread: _thread,
		saved: _saved,
		nonce: _nonce,
		...rest
	} = message;
	return {
		...rest,
		poll_question: poll?.question.text ?? null,
		pinned: false,
		attachments: (message.attachments ?? []).map(frozenAttachment),
		embeds: frozenEmbeds(message.embeds),
		message_snapshots: (message.message_snapshots ?? []).map((snapshot) => ({
			...snapshot,
			attachments: (snapshot.attachments ?? []).map(frozenAttachment),
			embeds: frozenEmbeds(snapshot.embeds),
		})),
	};
}

export function encodeSnapshot(snapshot: SavedMessageSnapshot): string {
	const encoded = JSON.stringify(snapshot);
	if (Buffer.byteLength(encoded) <= SNAPSHOT_MAX_BYTES) return encoded;
	const trimmed: SavedMessageSnapshot = {
		...snapshot,
		message: {
			...snapshot.message,
			embeds: [],
			message_snapshots: (snapshot.message.message_snapshots ?? []).map((forward) => ({...forward, embeds: []})),
		},
		embeds_truncated: true,
	};
	return JSON.stringify(trimmed);
}

export function decodeSnapshot(raw: string): SavedMessageSnapshot | null {
	try {
		const parsed = JSON.parse(raw) as SavedMessageSnapshot;
		if (parsed?.v !== 1 || !parsed.message) return null;
		const {poll, ...message} = parsed.message as SnapshotMessage & {poll?: MessagePollResponse | null};
		return {...parsed, message: {...message, poll_question: message.poll_question ?? poll?.question.text ?? null}};
	} catch {
		return null;
	}
}

function sameEmbed(frozen: MessageEmbedResponse, live: MessageEmbedResponse | undefined): boolean {
	if (!live) return false;
	return JSON.stringify(frozenEmbeds([live])[0]) === JSON.stringify(frozen);
}

function embedWithoutMedia<T extends MessageEmbedChildResponse>(embed: T): T {
	return {
		...embed,
		html: null,
		image: null,
		thumbnail: null,
		video: null,
		audio: null,
		author: embed.author ? {...embed.author, icon_url: null, proxy_icon_url: null} : embed.author,
		footer: embed.footer ? {...embed.footer, icon_url: null, proxy_icon_url: null} : embed.footer,
	};
}

function presentEmbeds(
	frozen: Array<MessageEmbedResponse> | null | undefined,
	live: Array<MessageEmbedResponse> | null | undefined,
): Array<MessageEmbedResponse> {
	return (frozen ?? []).map((embed, index) => {
		const current = live?.[index];
		if (current && sameEmbed(embed, current)) return current;
		return {...embedWithoutMedia(embed), children: embed.children ? embed.children.map(embedWithoutMedia) : null};
	});
}

function presentAttachments(
	frozen: Array<MessageAttachmentResponse> | null | undefined,
	live: Array<MessageAttachmentResponse> | null | undefined,
): Array<MessageAttachmentResponse> {
	const liveById = new Map((live ?? []).map((attachment) => [attachment.id, attachment]));
	return (frozen ?? []).map((attachment) => {
		const current = liveById.get(attachment.id);
		if (!current) return attachment;
		return {
			...attachment,
			url: current.url,
			proxy_url: current.proxy_url,
			expires_at: current.expires_at,
			expired: current.expired,
		};
	});
}

function presentUsers(
	frozen: Array<UserPartialResponse>,
	live: Array<UserPartialResponse> | null | undefined,
): Array<UserPartialResponse> {
	const liveById = new Map((live ?? []).map((user) => [user.id, user]));
	return frozen.map((user) => liveById.get(user.id) ?? user);
}

export function presentMessage(
	snapshot: SavedMessageSnapshot,
	live: MessageResponse | null,
	contentHidden: boolean,
): SnapshotMessage {
	const frozen = snapshot.message;
	if (contentHidden) {
		return {
			...frozen,
			content: '',
			poll_question: null,
			attachments: [],
			embeds: [],
			stickers: [],
			message_snapshots: [],
		};
	}
	if (!live) {
		return {
			...frozen,
			embeds: presentEmbeds(frozen.embeds, null),
			message_snapshots: (frozen.message_snapshots ?? []).map((forward) => ({
				...forward,
				embeds: presentEmbeds(forward.embeds, null),
			})),
		};
	}
	return {
		...frozen,
		author: live.author.id === frozen.author.id ? live.author : frozen.author,
		mentions: presentUsers(frozen.mentions, live.mentions),
		users: frozen.users ? presentUsers(frozen.users, live.users) : frozen.users,
		attachments: presentAttachments(frozen.attachments, live.attachments),
		embeds: presentEmbeds(frozen.embeds, live.embeds),
		message_snapshots: (frozen.message_snapshots ?? []).map((forward, index) => ({
			...forward,
			attachments: presentAttachments(forward.attachments, live.message_snapshots?.[index]?.attachments),
			embeds: presentEmbeds(forward.embeds, live.message_snapshots?.[index]?.embeds),
		})),
	};
}

export function snapshotSearchText(snapshot: SavedMessageSnapshot): {
	content: string;
	embedText: string;
	mentionNames: string;
	filenames: Array<string>;
} {
	const message = snapshot.message;
	const forwards = message.message_snapshots ?? [];
	const embeds = [...(message.embeds ?? []), ...forwards.flatMap((forward) => forward.embeds ?? [])];
	const embedText = embeds
		.flatMap((embed) => [
			embed.title,
			embed.description,
			embed.author?.name,
			embed.footer?.text,
			...(embed.fields ?? []).flatMap((field) => [field.name, field.value]),
		])
		.filter((part): part is string => typeof part === 'string' && part.length > 0)
		.join('\n');
	const mentionNames = [
		...message.mentions.flatMap((user) => [user.username, user.global_name]),
		...snapshot.roles.map((role) => role.name),
		...(message.mention_channels ?? []).map((channel) => channel.name),
	]
		.filter((part): part is string => typeof part === 'string' && part.length > 0)
		.join(' ');
	return {
		content: [message.content, message.poll_question ?? '', ...forwards.map((forward) => forward.content ?? '')]
			.filter(Boolean)
			.join('\n'),
		embedText,
		mentionNames,
		filenames: [...(message.attachments ?? []), ...forwards.flatMap((forward) => forward.attachments ?? [])].map(
			(attachment) => attachment.filename,
		),
	};
}
