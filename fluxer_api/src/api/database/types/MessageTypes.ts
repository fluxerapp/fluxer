// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	AttachmentID,
	ChannelID,
	EmojiID,
	GuildID,
	MessageID,
	RoleID,
	StickerID,
	UserID,
	WebhookID,
} from '@app/api/BrandedTypes';

export interface MessageAttachment {
	attachment_id: AttachmentID;
	filename: string;
	size: bigint;
	title: string | null;
	description: string | null;
	width: number | null;
	height: number | null;
	content_type: string;
	content_hash: string | null;
	placeholder: string | null;
	flags: number;
	duration: number | null;
	nsfw: boolean | null;
	waveform: string | null;
}

export interface MessageEmbedAuthor {
	name: string | null;
	url: string | null;
	icon_url: string | null;
}

export interface MessageEmbedProvider {
	name: string | null;
	url: string | null;
}

export interface MessageEmbedFooter {
	text: string | null;
	icon_url: string | null;
}

export interface MessageEmbedMedia {
	url: string | null;
	width: number | null;
	height: number | null;
	description: string | null;
	content_type: string | null;
	content_hash: string | null;
	placeholder: string | null;
	flags: number;
	duration: number | null;
}

export interface MessageEmbedField {
	name: string | null;
	value: string | null;
	inline: boolean;
}

interface MessageEmbedBase {
	type: string | null;
	title: string | null;
	description: string | null;
	url: string | null;
	timestamp: Date | null;
	color: number | null;
	author: MessageEmbedAuthor | null;
	provider: MessageEmbedProvider | null;
	thumbnail: MessageEmbedMedia | null;
	image: MessageEmbedMedia | null;
	video: MessageEmbedMedia | null;
	audio?: MessageEmbedMedia | null;
	footer: MessageEmbedFooter | null;
	fields: Array<MessageEmbedField> | null;
	html?: string | null;
	html_width?: number | null;
	html_height?: number | null;
	nsfw: boolean | null;
}

export interface MessageEmbedChild extends MessageEmbedBase {}

export interface MessageEmbed extends MessageEmbedBase {
	children?: Array<MessageEmbedChild> | null;
}

export interface MessageStickerItem {
	sticker_id: StickerID;
	name: string;
	animated?: boolean;
}

export interface MessageReference {
	channel_id: ChannelID;
	message_id: MessageID | null;
	guild_id: GuildID | null;
	type: number;
}

export interface MessageSnapshot {
	content: string | null;
	timestamp: Date;
	edited_timestamp: Date | null;
	mention_users: Set<UserID> | null;
	mention_roles: Set<RoleID> | null;
	mention_channels: Set<ChannelID> | null;
	attachments: Array<MessageAttachment> | null;
	embeds: Array<MessageEmbed> | null;
	sticker_items: Array<MessageStickerItem> | null;
	type: number;
	flags: number;
}

export interface MessagePollEmoji {
	id: EmojiID | null;
	name: string | null;
	animated: boolean | null;
}

interface MessagePollMedia {
	text: string | null;
	emoji: MessagePollEmoji | null;
}

interface MessagePollAnswer {
	answer_id: number;
	poll_media: MessagePollMedia | null;
}

export interface MessagePoll {
	question: MessagePollMedia | null;
	answers: Array<MessagePollAnswer> | null;
	expiry: Date | null;
	allow_multiselect: boolean | null;
	anonymous_voting: boolean | null;
	moderators_see_votes: boolean | null;
	results_visibility: number | null;
	layout_type: number | null;
}

export interface MessageCall {
	participant_ids: Set<UserID> | null;
	ended_timestamp: Date | null;
}

export interface MessageRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	author_id: UserID | null;
	type: number;
	webhook_id: WebhookID | null;
	webhook_name: string | null;
	webhook_avatar_hash: string | null;
	content: string | null;
	edited_timestamp: Date | null;
	pinned_timestamp: Date | null;
	flags: number;
	mention_everyone: boolean;
	mention_users: Set<UserID> | null;
	mention_roles: Set<RoleID> | null;
	mention_channels: Set<ChannelID> | null;
	attachments: Array<MessageAttachment> | null;
	embeds: Array<MessageEmbed> | null;
	poll: MessagePoll | null;
	sticker_items: Array<MessageStickerItem> | null;
	message_reference: MessageReference | null;
	message_snapshots: Array<MessageSnapshot> | null;
	call: MessageCall | null;
	has_reaction: boolean | null;
	version: number;
}

export const MESSAGE_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'author_id',
	'type',
	'webhook_id',
	'webhook_name',
	'webhook_avatar_hash',
	'content',
	'edited_timestamp',
	'pinned_timestamp',
	'flags',
	'mention_everyone',
	'mention_users',
	'mention_roles',
	'mention_channels',
	'attachments',
	'embeds',
	'poll',
	'sticker_items',
	'message_reference',
	'message_snapshots',
	'call',
	'has_reaction',
	'version',
] as const satisfies ReadonlyArray<keyof MessageRow>;

export interface ChannelPinRow {
	channel_id: ChannelID;
	message_id: MessageID;
	pinned_timestamp: Date;
}

export interface MessageReactionRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	user_id: UserID;
	emoji_id: EmojiID;
	emoji_name: string;
	emoji_animated: boolean;
	created_at: Date | null;
}

export interface AttachmentLookupRow {
	channel_id: ChannelID;
	attachment_id: AttachmentID;
	filename: string;
	message_id: MessageID;
}

export const ATTACHMENT_LOOKUP_COLUMNS = [
	'channel_id',
	'attachment_id',
	'filename',
	'message_id',
] as const satisfies ReadonlyArray<keyof AttachmentLookupRow>;
export const CHANNEL_PIN_COLUMNS = ['channel_id', 'message_id', 'pinned_timestamp'] as const satisfies ReadonlyArray<
	keyof ChannelPinRow
>;
export const MESSAGE_REACTION_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'user_id',
	'emoji_id',
	'emoji_name',
	'emoji_animated',
	'created_at',
] as const satisfies ReadonlyArray<keyof MessageReactionRow>;

export interface MessageReactionCountRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	cutoff: Date;
	emoji_id: EmojiID;
	emoji_name: string;
	delta: bigint;
}

export const MESSAGE_REACTION_COUNT_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'cutoff',
	'emoji_id',
	'emoji_name',
	'delta',
] as const satisfies ReadonlyArray<keyof MessageReactionCountRow>;

export interface MessageReactionCountStateRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	cutoff: Date;
	backfilled: boolean;
	base: Map<string, number> | null;
	removed: Set<string> | null;
	removed_version: number;
}

export const MESSAGE_REACTION_COUNT_STATE_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'cutoff',
	'backfilled',
	'base',
	'removed',
	'removed_version',
] as const satisfies ReadonlyArray<keyof MessageReactionCountStateRow>;

export interface MessageReactionEmojiRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	emoji_id: EmojiID;
	emoji_name: string;
	emoji_animated: boolean;
	first_reacted_at: Date;
}

export const MESSAGE_REACTION_EMOJI_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'emoji_id',
	'emoji_name',
	'emoji_animated',
	'first_reacted_at',
] as const satisfies ReadonlyArray<keyof MessageReactionEmojiRow>;

export interface MessagePollVoteRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	answer_id: number;
	user_id: UserID;
	created_at: Date | null;
}

export const MESSAGE_POLL_VOTE_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'answer_id',
	'user_id',
	'created_at',
] as const satisfies ReadonlyArray<keyof MessagePollVoteRow>;

export interface PollVoteByUserRow {
	user_id: UserID;
	channel_id: ChannelID;
	message_id: MessageID;
	guild_id: GuildID | null;
}

export const POLL_VOTE_BY_USER_COLUMNS = [
	'user_id',
	'channel_id',
	'message_id',
	'guild_id',
] as const satisfies ReadonlyArray<keyof PollVoteByUserRow>;

export interface MessagePollVoteCountRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	cutoff: Date;
	answer_id: number;
	delta: bigint;
}

export const MESSAGE_POLL_VOTE_COUNT_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'cutoff',
	'answer_id',
	'delta',
] as const satisfies ReadonlyArray<keyof MessagePollVoteCountRow>;

export interface MessagePollStateRow {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
	cutoff: Date;
	backfilled: boolean;
	base: Map<string, number> | null;
	removed: Set<string> | null;
	removed_version: number;
	finalized: boolean | null;
	final_counts: Map<number, number> | null;
	result_message_id: MessageID | null;
}

export const MESSAGE_POLL_STATE_COLUMNS = [
	'channel_id',
	'bucket',
	'message_id',
	'cutoff',
	'backfilled',
	'base',
	'removed',
	'removed_version',
	'finalized',
	'final_counts',
	'result_message_id',
] as const satisfies ReadonlyArray<keyof MessagePollStateRow>;

export interface PollExpiryRow {
	minute_bucket: number;
	expires_at: Date;
	message_id: MessageID;
	channel_id: ChannelID;
}

export const POLL_EXPIRY_COLUMNS = [
	'minute_bucket',
	'expires_at',
	'message_id',
	'channel_id',
] as const satisfies ReadonlyArray<keyof PollExpiryRow>;

export interface MessageByAuthorRow {
	author_id: UserID;
	channel_id: ChannelID;
	message_id: MessageID;
}

export const MESSAGE_BY_AUTHOR_COLUMNS = ['author_id', 'channel_id', 'message_id'] as const satisfies ReadonlyArray<
	keyof MessageByAuthorRow
>;

export interface ReplyByReferencedMessageRow {
	channel_id: ChannelID;
	referenced_message_id: MessageID;
	reply_id: MessageID;
}

export const REPLY_BY_REFERENCED_MESSAGE_COLUMNS = [
	'channel_id',
	'referenced_message_id',
	'reply_id',
] as const satisfies ReadonlyArray<keyof ReplyByReferencedMessageRow>;

export interface ChannelStateRow {
	channel_id: ChannelID;
	created_bucket: number;
	has_messages: boolean;
	last_message_id: MessageID | null;
	last_message_bucket: number | null;
	updated_at: Date;
}

export const CHANNEL_STATE_COLUMNS = [
	'channel_id',
	'created_bucket',
	'has_messages',
	'last_message_id',
	'last_message_bucket',
	'updated_at',
] as const satisfies ReadonlyArray<keyof ChannelStateRow>;

export interface ChannelMessageBucketRow {
	channel_id: ChannelID;
	bucket: number;
	updated_at: Date;
}

export const CHANNEL_MESSAGE_BUCKET_COLUMNS = ['channel_id', 'bucket', 'updated_at'] as const satisfies ReadonlyArray<
	keyof ChannelMessageBucketRow
>;

export interface ChannelEmptyBucketRow {
	channel_id: ChannelID;
	bucket: number;
	updated_at: Date;
}

export const CHANNEL_EMPTY_BUCKET_COLUMNS = ['channel_id', 'bucket', 'updated_at'] as const satisfies ReadonlyArray<
	keyof ChannelEmptyBucketRow
>;
