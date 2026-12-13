// SPDX-License-Identifier: AGPL-3.0-or-later

export type ContentRefSpan = [number, number] | null;

export type MentionRefKind = 'User' | 'Role' | 'Channel' | 'Everyone' | 'Here';

export type TimestampRefStyle =
	| 'ShortTime'
	| 'LongTime'
	| 'ShortDate'
	| 'LongDate'
	| 'ShortDateTime'
	| 'LongDateTime'
	| 'ShortDateShortTime'
	| 'ShortDateMediumTime'
	| 'RelativeTime';

export interface MentionRefs {
	users: Array<string>;
	roles: Array<string>;
	channels: Array<string>;
	everyone: boolean;
	here: boolean;
}

export interface MentionRef {
	kind: MentionRefKind;
	id: string | null;
	in_spoiler: boolean;
	span: ContentRefSpan;
}

export interface LinkRef {
	url: string;
	raw_url: string;
	source: string;
	text_plain: string | null;
	escaped: boolean;
	in_spoiler: boolean;
	span: ContentRefSpan;
}

export interface CustomEmojiRef {
	name: string;
	id: string;
	animated: boolean;
	in_spoiler: boolean;
	span: ContentRefSpan;
}

export interface StandardEmojiRef {
	name: string;
	surrogate: string;
	span: ContentRefSpan;
}

export interface TimestampRef {
	timestamp: number;
	style: TimestampRefStyle;
	span: ContentRefSpan;
}

export interface ContentRefs {
	mentions: MentionRefs;
	mention_tokens: Array<MentionRef>;
	links: Array<LinkRef>;
	custom_emoji: Array<CustomEmojiRef>;
	standard_emoji: Array<StandardEmojiRef>;
	timestamps: Array<TimestampRef>;
}
