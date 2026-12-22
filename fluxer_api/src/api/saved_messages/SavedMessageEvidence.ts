// SPDX-License-Identifier: AGPL-3.0-or-later

import type {IARMessageContextRow} from '@app/api/database/types/ReportTypes';
import type {SavedMessageSnapshot} from '@app/api/saved_messages/SavedMessageSnapshot';

export function snapshotContextRow(snapshot: SavedMessageSnapshot): IARMessageContextRow {
	const message = snapshot.message;
	return {
		message_id: BigInt(message.id),
		channel_id: BigInt(message.channel_id),
		author_id: BigInt(message.author.id),
		webhook_id: message.webhook_id ? BigInt(message.webhook_id) : null,
		author_username: message.author.username,
		author_discriminator: Number.parseInt(message.author.discriminator, 10) || 0,
		author_avatar_hash: null,
		content: message.content,
		timestamp: new Date(message.timestamp),
		edited_timestamp: message.edited_timestamp ? new Date(message.edited_timestamp) : null,
		type: message.type,
		flags: message.flags,
		mention_everyone: message.mention_everyone,
		mention_users: new Set(message.mentions.map((user) => BigInt(user.id))),
		mention_roles: new Set(message.mention_roles.map((id) => BigInt(id))),
		mention_channels: new Set((message.mention_channels ?? []).map((channel) => BigInt(channel.id))),
		attachments: null,
		embeds: null,
		sticker_items: null,
	};
}
