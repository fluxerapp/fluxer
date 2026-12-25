// SPDX-License-Identifier: AGPL-3.0-or-later

import type {EmojiID, GuildID, SoundboardSoundID, UserID} from '@app/api/BrandedTypes';
import type {GuildSoundboardSoundRow} from '@app/api/database/types/GuildTypes';

export class GuildSoundboardSound {
	readonly guildId: GuildID;
	readonly id: SoundboardSoundID;
	readonly name: string;
	readonly volume: number;
	readonly emojiId: EmojiID | null;
	readonly emojiName: string | null;
	readonly creatorId: UserID;
	readonly contentType: string;
	readonly sizeBytes: number;
	readonly durationMs: number;
	readonly version: number;

	constructor(row: GuildSoundboardSoundRow) {
		this.guildId = row.guild_id;
		this.id = row.sound_id;
		this.name = row.name;
		this.volume = row.volume;
		this.emojiId = row.emoji_id ?? null;
		this.emojiName = row.emoji_name ?? null;
		this.creatorId = row.creator_id;
		this.contentType = row.content_type;
		this.sizeBytes = row.size_bytes;
		this.durationMs = row.duration_ms;
		this.version = row.version;
	}

	toRow(): GuildSoundboardSoundRow {
		return {
			guild_id: this.guildId,
			sound_id: this.id,
			name: this.name,
			volume: this.volume,
			emoji_id: this.emojiId,
			emoji_name: this.emojiName,
			creator_id: this.creatorId,
			content_type: this.contentType,
			size_bytes: this.sizeBytes,
			duration_ms: this.durationMs,
			version: this.version,
		};
	}
}
