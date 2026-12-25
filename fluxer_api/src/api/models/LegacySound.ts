// SPDX-License-Identifier: AGPL-3.0-or-later

import type {LegacySoundID, UserID} from '@app/api/BrandedTypes';
import type {LegacySoundRow, LegacySoundSelectionRow} from '@app/api/database/types/UserTypes';

export class LegacySound {
	readonly userId: UserID;
	readonly soundId: LegacySoundID;
	readonly name: string;
	readonly hash: string;
	readonly extension: string;
	readonly contentType: string;
	readonly durationMs: number;
	readonly sizeBytes: number;
	readonly createdAt: Date;
	readonly version: number;

	constructor(row: LegacySoundRow) {
		this.userId = row.user_id;
		this.soundId = row.sound_id;
		this.name = row.name;
		this.hash = row.hash;
		this.extension = row.extension;
		this.contentType = row.content_type;
		this.durationMs = row.duration_ms;
		this.sizeBytes = row.size_bytes;
		this.createdAt = row.created_at;
		this.version = row.version;
	}

	toRow(): LegacySoundRow {
		return {
			user_id: this.userId,
			sound_id: this.soundId,
			name: this.name,
			hash: this.hash,
			extension: this.extension,
			content_type: this.contentType,
			duration_ms: this.durationMs,
			size_bytes: this.sizeBytes,
			created_at: this.createdAt,
			version: this.version,
		};
	}
}

export class LegacySoundSelection {
	readonly userId: UserID;
	readonly scopeId: string;
	readonly soundId: LegacySoundID;

	constructor(row: LegacySoundSelectionRow) {
		this.userId = row.user_id;
		this.scopeId = row.scope_id;
		this.soundId = row.sound_id;
	}

	toRow(): LegacySoundSelectionRow {
		return {
			user_id: this.userId,
			scope_id: this.scopeId,
			sound_id: this.soundId,
		};
	}
}
