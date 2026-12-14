// SPDX-License-Identifier: AGPL-3.0-or-later

import {AttachmentDecayRepository} from '@app/api/attachment/AttachmentDecayRepository';
import {buildDecayRules, resolveDefaultAttachmentDecayConfig} from '@app/api/attachment/AttachmentDecayService';
import {createMessageID, userIdToChannelId} from '@app/api/BrandedTypes';
import type {FavoriteItemRow} from '@app/api/database/types/FavoritesTypes';
import {hasStoredFile} from '@app/api/favorites/FavoriteItem';
import {favoritesIsTruth} from '@app/api/favorites/FavoritesConfig';
import type {InstanceAttachmentDecayEffectiveConfig} from '@app/api/instance/InstanceConfigRepository';
import {
	computeCost,
	computeDecay,
	extendExpiry,
	getExpiryBucket,
	maybeRenewExpiry,
} from '@app/api/utils/AttachmentDecay';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import {ms} from 'itty-time';

export const FAVORITE_COPY_DECAY_STATUS = 'favorite';
const FAVORITE_COPY_GRACE_DAYS = 30;

export function favoriteCopyGraceFloor(now = new Date()): Date {
	return new Date(now.getTime() + FAVORITE_COPY_GRACE_DAYS * ms('1 day'));
}

function copySize(row: FavoriteItemRow): bigint {
	return row.stored_size ?? row.size ?? 0n;
}

export class FavoritesCopyDecay {
	constructor(
		private readonly repo = new AttachmentDecayRepository(),
		private readonly resolveConfig: () => Promise<InstanceAttachmentDecayEffectiveConfig> = resolveDefaultAttachmentDecayConfig,
	) {}

	async track(row: FavoriteItemRow, floor: Date | null = null): Promise<Date | null> {
		if (!hasStoredFile(row) || !favoritesIsTruth()) return null;
		const config = await this.resolveConfig();
		if (!config.enabled) return null;
		const uploadedAt = snowflakeToDate(BigInt(row.stored_attachment_id!));
		const decay = computeDecay({sizeBytes: copySize(row), uploadedAt, rules: buildDecayRules(config)});
		if (!decay) return null;
		const expiresAt = extendExpiry(floor, decay.expiresAt);
		await this.write(row, uploadedAt, expiresAt, uploadedAt);
		return expiresAt;
	}

	async renew(row: FavoriteItemRow, now = new Date()): Promise<Date | null> {
		if (!hasStoredFile(row) || row.stored_expires_at === null) return null;
		if (row.stored_expires_at.getTime() <= now.getTime()) return null;
		const config = await this.resolveConfig();
		if (!config.enabled) return null;
		const renewed = maybeRenewExpiry({
			currentExpiry: row.stored_expires_at,
			now,
			thresholdDays: config.renew_threshold_days,
			windowDays: config.renew_window_days,
		});
		if (!renewed) return null;
		await this.write(row, snowflakeToDate(BigInt(row.stored_attachment_id!)), renewed, now);
		return renewed;
	}

	async forget(row: FavoriteItemRow): Promise<void> {
		if (!hasStoredFile(row) || row.stored_expires_at === null) return;
		await this.repo.deleteRecords({
			expiry_bucket: getExpiryBucket(row.stored_expires_at),
			expires_at: row.stored_expires_at,
			attachment_id: row.stored_attachment_id!,
		});
	}

	private async write(row: FavoriteItemRow, uploadedAt: Date, expiresAt: Date, accessedAt: Date): Promise<void> {
		const lifetimeDays = Math.round((expiresAt.getTime() - uploadedAt.getTime()) / ms('1 day'));
		await this.repo.upsert({
			attachment_id: row.stored_attachment_id!,
			channel_id: userIdToChannelId(row.user_id),
			message_id: createMessageID(BigInt(row.item_id)),
			filename: row.stored_filename!,
			size_bytes: copySize(row),
			uploaded_at: uploadedAt,
			expires_at: expiresAt,
			last_accessed_at: accessedAt,
			cost: computeCost({sizeBytes: copySize(row), lifetimeDays}),
			lifetime_days: lifetimeDays,
			status: FAVORITE_COPY_DECAY_STATUS,
			expiry_bucket: getExpiryBucket(expiresAt),
		});
	}
}
