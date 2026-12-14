// SPDX-License-Identifier: AGPL-3.0-or-later

import {isAttachmentDecayReconcileRunning} from '@app/api/attachment/AttachmentDecayReconcileRun';
import {AttachmentDecayRepository} from '@app/api/attachment/AttachmentDecayRepository';
import {channelIdToUserId} from '@app/api/BrandedTypes';
import {makeAttachmentCdnKey, makeAttachmentCdnUrl} from '@app/api/channel/services/message/MessageHelpers';
import {FAVORITE_COPY_DECAY_STATUS} from '@app/api/favorites/FavoritesCopyDecay';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import {Logger} from '@app/api/Logger';
import {getExpiryBucket} from '@app/api/utils/AttachmentDecay';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';

const BUCKET_LOOKBACK_DAYS = 3;
const FETCH_LIMIT = 200;
const FAVORITE_RETRY_MS = ms('1 hour');

export async function processExpiredAttachments(now = new Date()): Promise<void> {
	const {assetDeletionQueue, instanceConfigRepository, kvClient} = getWorkerDependencies();
	const attachmentDecay = await instanceConfigRepository.getEffectiveAttachmentDecayConfig();
	if (!attachmentDecay.enabled) {
		Logger.info('Attachment decay disabled; skipping expireAttachments task');
		return;
	}
	if (await isAttachmentDecayReconcileRunning(kvClient)) {
		Logger.info('Attachment decay reconcile in progress; skipping expireAttachments task');
		return;
	}
	const repo = new AttachmentDecayRepository();
	let totalQueued = 0;
	let totalDeletedRows = 0;
	for (let offset = 0; offset <= BUCKET_LOOKBACK_DAYS; offset++) {
		const bucketDate = new Date(Date.UTC(now.getUTCFullYear(), now.getUTCMonth(), now.getUTCDate() - offset));
		const bucket = getExpiryBucket(bucketDate);
		while (true) {
			const expired = await repo.fetchExpiredByBucket(bucket, now, FETCH_LIMIT);
			if (expired.length === 0) break;
			for (const row of expired) {
				const metadata = await repo.fetchById(row.attachment_id);
				if (!metadata) {
					await repo.deleteExpiryRecord({
						expiry_bucket: row.expiry_bucket,
						expires_at: row.expires_at,
						attachment_id: row.attachment_id,
					});
					totalDeletedRows++;
					continue;
				}
				if (metadata.expires_at > row.expires_at) {
					await repo.deleteExpiryRecord({
						expiry_bucket: row.expiry_bucket,
						expires_at: row.expires_at,
						attachment_id: row.attachment_id,
					});
					totalDeletedRows++;
					continue;
				}
				const s3Key = makeAttachmentCdnKey(metadata.channel_id, metadata.attachment_id, metadata.filename);
				const cdnUrl = makeAttachmentCdnUrl(metadata.channel_id, metadata.attachment_id, metadata.filename);
				await assetDeletionQueue.queueDeletion({
					s3Key,
					cdnUrl,
					reason: 'attachment-decay-expired',
				});
				if (metadata.status === FAVORITE_COPY_DECAY_STATUS) {
					const settled = await getFavorites()
						.service.expireStoredCopy(channelIdToUserId(metadata.channel_id), metadata.attachment_id)
						.then(() => true)
						.catch((error: unknown) => {
							Logger.error(
								{error, attachmentId: metadata.attachment_id.toString()},
								'Failed to expire a favorite copy',
							);
							return false;
						});
					if (!settled) {
						const retryAt = new Date(now.getTime() + FAVORITE_RETRY_MS);
						await repo.upsert({...metadata, expires_at: retryAt, expiry_bucket: getExpiryBucket(retryAt)});
					}
				}
				await repo.deleteExpiryRecord({
					expiry_bucket: row.expiry_bucket,
					expires_at: row.expires_at,
					attachment_id: row.attachment_id,
				});
				totalQueued++;
				totalDeletedRows++;
			}
		}
	}
	Logger.info(
		{
			queuedForDeletion: totalQueued,
			expiryRowsRemoved: totalDeletedRows,
			lookbackDays: BUCKET_LOOKBACK_DAYS,
		},
		'Processed attachment decay expiry buckets',
	);
}

const expireAttachments: WorkerTaskHandler = async () => {
	await processExpiredAttachments();
};

export default expireAttachments;
