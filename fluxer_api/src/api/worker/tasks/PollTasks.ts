// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	createChannelID,
	createGuildID,
	createMessageID,
	createUserID,
	type GuildID,
	type UserID,
} from '@app/api/BrandedTypes';
import {type PollExpiryCursor, pollExpiryMinuteBucket} from '@app/api/channel/repositories/MessagePollRepository';
import {buildBroadcastMessageData} from '@app/api/channel/services/message/MessageGatewayDispatch';
import {finalizePollJobKey} from '@app/api/channel/services/message/MessagePollService';
import {Logger} from '@app/api/Logger';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {DeletionReasons} from '@fluxer/constants/src/Core';
import {MAX_POLL_DURATION_HOURS} from '@fluxer/constants/src/LimitConstants';
import {POLL_FINALIZE_GRACE_MS} from '@fluxer/constants/src/PollConstants';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const CURSOR_KEY = 'poll_expiry:scan_cursor';
const FIRST_RUN_LOOKBACK_MINUTES = (MAX_POLL_DURATION_HOURS + 48) * 60;
const SCAN_PAGE_ROWS = 200;
const SCAN_MAX_PAGES = 10;
const SCAN_MAX_BUCKETS = 2_000;
const OVERDUE_WARN_MS = 3_600_000;
const FINALIZE_RETRY_MS = 30_000;

const pollFinalizeOutcomes = registerCounter('fluxer_api_poll_finalize_total', 'Poll finalize job runs by outcome');
const pollExpiriesEnqueued = registerCounter(
	'fluxer_api_poll_expiries_enqueued_total',
	'Poll finalize jobs queued by the expiry scanner, split by whether the poll was more than an hour overdue',
);

const StoredCursor = z.object({
	bucket: z.number().int(),
	expires_at: z.number().int().nullable(),
	message_id: z.string().regex(/^\d+$/).nullable(),
});

interface ScanCursor {
	bucket: number;
	after: PollExpiryCursor | null;
}

const RemoveOpenPollVotesPayload = z.object({
	userId: z.string().regex(/^\d+$/),
	guildId: z.string().regex(/^\d+$/).nullable(),
	requestedAt: z.iso.datetime().optional(),
});

async function stillBarredFromVoting(userId: UserID, guildId: GuildID | null): Promise<boolean> {
	const {guildRepository, userRepository} = getWorkerDependencies();
	if (guildId !== null) {
		const ban = await guildRepository.getBan(guildId, userId);
		return ban !== null && (ban.expiresAt === null || ban.expiresAt.getTime() > Date.now());
	}
	const user = await userRepository.findUnique(userId);
	if (!user) return true;
	if ((user.flags & (UserFlags.SPAMMER | UserFlags.DELETED)) !== 0n) return true;
	return user.pendingDeletionAt !== null && user.deletionReasonCode === DeletionReasons.SPAM;
}

export const removeOpenPollVotes: WorkerTaskHandler = async (payload) => {
	const {userId, guildId, requestedAt} = RemoveOpenPollVotesPayload.parse(payload);
	const user = createUserID(BigInt(userId));
	const guild = guildId === null ? null : createGuildID(BigInt(guildId));
	if (!(await stillBarredFromVoting(user, guild))) {
		Logger.info({userId, guildId}, 'Skipped open poll vote removal, the user is no longer barred');
		return;
	}
	const {channelService} = getWorkerDependencies();
	const removed = await channelService.interactions.removeOpenPollVotes(
		user,
		guild,
		requestedAt === undefined ? null : new Date(requestedAt),
	);
	if (removed > 0) Logger.info({userId, guildId, removed}, 'Removed open poll votes');
};

const FinalizePollPayload = z.object({
	channelId: z.string(),
	messageId: z.string(),
	expiresAt: z.iso.datetime(),
});

export const finalizePoll: WorkerTaskHandler = async (payload, helpers) => {
	const {channelId, messageId, expiresAt} = FinalizePollPayload.parse(payload);
	const {channelService, channelRepository} = getWorkerDependencies();
	const channel = createChannelID(BigInt(channelId));
	const message = createMessageID(BigInt(messageId));
	const outcome = await channelService.messages.polls.finalize(channel, message, new Date(expiresAt));
	pollFinalizeOutcomes.inc(`outcome="${outcome}"`);
	if (outcome !== 'counts_pending' && outcome !== 'busy') return;
	if (outcome === 'counts_pending') {
		const [stored, channelRow] = await Promise.all([
			channelRepository.messages.getMessage(channel, message),
			channelRepository.channelData.findUnique(channel),
		]);
		if (stored && channelRow) await buildBroadcastMessageData({channel: channelRow, message: stored});
	}
	const retryAt = Date.now() + FINALIZE_RETRY_MS;
	await helpers.addJob(
		'finalizePoll',
		{channelId, messageId, expiresAt},
		{
			jobKey: `${finalizePollJobKey(messageId)}:${Math.floor(retryAt / FINALIZE_RETRY_MS)}`,
			runAt: new Date(retryAt),
			skipLedger: true,
		},
	);
};

function readCursor(stored: string | null, fallbackBucket: number): ScanCursor {
	if (stored === null) return {bucket: fallbackBucket, after: null};
	let decoded: unknown;
	try {
		decoded = JSON.parse(stored);
	} catch {
		return {bucket: fallbackBucket, after: null};
	}
	const parsed = StoredCursor.safeParse(decoded);
	if (!parsed.success) return {bucket: fallbackBucket, after: null};
	const {bucket, expires_at, message_id} = parsed.data;
	return {
		bucket,
		after:
			expires_at !== null && message_id !== null
				? {expiresAt: new Date(expires_at), messageId: createMessageID(BigInt(message_id))}
				: null,
	};
}

function writeCursor(cursor: ScanCursor): string {
	return JSON.stringify({
		bucket: cursor.bucket,
		expires_at: cursor.after?.expiresAt.getTime() ?? null,
		message_id: cursor.after?.messageId.toString() ?? null,
	});
}

export const scanPollExpiries: WorkerTaskHandler = async () => {
	const {channelRepository, channelService, kvClient} = getWorkerDependencies();
	const now = Date.now();
	const dueAt = new Date(now - POLL_FINALIZE_GRACE_MS);
	const dueBucket = pollExpiryMinuteBucket(dueAt);
	const stored = await kvClient.get(CURSOR_KEY);
	const start = readCursor(stored, dueBucket - FIRST_RUN_LOOKBACK_MINUTES);
	let {bucket, after} = start;
	let pages = 0;
	let buckets = 0;
	while (bucket <= dueBucket && pages < SCAN_MAX_PAGES && buckets < SCAN_MAX_BUCKETS) {
		const rows = await channelRepository.polls.listDueExpiries(bucket, dueAt, SCAN_PAGE_ROWS, after);
		await Promise.all(
			rows.map((row) => {
				const overdue = now - row.expires_at.getTime() > OVERDUE_WARN_MS;
				if (overdue) {
					Logger.warn(
						{messageId: row.message_id.toString(), expiresAt: row.expires_at.toISOString()},
						'Poll is more than an hour past its expiry and still not finalized',
					);
				}
				pollExpiriesEnqueued.inc(`overdue="${overdue}"`);
				return channelService.messages.polls.enqueueFinalize(row.channel_id, row.message_id, row.expires_at);
			}),
		);
		const last = rows[rows.length - 1];
		if (last) {
			pages += 1;
			after = {expiresAt: last.expires_at, messageId: last.message_id};
		}
		if (rows.length === SCAN_PAGE_ROWS) continue;
		if (bucket >= dueBucket) break;
		bucket += 1;
		after = null;
		buckets += 1;
	}
	const next = writeCursor({bucket, after});
	if (next !== stored) await kvClient.set(CURSOR_KEY, next);
};
