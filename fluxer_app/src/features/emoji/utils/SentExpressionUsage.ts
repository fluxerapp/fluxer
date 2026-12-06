// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import Emoji from '@app/features/emoji/state/Emoji';
import Sticker from '@app/features/emoji/state/EmojiSticker';
import MemesPicker from '@app/features/emoji/state/MemesPicker';
import StickerPicker from '@app/features/emoji/state/StickerPicker';
import Users from '@app/features/user/state/Users';

type SentExpressions = Readonly<{
	content: string;
	stickerIds?: ReadonlyArray<string>;
	favoriteMemeId?: string;
}>;

type UnsentExpressions = Readonly<{
	channelId: string;
	userId: string | null;
	sent: SentExpressions;
}>;

const MAX_UNSENT_EXPRESSIONS = 100;
const unsentByNonce = new Map<string, UnsentExpressions>();

function rememberUnsent(nonce: string, unsent: UnsentExpressions): void {
	unsentByNonce.delete(nonce);
	unsentByNonce.set(nonce, unsent);
	while (unsentByNonce.size > MAX_UNSENT_EXPRESSIONS) {
		const oldest = unsentByNonce.keys().next().value;
		if (oldest === undefined) break;
		unsentByNonce.delete(oldest);
	}
}

export function recordSentExpressionUsage(channelId: string, sent: SentExpressions): void {
	Emoji.recordMessageEmojiUses(Channels.getChannel(channelId) ?? null, sent.content);
	for (const stickerId of sent.stickerIds ?? []) {
		const sticker = Sticker.getStickerById(stickerId);
		if (sticker) StickerPicker.recordStickerUse(sticker);
	}
	if (sent.favoriteMemeId) MemesPicker.recordMemeUse(sent.favoriteMemeId);
}

function recordWhenSent(sending: Promise<unknown>, unsent: UnsentExpressions, nonce: string | undefined): void {
	const keepForRetry = (): void => {
		if (nonce) rememberUnsent(nonce, unsent);
	};
	void sending.then((message) => {
		if (message == null) {
			keepForRetry();
			return;
		}
		if (Users.currentUserId !== unsent.userId) return;
		recordSentExpressionUsage(unsent.channelId, unsent.sent);
	}, keepForRetry);
}

export function recordExpressionUsageWhenSent(
	channelId: string,
	sending: Promise<unknown>,
	sent: SentExpressions,
	nonce?: string,
): void {
	recordWhenSent(sending, {channelId, userId: Users.currentUserId, sent}, nonce);
}

export function recordRetriedExpressionUsageWhenSent(nonce: string, sending: Promise<unknown>): void {
	const unsent = unsentByNonce.get(nonce);
	if (!unsent) return;
	unsentByNonce.delete(nonce);
	recordWhenSent(sending, unsent, nonce);
}
