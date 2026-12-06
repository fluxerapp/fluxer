// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import Emoji from '@app/features/emoji/state/Emoji';
import Sticker from '@app/features/emoji/state/EmojiSticker';
import MemesPicker from '@app/features/emoji/state/MemesPicker';
import StickerPicker from '@app/features/emoji/state/StickerPicker';

type SentExpressions = Readonly<{
	content: string;
	stickerIds?: ReadonlyArray<string>;
	favoriteMemeId?: string;
}>;

export function recordSentExpressionUsage(channelId: string, sent: SentExpressions): void {
	Emoji.recordMessageEmojiUses(Channels.getChannel(channelId) ?? null, sent.content);
	for (const stickerId of sent.stickerIds ?? []) {
		const sticker = Sticker.getStickerById(stickerId);
		if (sticker) StickerPicker.recordStickerUse(sticker);
	}
	if (sent.favoriteMemeId) MemesPicker.recordMemeUse(sent.favoriteMemeId);
}

export function recordExpressionUsageWhenSent(
	channelId: string,
	sending: Promise<unknown>,
	sent: SentExpressions,
): void {
	void sending.then(
		(message) => {
			if (message != null) recordSentExpressionUsage(channelId, sent);
		},
		() => undefined,
	);
}
