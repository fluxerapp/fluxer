// SPDX-License-Identifier: AGPL-3.0-or-later

import * as GiftCommands from '@app/features/gift/commands/GiftCommands';
import * as PremiumModalCommands from '@app/features/premium/commands/PremiumModalCommands';

export async function openChatGift(channelId: string | undefined): Promise<void> {
	const gifts = await GiftCommands.fetchUserGifts().catch(() => []);
	if (gifts.some((gift) => gift.state === 'held' || gift.state === 'expired')) {
		GiftCommands.openSendModal({channelId, showBuyMore: true});
		return;
	}
	PremiumModalCommands.open({defaultGiftMode: true, giftChannelId: channelId});
}
