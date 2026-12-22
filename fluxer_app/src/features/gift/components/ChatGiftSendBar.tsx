// SPDX-License-Identifier: AGPL-3.0-or-later

import wrapperStyles from '@app/features/channel/components/textarea/InputWrapper.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import styles from '@app/features/gift/components/ChatGiftSendBar.module.css';
import {
	type ChatGiftSendOffer,
	dismissChatGiftSendOffer,
	sendChatGiftSendOffer,
} from '@app/features/gift/state/ChatGiftSend';
import {getGiftLengthText} from '@app/features/gift/utils/GiftUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {Button} from '@app/features/ui/button/Button';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {GiftIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';

const logger = new Logger('ChatGiftSendBar');

const SEND_GIFT_TO_PERSON_DESCRIPTOR = msg({
	message: '{count, plural, one {Send your {length} gift to {name}?} other {Send your # gifts to {name}?}}',
	comment:
		'Question in the bar above the message box after buying a gift from a direct message. count is how many gifts were bought, length is the gift length like 1 month, name is the display name of the other person.',
});
const SEND_GIFT_TO_CHANNEL_DESCRIPTOR = msg({
	message: '{count, plural, one {Send your {length} gift here?} other {Send your # gifts here?}}',
	comment:
		'Question in the bar above the message box after buying a gift from a group or community channel. count is how many gifts were bought, length is the gift length like 1 month.',
});
const SEND_DESCRIPTOR = msg({
	message: 'Send',
	comment: 'Button in the bar above the message box that sends the gift just bought into the conversation.',
});
const NOT_NOW_DESCRIPTOR = msg({
	message: 'Not now',
	comment: 'Button in the bar above the message box that hides the send gift question. The gift stays ready to send.',
});

interface ChatGiftSendBarProps {
	channel: Channel;
	offer: ChatGiftSendOffer;
}

export const ChatGiftSendBar = observer(({channel, offer}: ChatGiftSendBarProps) => {
	const {i18n} = useLingui();
	const [sending, setSending] = useState(false);
	const count = offer.codes.length;
	const length = getGiftLengthText(i18n, offer);
	const recipientId = channel.isDM() ? channel.getRecipientId() : undefined;
	const recipient = recipientId ? Users.getUser(recipientId) : undefined;
	const question = recipient
		? i18n._(SEND_GIFT_TO_PERSON_DESCRIPTOR, {count, length, name: NicknameUtils.getDisplayName(recipient)})
		: i18n._(SEND_GIFT_TO_CHANNEL_DESCRIPTOR, {count, length});
	const handleSend = async () => {
		setSending(true);
		try {
			await sendChatGiftSendOffer(channel.id);
		} catch (error) {
			logger.error('Failed to send gift from the chat bar', error);
		} finally {
			setSending(false);
		}
	};
	return (
		<div
			className={clsx(
				wrapperStyles.box,
				wrapperStyles.wrapperSides,
				wrapperStyles.roundedTop,
				wrapperStyles.noBottomBorder,
			)}
			data-flx="gift.chat-gift-send-bar.div"
		>
			<div className={clsx(wrapperStyles.barInner, styles.inner)} data-flx="gift.chat-gift-send-bar.inner">
				<div className={styles.lead} data-flx="gift.chat-gift-send-bar.lead">
					<GiftIcon className={styles.icon} aria-hidden="true" data-flx="gift.chat-gift-send-bar.icon" />
					<p className={styles.text} data-flx="gift.chat-gift-send-bar.text">
						{question}
					</p>
				</div>
				<div className={styles.actions} data-flx="gift.chat-gift-send-bar.actions">
					<Button
						variant="secondary"
						superCompact
						fitContent
						disabled={sending}
						onClick={() => dismissChatGiftSendOffer(channel.id)}
						data-flx="gift.chat-gift-send-bar.button.not-now"
					>
						{i18n._(NOT_NOW_DESCRIPTOR)}
					</Button>
					<Button
						variant="primary"
						superCompact
						fitContent
						submitting={sending}
						onClick={() => void handleSend()}
						data-flx="gift.chat-gift-send-bar.button.send"
					>
						{i18n._(SEND_DESCRIPTOR)}
					</Button>
				</div>
			</div>
			<div className={wrapperStyles.separator} data-flx="gift.chat-gift-send-bar.separator" />
		</div>
	);
});
