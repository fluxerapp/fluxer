// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import Authentication from '@app/features/auth/state/Authentication';
import styles from '@app/features/channel/components/ChannelReplyBar.module.css';
import wrapperStyles from '@app/features/channel/components/textarea/InputWrapper.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import Guilds from '@app/features/guild/state/Guilds';
import * as MessageCommands from '@app/features/messaging/commands/MessageCommands';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import {
	getMentionReplyRule,
	isReplyMentionPreferenceConflict,
	resolveMentionReplyPreference,
} from '@app/features/notification/utils/MentionReplyPreferenceUtils';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {MentionReplyPreferences} from '@fluxer/constants/src/UserConstants';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {AtIcon, LockSimpleIcon, XCircleIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useId} from 'react';

const OVERRIDE_MENTION_PREFERENCE_DESCRIPTOR = msg({
	message: 'Override mention preference?',
	comment:
		'Title of the confirmation alert shown when sending a reply against the recipient mention-on-reply preference.',
});
const PREFERS_TO_BE_MENTIONED_ON_REPLIES_SEND_WITHOUT_DESCRIPTOR = msg({
	message: '{authorNickname} prefers to be @mentioned on replies. Send without the mention anyway?',
	comment:
		'Confirmation body when the recipient prefers @mentions on replies but the user disabled it. authorNickname is the recipient display name. The @ character is literal.',
});
const PREFERS_REPLIES_WITHOUT_AN_MENTION_SEND_WITH_THE_DESCRIPTOR = msg({
	message: '{authorNickname} prefers replies without an @mention. Send with the mention anyway?',
	comment:
		'Confirmation body when the recipient prefers no @mention on replies but the user enabled it. authorNickname is the recipient display name. The @ character is literal.',
});
const IGNORE_MENTION_PREFERENCE_DESCRIPTOR = msg({
	message: 'Ignore preference',
	comment: 'Confirm button label on the override-mention-preference alert.',
});
const CLICK_TO_DISABLE_PINGING_THE_USER_YOU_RE_DESCRIPTOR = msg({
	message: "Click to disable pinging the user you're replying to.",
	comment: 'Tooltip on the reply bar mention toggle when mention-on-reply is currently on.',
});
const CLICK_TO_ENABLE_PINGING_THE_USER_YOU_RE_DESCRIPTOR = msg({
	message: "Click to enable pinging the user you're replying to.",
	comment: 'Tooltip on the reply bar mention toggle when mention-on-reply is currently off.',
});
const PREFERENCE_TOOLTIP_DESCRIPTORS = {
	[MentionReplyPreferences.PREFER_MENTION]: msg({
		message: '{authorNickname} wants to be @mentioned on replies.',
		comment:
			'Tooltip line and screen reader text on the reply bar mention toggle. The person you are replying to asked for an @mention on replies and you are warned before turning it off. authorNickname is their display name. The @ character is literal.',
	}),
	[MentionReplyPreferences.PREFER_NO_MENTION]: msg({
		message: "{authorNickname} doesn't want to be @mentioned on replies.",
		comment:
			'Tooltip line and screen reader text on the reply bar mention toggle. The person you are replying to asked for no @mention on replies and you are warned before turning it on. authorNickname is their display name. The @ character is literal.',
	}),
	[MentionReplyPreferences.PREFER_MENTION_NO_WARNING]: msg({
		message: '{authorNickname} prefers to be @mentioned on replies but is fine if you turn it off.',
		comment:
			'Tooltip line and screen reader text on the reply bar mention toggle. The person you are replying to likes an @mention on replies, and turning it off shows no warning. authorNickname is their display name. The @ character is literal.',
	}),
	[MentionReplyPreferences.PREFER_NO_MENTION_NO_WARNING]: msg({
		message: '{authorNickname} prefers replies without an @mention but is fine if you turn it on.',
		comment:
			'Tooltip line and screen reader text on the reply bar mention toggle. The person you are replying to likes replies without an @mention, and turning it on shows no warning. authorNickname is their display name. The @ character is literal.',
	}),
};
const CONFIRM_BEFORE_TURNING_OFF_DESCRIPTOR = msg({
	message: "You'll be asked to confirm before turning it off.",
	comment:
		'Tooltip line on the reply bar mention toggle, shown under a line saying the person you are replying to wants an @mention. "it" is the @mention.',
});
const CONFIRM_BEFORE_TURNING_ON_DESCRIPTOR = msg({
	message: "You'll be asked to confirm before turning it on.",
	comment:
		'Tooltip line on the reply bar mention toggle, shown under a line saying the person you are replying to doesn\'t want an @mention. "it" is the @mention.',
});
const MENTION_REPLIED_USER_DESCRIPTOR = msg({
	message: "Mention the user you're replying to",
	comment: 'Label next to the mention toggle in the reply bar.',
});
const ON_DESCRIPTOR = msg({
	message: 'On',
	comment: 'On state suffix appended to the reply bar mention toggle label.',
});
const OFF_DESCRIPTOR = msg({
	message: 'Off',
	comment: 'Off state suffix appended to the reply bar mention toggle label.',
});
const CANCEL_REPLY_DESCRIPTOR = msg({
	message: 'Cancel reply',
	comment: 'Accessible label and tooltip for the cancel-reply button in the reply bar.',
});
const JUMP_TO_REPLIED_MESSAGE_FROM_DESCRIPTOR = msg({
	message: 'Jump to the message from {authorNickname}',
	comment: 'Accessible label for the reply bar target button. Preserve {authorNickname}; it is inserted by code.',
});

interface ReplyBarProps {
	replyingMessageObject: Message;
	shouldReplyMention: boolean;
	setShouldReplyMention: (mentioning: boolean) => void;
	channel: Channel;
	descriptionId?: string;
}

export const ReplyBar = observer(function ReplyBar({
	replyingMessageObject,
	shouldReplyMention: initialShouldMention,
	setShouldReplyMention,
	channel,
	descriptionId,
}: ReplyBarProps) {
	const {i18n} = useLingui();
	const guild = Guilds.getGuild(channel.guildId ?? '');
	const currentUserId = Authentication.currentUserId;
	const isOwnMessage = replyingMessageObject.author.id === currentUserId;
	const isInGuild = channel.guildId != null;
	const isWebhook = replyingMessageObject.webhookId != null;
	const canMention = !isOwnMessage && isInGuild && !isWebhook;
	const shouldMention = initialShouldMention && canMention;
	const authorNickname = NicknameUtils.getNickname(replyingMessageObject.author, guild?.id);
	const handleStopReply = () => {
		MessageCommands.stopReply(channel.id);
	};
	const handleJumpToReplyTarget = () => {
		goToMessage(replyingMessageObject.channelId, replyingMessageObject.id);
	};
	const preferenceDescriptionId = useId();
	const preference = canMention
		? resolveMentionReplyPreference({authorId: replyingMessageObject.author.id, guildId: channel.guildId})
		: MentionReplyPreferences.NO_PREFERENCE;
	const rule = getMentionReplyRule(preference);
	const nextClickConflicts = isReplyMentionPreferenceConflict(!shouldMention, preference);
	const preferenceText =
		preference === MentionReplyPreferences.NO_PREFERENCE
			? null
			: i18n._(PREFERENCE_TOOLTIP_DESCRIPTORS[preference], {authorNickname});
	const confirmText = nextClickConflicts
		? i18n._(shouldMention ? CONFIRM_BEFORE_TURNING_OFF_DESCRIPTOR : CONFIRM_BEFORE_TURNING_ON_DESCRIPTOR)
		: null;
	const actionText = shouldMention
		? i18n._(CLICK_TO_DISABLE_PINGING_THE_USER_YOU_RE_DESCRIPTOR)
		: i18n._(CLICK_TO_ENABLE_PINGING_THE_USER_YOU_RE_DESCRIPTOR);
	const toggleMention = () => {
		const next = !shouldMention;
		if (nextClickConflicts) {
			ModalCommands.push(
				modal(() => (
					<ConfirmModal
						title={i18n._(OVERRIDE_MENTION_PREFERENCE_DESCRIPTOR)}
						description={
							rule.defaultMention
								? i18n._(PREFERS_TO_BE_MENTIONED_ON_REPLIES_SEND_WITHOUT_DESCRIPTOR, {authorNickname})
								: i18n._(PREFERS_REPLIES_WITHOUT_AN_MENTION_SEND_WITH_THE_DESCRIPTOR, {authorNickname})
						}
						primaryText={i18n._(IGNORE_MENTION_PREFERENCE_DESCRIPTOR)}
						onPrimary={() => setShouldReplyMention(next)}
						data-flx="channel.reply-bar.toggle-mention.confirm-modal"
					/>
				)),
			);
			return;
		}
		setShouldReplyMention(next);
	};
	return (
		<div
			className={clsx(
				wrapperStyles.box,
				wrapperStyles.wrapperSides,
				wrapperStyles.roundedTop,
				wrapperStyles.noBottomBorder,
			)}
			data-flx="channel.reply-bar.top-border"
		>
			<div
				className={clsx(wrapperStyles.barInner)}
				style={{gridTemplateColumns: '1fr auto'}}
				data-flx="channel.reply-bar.div"
			>
				<FocusRing offset={-2} data-flx="channel.reply-bar.reply-target.focus-ring">
					<button
						type="button"
						className={clsx(styles.text, styles.replyTargetButton)}
						onClick={handleJumpToReplyTarget}
						aria-label={i18n._(JUMP_TO_REPLIED_MESSAGE_FROM_DESCRIPTOR, {authorNickname})}
						data-flx="channel.reply-bar.reply-target.button"
					>
						<span id={descriptionId} data-flx="channel.reply-bar.description">
							<Trans>
								Replying to{' '}
								<span className={styles.authorName} data-flx="channel.reply-bar.author-name">
									{authorNickname}
								</span>
							</Trans>
						</span>
					</button>
				</FocusRing>
				<div className={styles.controls} data-flx="channel.reply-bar.controls">
					{canMention && (
						<Tooltip
							text={() => (
								<span className={styles.tooltipLines} data-flx="channel.reply-bar.tooltip-lines">
									{preferenceText && <span data-flx="channel.reply-bar.tooltip-preference">{preferenceText}</span>}
									{confirmText && <span data-flx="channel.reply-bar.tooltip-confirm">{confirmText}</span>}
									<span data-flx="channel.reply-bar.tooltip-action">{actionText}</span>
								</span>
							)}
							maxWidth="xl"
							data-flx="channel.reply-bar.tooltip"
						>
							<FocusRing
								offset={-2}
								aria-describedby={preferenceText ? preferenceDescriptionId : undefined}
								data-flx="channel.reply-bar.focus-ring"
							>
								<button
									type="button"
									className={clsx(
										styles.mentionToggle,
										shouldMention ? styles.mentionToggleOn : styles.mentionToggleOff,
									)}
									role="switch"
									aria-checked={shouldMention}
									aria-label={i18n._(MENTION_REPLIED_USER_DESCRIPTOR)}
									onClick={toggleMention}
									data-flx="channel.reply-bar.switch.toggle-mention"
								>
									<span className={styles.mentionIconWrap} data-flx="channel.reply-bar.mention-icon-wrap">
										<AtIcon weight="bold" className={styles.mentionIcon} data-flx="channel.reply-bar.mention-icon" />
										{rule.strict && (
											<LockSimpleIcon
												weight="fill"
												aria-hidden={true}
												className={clsx(
													styles.mentionLock,
													nextClickConflicts ? styles.mentionLockActive : styles.mentionLockOverridden,
												)}
												data-flx="channel.reply-bar.mention-lock"
											/>
										)}
									</span>
									<flx-i18n data-flx="channel.channel-reply-bar.reply-bar.flx-i18n">
										{shouldMention ? i18n._(ON_DESCRIPTOR) : i18n._(OFF_DESCRIPTOR)}
									</flx-i18n>
								</button>
							</FocusRing>
						</Tooltip>
					)}
					{preferenceText && (
						<span
							id={preferenceDescriptionId}
							className={styles.srOnly}
							data-flx="channel.reply-bar.preference-description"
						>
							{confirmText ? `${preferenceText} ${confirmText}` : preferenceText}
						</span>
					)}
					<FocusRing offset={-2} data-flx="channel.reply-bar.focus-ring--2">
						<button
							type="button"
							className={styles.closeButton}
							onClick={handleStopReply}
							aria-label={i18n._(CANCEL_REPLY_DESCRIPTOR)}
							data-flx="channel.reply-bar.close-button.stop-reply"
						>
							<XCircleIcon className={styles.closeIcon} data-flx="channel.reply-bar.close-icon" />
						</button>
					</FocusRing>
				</div>
			</div>
			<div className={wrapperStyles.separator} data-flx="channel.reply-bar.div--2" />
		</div>
	);
});
