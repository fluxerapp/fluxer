// SPDX-License-Identifier: AGPL-3.0-or-later

import {showDmActionErrorModal} from '@app/features/app/components/alerts/DmActionErrorModal';
import {showGenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModalCommands';
import * as Modal from '@app/features/app/components/dialogs/Modal';
import * as PrivateChannelCommands from '@app/features/channel/commands/PrivateChannelCommands';
import Channels from '@app/features/channel/state/Channels';
import * as GiftCommands from '@app/features/gift/commands/GiftCommands';
import {
	GIFT_LINK_EXPIRY_SECONDS,
	type GiftBulkLinkResult,
	type GiftClaimRulesUpdate,
	type GiftLinkExpirySeconds,
	type GiftMetadata,
} from '@app/features/gift/commands/GiftCommands';
import {GiftQuantityStepper} from '@app/features/gift/components/GiftQuantityStepper';
import {GiftRecipientField} from '@app/features/gift/components/GiftRecipientField';
import styles from '@app/features/gift/components/GiftSendModal.module.css';
import {copyGiftLinks, downloadGiftLinks} from '@app/features/gift/utils/GiftLinkExport';
import {
	GIFT_NEW_LINK_MADE_DESCRIPTOR,
	GIFT_ONLY_WITHOUT_PREMIUM_DESCRIPTOR,
} from '@app/features/gift/utils/GiftMessageDescriptors';
import {getGiftDurationText, giftDurationKey, giftShareUrl} from '@app/features/gift/utils/GiftUtils';
import Guilds from '@app/features/guild/state/Guilds';
import {
	CANCEL_DESCRIPTOR,
	COPY_LINK_DESCRIPTOR,
	DONE_DESCRIPTOR,
	DOWNLOAD_DESCRIPTOR,
	NEVER_DESCRIPTOR,
	ONE_DAY_DURATION_DESCRIPTOR,
	ONE_HOUR_DURATION_DESCRIPTOR,
	SAVE_DESCRIPTOR,
	SEVEN_DAYS_DURATION_DESCRIPTOR,
	TRY_AGAIN_IN_A_MOMENT_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as MessageCommands from '@app/features/messaging/commands/MessageCommands';
import Permission from '@app/features/permissions/state/Permission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as PlutoniumPageCommands from '@app/features/premium/commands/PlutoniumPageCommands';
import {getPremiumProductName} from '@app/features/premium/utils/PremiumUtils';
import {Button} from '@app/features/ui/button/Button';
import {Checkbox} from '@app/features/ui/checkbox/Checkbox';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Combobox} from '@app/features/ui/components/form/FormCombobox';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Spinner} from '@app/features/ui/components/Spinner';
import Users from '@app/features/user/state/Users';
import {blockIfAccountLimited} from '@app/features/user/utils/AccountLimitUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GIFT_BULK_LINK_MAX_COUNT} from '@fluxer/schema/src/domains/premium/GiftCodeSchemas';
import * as SnowflakeUtils from '@fluxer/snowflake/src/SnowflakeUtils';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useCallback, useEffect, useMemo, useRef, useState} from 'react';

const SEND_GIFT_TITLE_DESCRIPTOR = msg({
	message: 'Send a gift',
	comment: 'Title of the dialog that sends a gift from the gift list to a person, a community or anyone with the link.',
});
const SEND_DURATION_TITLE_DESCRIPTOR = msg({
	message: 'Send {duration}',
	comment:
		'Title of the dialog that sends one gift when only one gift length is ready. duration is the gift length such as "1 month of Plutonium".',
});
const EDIT_GIFT_TITLE_DESCRIPTOR = msg({
	message: 'Edit gift',
	comment: 'Title of the dialog that changes who can claim a gift that was already sent.',
});
const GIFT_FIELD_DESCRIPTOR = msg({
	message: 'Gift',
	comment: 'Accessible label of the field in the send dialog that picks which gift length to send.',
});
const GIFT_READY_OPTION_DESCRIPTOR = msg({
	message: '{count, plural, one {{duration}, # ready} other {{duration}, # ready}}',
	comment:
		'Option in the send dialog for one gift length. duration is the gift length such as "1 month of Plutonium" and count is how many gifts of that length are waiting to be sent.',
});
const WHO_CAN_CLAIM_DESCRIPTOR = msg({
	message: 'Who can claim it',
	comment: 'Accessible label of the select in the send dialog that picks who can claim the gift.',
});
const SPECIFIC_PERSON_DESCRIPTOR = msg({
	message: 'A specific person',
	comment: 'Option in the send dialog. Only one chosen person can claim the gift.',
});
const COMMUNITY_MEMBERS_DESCRIPTOR = msg({
	message: 'Members of a community',
	comment: 'Option in the send dialog. Only members of one chosen community can claim the gift.',
});
const ANYONE_WITH_LINK_DESCRIPTOR = msg({
	message: 'Anyone with the link',
	comment: 'Option in the send dialog. Anyone who has the gift link can claim the gift.',
});
const PERSON_FIELD_DESCRIPTOR = msg({
	message: 'Person',
	comment: 'Accessible label of the field in the send dialog that picks the one person who can claim the gift.',
});
const COMMUNITY_FIELD_DESCRIPTOR = msg({
	message: 'Community',
	comment:
		'Accessible label of the field in the send dialog that picks the community whose members can claim the gift.',
});
const CHOOSE_COMMUNITY_DESCRIPTOR = msg({
	message: 'Choose a community',
	comment: 'Placeholder of the community picker in the gift send dialog.',
});
const ANYONE_NOTE_DESCRIPTOR = msg({
	message: 'Anyone who sees the link can claim it, even with a script.',
	comment:
		'One-line note in the gift send dialog when anyone with the link can claim the gift. A script is a program some people run to claim gifts automatically.',
});
const LINK_EXPIRES_DESCRIPTOR = msg({
	message: 'Link stops working',
	comment:
		'Label of the field in the gift send dialog that picks when the gift link stops working. The gift itself never expires.',
});
const KEEP_CURRENT_DESCRIPTOR = msg({
	message: 'Keep current',
	comment: 'Option in the gift link expiry field when editing a gift. Keeps the link and its current expiry.',
});
const THIRTY_DAYS_DESCRIPTOR = msg({
	message: '30 days',
	comment: 'Option in the gift link expiry field. The link stops working after 30 days.',
});
const POST_IN_CHANNEL_DESCRIPTOR = msg({
	message: 'Post in #{channelName}',
	comment: 'Button in the gift send dialog that posts the gift in the channel the dialog was opened from.',
});
const SEND_DESCRIPTOR = msg({
	message: 'Send',
	comment: 'Button in the gift send dialog that sends the gift in the direct message the dialog was opened from.',
});
const SEND_AS_DM_DESCRIPTOR = msg({
	message: 'Send as DM',
	comment: 'Button in the gift send dialog that sends the gift to the chosen person in a direct message.',
});
const SEND_ANOTHER_DESCRIPTOR = msg({
	message: 'Send another',
	comment: 'Button after a gift was sent. Keeps the same settings and clears the person to send the next gift.',
});
const BUY_MORE_DESCRIPTOR = msg({
	message: 'Buy more',
	comment:
		'Button in the gift send dialog that opens the gift purchase dialog with the gift length and count of the last purchase already chosen.',
});
const BUY_GIFT_DESCRIPTOR = msg({
	message: 'Buy a gift',
	comment: 'Button in the gift send dialog when there are no gifts ready to send. Opens the gift purchase dialog.',
});
const NO_GIFTS_READY_DESCRIPTOR = msg({
	message: 'You have no gifts ready to send.',
	comment: 'Shown in the gift send dialog when the buyer has no unsent gifts left.',
});
const GIFT_SENT_TITLE_DESCRIPTOR = msg({
	message: 'Gift sent',
	comment:
		'Title of the gift send dialog after the gift was posted in a channel or direct message. The gift link is shown under it.',
});
const GIFT_LINK_COPIED_TITLE_DESCRIPTOR = msg({
	message: 'Gift link copied',
	comment: 'Title of the gift send dialog after the gift link was copied. The gift link is shown under it.',
});
const GIFT_LINK_READY_TITLE_DESCRIPTOR = msg({
	message: 'Gift link ready',
	comment: 'Title of the gift send dialog when the gift link was made but posting or copying it failed.',
});
const GIFT_NOT_DELIVERED_DESCRIPTOR = msg({
	message: "The gift link is ready, but it couldn't be sent. Copy it and send it yourself.",
	comment: 'Shown in the gift send dialog when the gift link was made but posting or copying it failed.',
});
const COPY_DESCRIPTOR = msg({
	message: 'Copy',
	comment: 'Button next to a gift link that copies it.',
});
const GIFT_LINK_LABEL_DESCRIPTOR = msg({
	message: 'Gift link',
	comment: 'Accessible label of the field that shows a gift link.',
});
const GIFT_UPDATED_DESCRIPTOR = msg({
	message: 'Gift updated',
	comment: 'Toast after saving changes to who can claim a gift.',
});
const HOW_MANY_DESCRIPTOR = msg({
	message: 'How many',
	comment: 'Label of the field in the gift send dialog that sets how many gifts of one length to send at once.',
});
const MAKE_LINKS_DESCRIPTOR = msg({
	message: '{count, plural, one {Make # link} other {Make # links}}',
	comment: 'Button in the gift send dialog that makes one link for each of the chosen number of gifts.',
});
const LINKS_READY_TITLE_DESCRIPTOR = msg({
	message: '{count, plural, one {# link ready} other {# links ready}}',
	comment: 'Title of the gift send dialog after several gift links were made at once. The links are listed under it.',
});
const FEWER_READY_DESCRIPTOR = msg({
	message:
		'{requested, plural, one {You chose # gift, but fewer were ready.} other {You chose # gifts, but fewer were ready.}}',
	comment:
		'Shown under the list of new gift links when fewer gifts were ready to send than the number chosen, for example because some were sent from another device.',
});
const GIFT_LINKS_LABEL_DESCRIPTOR = msg({
	message: 'Gift links',
	comment: 'Accessible label of the field that lists several gift links, one per line.',
});
const COPY_LINKS_DESCRIPTOR = msg({
	message: 'Copy links',
	comment: 'Button that copies several gift links at once, one link per line.',
});
const COULDNT_POST_GIFT_DESCRIPTOR = msg({
	message: "Couldn't post the gift",
	comment: 'Title of the error shown when posting a gift link in a channel fails. The gift link still works.',
});

const logger = new Logger('GiftSendModal');

type ClaimTarget = 'person' | 'community' | 'anyone';
type ExpiryChoice = 'keep' | 'never' | `${GiftLinkExpirySeconds}`;
type Delivery = 'post' | 'dm' | 'copy' | 'save';

const EXPIRY_LABELS: Readonly<Record<GiftLinkExpirySeconds, MessageDescriptor>> = {
	3600: ONE_HOUR_DURATION_DESCRIPTOR,
	86400: ONE_DAY_DURATION_DESCRIPTOR,
	604800: SEVEN_DAYS_DURATION_DESCRIPTOR,
	2592000: THIRTY_DAYS_DESCRIPTOR,
};

export interface GiftSendModalProps {
	channelId?: string;
	giftCode?: string;
	recipientId?: string;
	showBuyMore?: boolean;
	purchased?: boolean;
	onChange?: () => void;
	bulk?: boolean;
}

function sentTitleDescriptor(delivery: Delivery, delivered: boolean): MessageDescriptor {
	if (!delivered) return GIFT_LINK_READY_TITLE_DESCRIPTOR;
	if (delivery === 'copy') return GIFT_LINK_COPIED_TITLE_DESCRIPTOR;
	return GIFT_SENT_TITLE_DESCRIPTOR;
}

function isReady(gift: GiftMetadata): boolean {
	return gift.state === 'held' || gift.state === 'expired';
}

function claimTargetOf(gift: GiftMetadata | null, fallback: ClaimTarget): ClaimTarget {
	if (!gift) return fallback;
	if (gift.rules.recipient) return 'person';
	if (gift.rules.guild) return 'community';
	return 'anyone';
}

function expirySeconds(choice: ExpiryChoice): GiftLinkExpirySeconds | null {
	if (choice === 'keep' || choice === 'never') return null;
	return Number(choice) as GiftLinkExpirySeconds;
}

export const GiftSendModal = observer(function GiftSendModal({
	channelId,
	giftCode,
	recipientId: initialRecipientId,
	showBuyMore = false,
	purchased = false,
	onChange,
	bulk = false,
}: GiftSendModalProps) {
	const {i18n} = useLingui();
	const premiumProductName = getPremiumProductName();
	const currentUserId = Users.currentUser?.id ?? null;
	const channel = channelId ? (Channels.getChannel(channelId) ?? null) : null;
	const directRecipientId = channel?.isDM() ? (channel.getRecipientId() ?? null) : null;
	const [gifts, setGifts] = useState<Array<GiftMetadata> | null>(null);
	const [pinnedCode, setPinnedCode] = useState<string | null>(giftCode ?? null);
	const [editCode, setEditCode] = useState<string | null>(null);
	const editingGift = useMemo(
		() => (editCode ? (gifts?.find((gift) => gift.code === editCode) ?? null) : null),
		[editCode, gifts],
	);
	const [selectedKey, setSelectedKey] = useState<string | null>(null);
	const [claimTarget, setClaimTarget] = useState<ClaimTarget | null>(null);
	const [recipientId, setRecipientId] = useState<string | null>(initialRecipientId ?? directRecipientId);
	const [guildId, setGuildId] = useState<string | null>(channel?.guildId ?? null);
	const [nonPremiumOnly, setNonPremiumOnly] = useState<boolean | null>(null);
	const [expiry, setExpiry] = useState<ExpiryChoice | null>(null);
	const [submitting, setSubmitting] = useState<Delivery | null>(null);
	const [sent, setSent] = useState<{url: string; delivery: Delivery; delivered: boolean} | null>(null);
	const [count, setCount] = useState<number | null>(null);
	const [bulkResult, setBulkResult] = useState<GiftBulkLinkResult | null>(null);
	const idempotencyKeyRef = useRef<string | null>(null);

	const loadGifts = useCallback(async () => {
		try {
			const loaded = await GiftCommands.fetchUserGifts();
			setGifts(loaded);
			const sharedTarget = loaded.find((gift) => gift.code === giftCode && gift.state === 'shared');
			setEditCode((previous) => previous ?? sharedTarget?.code ?? null);
		} catch (error) {
			logger.error('Failed to load gifts', error);
			setGifts([]);
		}
	}, [giftCode]);
	useEffect(() => {
		void loadGifts();
	}, [loadGifts]);

	const readyGroups = useMemo(() => {
		const groups = new Map<string, Array<GiftMetadata>>();
		const ready = (gifts ?? []).filter(isReady).sort((a, b) => Date.parse(a.created_at) - Date.parse(b.created_at));
		for (const gift of ready) {
			const key = giftDurationKey(gift);
			const group = groups.get(key);
			if (group) group.push(gift);
			else groups.set(key, [gift]);
		}
		return groups;
	}, [gifts]);
	const pinnedGift = useMemo(
		() => (pinnedCode ? (gifts?.find((gift) => gift.code === pinnedCode && isReady(gift)) ?? null) : null),
		[gifts, pinnedCode],
	);
	const activeKey =
		(pinnedGift ? giftDurationKey(pinnedGift) : null) ??
		(selectedKey !== null && readyGroups.has(selectedKey) ? selectedKey : null) ??
		readyGroups.keys().next().value ??
		null;
	const giftToSend = editingGift ?? pinnedGift ?? (activeKey ? (readyGroups.get(activeKey)?.[0] ?? null) : null);
	const isEditing = editingGift !== null;
	const target = claimTarget ?? claimTargetOf(editingGift, bulk ? 'anyone' : 'person');
	const readyCount = activeKey ? (readyGroups.get(activeKey)?.length ?? 0) : 0;
	const maxCount = Math.min(GIFT_BULK_LINK_MAX_COUNT, readyCount);
	const bulkCount = Math.min(count ?? maxCount, maxCount);
	const premiumRule = nonPremiumOnly ?? editingGift?.rules.non_premium_only ?? false;
	const expiryChoice: ExpiryChoice = expiry ?? (isEditing ? 'keep' : 'never');
	const effectiveRecipientId = recipientId ?? editingGift?.rules.recipient?.id ?? null;
	const effectiveGuildId = guildId ?? editingGift?.rules.guild?.id ?? null;

	const giftOptions = useMemo(
		() =>
			Array.from(readyGroups.entries()).map(([key, group]) => ({
				value: key,
				label: i18n._(GIFT_READY_OPTION_DESCRIPTOR, {
					count: group.length,
					duration: getGiftDurationText(i18n, group[0]),
				}),
			})),
		[i18n, readyGroups],
	);
	const guildOptions = useMemo(
		() =>
			Guilds.getGuilds()
				.map((guild) => ({value: guild.id, label: guild.name}))
				.sort((a, b) => a.label.localeCompare(b.label)),
		[],
	);
	const expiryOptions = useMemo(
		() => [
			...(isEditing ? [{value: 'keep' as ExpiryChoice, label: i18n._(KEEP_CURRENT_DESCRIPTOR)}] : []),
			{value: 'never' as ExpiryChoice, label: i18n._(NEVER_DESCRIPTOR)},
			...GIFT_LINK_EXPIRY_SECONDS.map((seconds) => ({
				value: `${seconds}` as ExpiryChoice,
				label: i18n._(EXPIRY_LABELS[seconds]),
			})),
		],
		[i18n, isEditing],
	);
	const claimOptions = useMemo(
		() => [
			...(bulk ? [] : [{value: 'person' as ClaimTarget, label: i18n._(SPECIFIC_PERSON_DESCRIPTOR)}]),
			{value: 'community' as ClaimTarget, label: i18n._(COMMUNITY_MEMBERS_DESCRIPTOR)},
			{value: 'anyone' as ClaimTarget, label: i18n._(ANYONE_WITH_LINK_DESCRIPTOR)},
		],
		[bulk, i18n],
	);

	const canPostInChannel =
		channel !== null && (channel.guildId == null || Permission.can(Permissions.SEND_MESSAGES, channel));
	const rulesComplete =
		(target !== 'person' || effectiveRecipientId !== null) && (target !== 'community' || effectiveGuildId !== null);
	const canSubmit = giftToSend !== null && rulesComplete && submitting === null;

	const postMessage = async (targetChannelId: string, content: string): Promise<void> => {
		await MessageCommands.send(targetChannelId, {content, nonce: SnowflakeUtils.fromTimestamp(Date.now())});
	};

	const submit = async (delivery: Delivery) => {
		const gift = giftToSend;
		if (!gift || !canSubmit) return;
		if ((delivery === 'post' || delivery === 'dm') && blockIfAccountLimited()) return;
		setSubmitting(delivery);
		setSelectedKey(giftDurationKey(gift));
		const rules: GiftClaimRulesUpdate = {
			recipient_user_id: target === 'person' ? effectiveRecipientId : null,
			guild_id: target === 'community' ? effectiveGuildId : null,
			non_premium_only: premiumRule,
		};
		let updated: GiftMetadata;
		let replacedLink = false;
		try {
			updated = await GiftCommands.updateClaimRules(i18n, gift.code, rules);
			if (!isEditing || expiryChoice !== 'keep' || updated.share_code === null) {
				replacedLink = updated.share_code !== null;
				updated = await GiftCommands.createLink(i18n, gift.code, expirySeconds(expiryChoice));
			}
		} catch {
			setSubmitting(null);
			void loadGifts();
			return;
		}
		setGifts((previous) => previous?.map((item) => (item.code === updated.code ? updated : item)) ?? null);
		onChange?.();
		const url = updated.share_code ? giftShareUrl(updated.share_code) : null;
		if (url === null) {
			setSubmitting(null);
			return;
		}
		const content = target === 'person' && effectiveRecipientId ? `<@${effectiveRecipientId}> ${url}` : url;
		let delivered = true;
		try {
			if (delivery === 'post' && channelId) {
				await postMessage(channelId, content);
			} else if (delivery === 'dm' && effectiveRecipientId) {
				await postMessage(await PrivateChannelCommands.ensureDMChannel(effectiveRecipientId), url);
			} else if (delivery === 'copy') {
				await TextCopyCommands.copy(i18n, url, true);
			}
		} catch (error) {
			logger.error('Failed to deliver gift link', error);
			delivered = false;
			if (delivery === 'dm') {
				showDmActionErrorModal(error);
			} else {
				showGenericErrorModal({
					title: i18n._(COULDNT_POST_GIFT_DESCRIPTOR),
					message: i18n._(TRY_AGAIN_IN_A_MOMENT_DESCRIPTOR),
					dataFlx: 'gift.gift-send-modal.post-error',
				});
			}
		} finally {
			setSubmitting(null);
		}
		if (delivery === 'save') {
			ToastCommands.success(i18n._(replacedLink ? GIFT_NEW_LINK_MADE_DESCRIPTOR : GIFT_UPDATED_DESCRIPTOR));
			ModalCommands.pop();
			return;
		}
		setSent({url, delivery, delivered});
	};

	const submitBulk = async () => {
		const gift = giftToSend;
		if (!gift || !canSubmit || bulkCount < 1) return;
		setSubmitting('copy');
		idempotencyKeyRef.current ??= crypto.randomUUID();
		try {
			const result = await GiftCommands.createLinks(i18n, {
				duration_type: gift.duration_type,
				duration_quantity: gift.duration_quantity,
				count: bulkCount,
				guild_id: target === 'community' ? effectiveGuildId : null,
				non_premium_only: premiumRule,
				expires_in: expirySeconds(expiryChoice),
				idempotency_key: idempotencyKeyRef.current,
			});
			idempotencyKeyRef.current = null;
			setBulkResult(result);
			onChange?.();
		} catch {
			void loadGifts();
		} finally {
			setSubmitting(null);
		}
	};

	const sendAnother = () => {
		setPinnedCode(null);
		setRecipientId(null);
		setSent(null);
	};
	const buyMore = () => {
		ModalCommands.pop();
		PlutoniumPageCommands.reopenGiftPlutoniumModal(channelId);
	};

	const title = i18n._(isEditing ? EDIT_GIFT_TITLE_DESCRIPTOR : SEND_GIFT_TITLE_DESCRIPTOR);
	if (gifts === null) {
		return (
			<Modal.Root size="small" centered data-flx="gift.gift-send-modal.loading-root">
				<Modal.Header title={title} data-flx="gift.gift-send-modal.loading-header" />
				<Modal.Content data-flx="gift.gift-send-modal.loading-content">
					<div className={styles.loading} data-flx="gift.gift-send-modal.loading">
						<Spinner data-flx="gift.gift-send-modal.spinner" />
					</div>
				</Modal.Content>
			</Modal.Root>
		);
	}

	if (bulkResult) {
		const made = bulkResult.gifts.length;
		return (
			<Modal.Root size="small" centered data-flx="gift.gift-send-modal.bulk-root">
				<Modal.Header
					title={
						made > 0 ? i18n._(LINKS_READY_TITLE_DESCRIPTOR, {count: made}) : i18n._(GIFT_LINK_READY_TITLE_DESCRIPTOR)
					}
					data-flx="gift.gift-send-modal.bulk-header"
				/>
				<Modal.Content data-flx="gift.gift-send-modal.bulk-content">
					<Modal.ContentLayout data-flx="gift.gift-send-modal.bulk-layout">
						{made < bulkResult.requested && (
							<Modal.Description data-flx="gift.gift-send-modal.bulk-description">
								{made > 0
									? i18n._(FEWER_READY_DESCRIPTOR, {requested: bulkResult.requested})
									: i18n._(NO_GIFTS_READY_DESCRIPTOR)}
							</Modal.Description>
						)}
						{made > 0 && (
							<ul
								className={styles.linkList}
								aria-label={i18n._(GIFT_LINKS_LABEL_DESCRIPTOR)}
								data-flx="gift.gift-send-modal.bulk-links"
							>
								{bulkResult.gifts.map((gift) =>
									gift.share_code ? (
										<li key={gift.code} className={styles.linkItem} data-flx="gift.gift-send-modal.bulk-link">
											{giftShareUrl(gift.share_code)}
										</li>
									) : null,
								)}
							</ul>
						)}
					</Modal.ContentLayout>
				</Modal.Content>
				{made > 0 ? (
					<Modal.Footer data-flx="gift.gift-send-modal.bulk-footer">
						<Button
							variant="secondary"
							onClick={() => downloadGiftLinks(i18n, bulkResult.gifts)}
							data-flx="gift.gift-send-modal.button.download-links"
						>
							{i18n._(DOWNLOAD_DESCRIPTOR)}
						</Button>
						<Button
							variant="primary"
							onClick={() => void copyGiftLinks(i18n, bulkResult.gifts)}
							data-flx="gift.gift-send-modal.button.copy-links"
						>
							{i18n._(COPY_LINKS_DESCRIPTOR)}
						</Button>
					</Modal.Footer>
				) : (
					<Modal.DismissFooter label={i18n._(DONE_DESCRIPTOR)} data-flx="gift.gift-send-modal.bulk-dismiss-footer" />
				)}
			</Modal.Root>
		);
	}

	if (sent) {
		const remaining = activeKey ? (readyGroups.get(activeKey)?.length ?? 0) : 0;
		const canSendAnother = !isEditing && remaining > 0;
		const canBuyMore = !isEditing && (showBuyMore || purchased);
		return (
			<Modal.Root size="small" centered data-flx="gift.gift-send-modal.sent-root">
				<Modal.Header
					title={i18n._(sentTitleDescriptor(sent.delivery, sent.delivered))}
					data-flx="gift.gift-send-modal.sent-header"
				/>
				<Modal.Content data-flx="gift.gift-send-modal.sent-content">
					<Modal.ContentLayout data-flx="gift.gift-send-modal.sent-layout">
						{!sent.delivered && (
							<Modal.Description data-flx="gift.gift-send-modal.sent-description">
								{i18n._(GIFT_NOT_DELIVERED_DESCRIPTOR)}
							</Modal.Description>
						)}
						<Input
							readOnly
							value={sent.url}
							aria-label={i18n._(GIFT_LINK_LABEL_DESCRIPTOR)}
							onClick={(event) => event.currentTarget.select()}
							rightElement={
								<Button
									compact
									fitContent
									variant="secondary"
									onClick={() => void TextCopyCommands.copy(i18n, sent.url)}
									data-flx="gift.gift-send-modal.button.copy-sent-link"
								>
									{i18n._(COPY_DESCRIPTOR)}
								</Button>
							}
							data-flx="gift.gift-send-modal.sent-link"
						/>
					</Modal.ContentLayout>
				</Modal.Content>
				{canSendAnother || canBuyMore ? (
					<Modal.Footer data-flx="gift.gift-send-modal.sent-footer">
						{canBuyMore && (
							<Button variant="secondary" onClick={buyMore} data-flx="gift.gift-send-modal.button.sent-buy-more">
								{i18n._(BUY_MORE_DESCRIPTOR)}
							</Button>
						)}
						{canSendAnother && (
							<Button variant="primary" onClick={sendAnother} data-flx="gift.gift-send-modal.button.send-another">
								{i18n._(SEND_ANOTHER_DESCRIPTOR)}
							</Button>
						)}
					</Modal.Footer>
				) : (
					<Modal.DismissFooter label={i18n._(DONE_DESCRIPTOR)} data-flx="gift.gift-send-modal.sent-dismiss-footer" />
				)}
			</Modal.Root>
		);
	}

	if (giftToSend === null) {
		return (
			<Modal.Root size="small" centered data-flx="gift.gift-send-modal.empty-root">
				<Modal.Header title={title} data-flx="gift.gift-send-modal.empty-header" />
				<Modal.Content data-flx="gift.gift-send-modal.empty-content">
					<Modal.ContentLayout data-flx="gift.gift-send-modal.empty-layout">
						<Modal.Description data-flx="gift.gift-send-modal.empty-description">
							{i18n._(NO_GIFTS_READY_DESCRIPTOR)}
						</Modal.Description>
					</Modal.ContentLayout>
				</Modal.Content>
				<Modal.Footer data-flx="gift.gift-send-modal.empty-footer">
					<Button variant="secondary" onClick={ModalCommands.pop} data-flx="gift.gift-send-modal.button.empty-cancel">
						{i18n._(CANCEL_DESCRIPTOR)}
					</Button>
					<Button variant="primary" onClick={buyMore} data-flx="gift.gift-send-modal.button.buy-gift">
						{i18n._(BUY_GIFT_DESCRIPTOR)}
					</Button>
				</Modal.Footer>
			</Modal.Root>
		);
	}

	const inChannel = channel !== null && canPostInChannel;
	const showGiftPicker = !isEditing && pinnedGift === null && giftOptions.length > 1;
	const channelIsPrivate = channel?.isDM() === true || channel?.isGroupDM() === true;
	const dialogTitle =
		showGiftPicker || isEditing
			? title
			: i18n._(SEND_DURATION_TITLE_DESCRIPTOR, {duration: getGiftDurationText(i18n, giftToSend)});
	return (
		<Modal.Root size="small" centered data-flx="gift.gift-send-modal.root">
			<Modal.Header title={dialogTitle} data-flx="gift.gift-send-modal.header" />
			<Modal.Content data-flx="gift.gift-send-modal.content">
				<Modal.ContentLayout data-flx="gift.gift-send-modal.layout">
					{bulk && maxCount > 1 && (
						<div className={styles.inlineField} data-flx="gift.gift-send-modal.count-row">
							<span className={styles.inlineLabel} data-flx="gift.gift-send-modal.count-label">
								{i18n._(HOW_MANY_DESCRIPTOR)}
							</span>
							<div className={styles.inlineSelect} data-flx="gift.gift-send-modal.count-stepper-wrap">
								<GiftQuantityStepper
									value={bulkCount}
									max={maxCount}
									disabled={submitting !== null}
									onChange={setCount}
									data-flx="gift.gift-send-modal.gift-quantity-stepper.set-count"
									className={styles.stepperFill}
								/>
							</div>
						</div>
					)}
					{showGiftPicker && (
						<Combobox
							aria-label={i18n._(GIFT_FIELD_DESCRIPTOR)}
							value={activeKey}
							options={giftOptions}
							onChange={(value) => setSelectedKey(value)}
							disabled={submitting !== null}
							data-flx="gift.gift-send-modal.gift-select"
						/>
					)}
					<div className={styles.claimRow} data-flx="gift.gift-send-modal.claim-row">
						<div className={styles.claimTarget} data-flx="gift.gift-send-modal.claim-target">
							<Combobox
								aria-label={i18n._(WHO_CAN_CLAIM_DESCRIPTOR)}
								value={target}
								options={claimOptions}
								onChange={setClaimTarget}
								disabled={submitting !== null}
								data-flx="gift.gift-send-modal.claim-select"
							/>
						</div>
						{target === 'person' && (
							<div className={styles.claimPicker} data-flx="gift.gift-send-modal.claim-picker">
								<GiftRecipientField
									ariaLabel={i18n._(PERSON_FIELD_DESCRIPTOR)}
									value={effectiveRecipientId}
									fallbackUser={editingGift?.rules.recipient ?? null}
									guildId={channel?.guildId ?? null}
									privateChannel={channelIsPrivate ? channel : null}
									excludedUserId={currentUserId}
									disabled={submitting !== null}
									onChange={setRecipientId}
									data-flx="gift.gift-send-modal.recipient-field"
								/>
							</div>
						)}
						{target === 'community' && (
							<div className={styles.claimPicker} data-flx="gift.gift-send-modal.claim-picker--community">
								<Combobox
									aria-label={i18n._(COMMUNITY_FIELD_DESCRIPTOR)}
									value={effectiveGuildId}
									options={guildOptions}
									onChange={setGuildId}
									placeholder={i18n._(CHOOSE_COMMUNITY_DESCRIPTOR)}
									isSearchable
									disabled={submitting !== null}
									data-flx="gift.gift-send-modal.community-select"
								/>
							</div>
						)}
					</div>
					{target === 'anyone' && (
						<p className={styles.note} role="note" data-flx="gift.gift-send-modal.anyone-note">
							{i18n._(ANYONE_NOTE_DESCRIPTOR)}
						</p>
					)}
					<Checkbox
						checked={premiumRule}
						onChange={setNonPremiumOnly}
						disabled={submitting !== null}
						data-flx="gift.gift-send-modal.checkbox.set-non-premium-only"
					>
						<span className={styles.checkboxLabel} data-flx="gift.gift-send-modal.non-premium-label">
							{i18n._(GIFT_ONLY_WITHOUT_PREMIUM_DESCRIPTOR, {premiumProductName})}
						</span>
					</Checkbox>
					<div className={styles.inlineField} data-flx="gift.gift-send-modal.expiry-row">
						<span className={styles.inlineLabel} data-flx="gift.gift-send-modal.expiry-label">
							{i18n._(LINK_EXPIRES_DESCRIPTOR)}
						</span>
						<div className={styles.inlineSelect} data-flx="gift.gift-send-modal.expiry-select-wrap">
							<Combobox
								aria-label={i18n._(LINK_EXPIRES_DESCRIPTOR)}
								value={expiryChoice}
								options={expiryOptions}
								onChange={(value) => setExpiry(value)}
								disabled={submitting !== null}
								data-flx="gift.gift-send-modal.expiry-select"
							/>
						</div>
					</div>
				</Modal.ContentLayout>
			</Modal.Content>
			{bulk ? (
				<Modal.Footer data-flx="gift.gift-send-modal.bulk-form-footer">
					<Button
						variant="primary"
						onClick={() => void submitBulk()}
						disabled={!canSubmit || bulkCount < 1}
						submitting={submitting !== null}
						data-flx="gift.gift-send-modal.button.make-links"
					>
						{i18n._(MAKE_LINKS_DESCRIPTOR, {count: bulkCount})}
					</Button>
				</Modal.Footer>
			) : (
				<Modal.Footer data-flx="gift.gift-send-modal.footer">
					{showBuyMore && (
						<Button variant="secondary" onClick={buyMore} data-flx="gift.gift-send-modal.button.buy-more">
							{i18n._(BUY_MORE_DESCRIPTOR)}
						</Button>
					)}
					<Button
						variant={!isEditing && !inChannel && target !== 'person' ? 'primary' : 'secondary'}
						onClick={() => void submit('copy')}
						disabled={!canSubmit}
						submitting={submitting === 'copy'}
						data-flx="gift.gift-send-modal.button.copy-link"
					>
						{i18n._(COPY_LINK_DESCRIPTOR)}
					</Button>
					{isEditing && (
						<Button
							variant={inChannel ? 'secondary' : 'primary'}
							onClick={() => void submit('save')}
							disabled={!canSubmit}
							submitting={submitting === 'save'}
							data-flx="gift.gift-send-modal.button.save"
						>
							{i18n._(SAVE_DESCRIPTOR)}
						</Button>
					)}
					{inChannel ? (
						<Button
							variant="primary"
							onClick={() => void submit('post')}
							disabled={!canSubmit}
							submitting={submitting === 'post'}
							data-flx="gift.gift-send-modal.button.post"
						>
							{channelIsPrivate
								? i18n._(SEND_DESCRIPTOR)
								: i18n._(POST_IN_CHANNEL_DESCRIPTOR, {channelName: channel.name ?? ''})}
						</Button>
					) : (
						target === 'person' &&
						!isEditing && (
							<Button
								variant="primary"
								onClick={() => void submit('dm')}
								disabled={!canSubmit}
								submitting={submitting === 'dm'}
								data-flx="gift.gift-send-modal.button.send-dm"
							>
								{i18n._(SEND_AS_DM_DESCRIPTOR)}
							</Button>
						)
					)}
				</Modal.Footer>
			)}
		</Modal.Root>
	);
});
