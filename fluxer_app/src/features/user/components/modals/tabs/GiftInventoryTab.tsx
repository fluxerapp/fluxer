// SPDX-License-Identifier: AGPL-3.0-or-later

import {showGenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModalCommands';
import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import {SettingsTabContainer} from '@app/features/app/components/dialogs/shared/SettingsTabLayout';
import {StatusSlate} from '@app/features/app/components/dialogs/shared/StatusSlate';
import {useFormSubmit} from '@app/features/app/hooks/useFormSubmit';
import type {GiftMetadata} from '@app/features/gift/commands/GiftCommands';
import * as GiftCommands from '@app/features/gift/commands/GiftCommands';
import {GiftSendModal} from '@app/features/gift/components/GiftSendModal';
import Gifts from '@app/features/gift/state/Gifts';
import {copyGiftLinks, downloadGiftLinks} from '@app/features/gift/utils/GiftLinkExport';
import {GIFT_NEW_LINK_MADE_DESCRIPTOR} from '@app/features/gift/utils/GiftMessageDescriptors';
import {
	getGiftDurationText,
	getGiftLengthText,
	getGiftLinkExpiryText,
	getGiftRuleLines,
	giftCommunityName,
	giftDurationKey,
	giftShareUrl,
} from '@app/features/gift/utils/GiftUtils';
import {
	TRY_AGAIN_DESCRIPTOR,
	TRY_AGAIN_IN_A_MOMENT_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {currentInstanceTarget} from '@app/features/platform/transport/InstanceHTTP';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {getPremiumProductName} from '@app/features/premium/utils/PremiumUtils';
import {DataMenuRenderer} from '@app/features/ui/action_menu/DataMenuRenderer';
import {Button} from '@app/features/ui/button/Button';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Form} from '@app/features/ui/components/form/Form';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Spinner} from '@app/features/ui/components/Spinner';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {isMobileExperienceEnabled} from '@app/features/ui/utils/MobileExperience';
import * as UserCommands from '@app/features/user/commands/UserCommands';
import styles from '@app/features/user/components/modals/tabs/GiftInventoryTab.module.css';
import Users from '@app/features/user/state/Users';
import {AccountGateSlate} from '@app/features/user/utils/AccountGatePresentation';
import {canPerform} from '@app/features/user/utils/AccountGates';
import {
	getFormattedDateTime,
	getFormattedDateTimeWithSeconds,
	getFormattedShortDate,
} from '@app/features/user/utils/DateFormatting';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';

import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {DELETED_USER_USERNAME, UserPremiumTypes} from '@fluxer/constants/src/UserConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {CopyIcon, DotsThreeIcon, DownloadSimpleIcon, GiftIcon, NetworkSlashIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useMemo, useRef, useState} from 'react';
import {useForm} from 'react-hook-form';

const REDEEM_GIFT_CODE_FORM_DESCRIPTOR = msg({
	message: 'Redeem gift code form',
	comment: 'Label in the gift inventory tab.',
});
const GIFT_CODE_IS_REQUIRED_DESCRIPTOR = msg({
	message: 'Gift code is required',
	comment: 'Label in the gift inventory tab.',
});
const GIFT_CODE_CANNOT_BE_EMPTY_DESCRIPTOR = msg({
	message: 'Gift code cannot be empty',
	comment: 'Error message in the gift inventory tab.',
});
const GIFT_CODE_IS_TOO_LONG_DESCRIPTOR = msg({
	message: 'Gift code is too long',
	comment: 'Label in the gift inventory tab.',
});
const GIFT_REDEEMED_SUCCESSFULLY_DESCRIPTOR = msg({
	message: 'Gift redeemed successfully. Enjoy your {premiumProductName}.',
	comment: 'Toast shown after redeeming a premium gift code.',
});
const BUY_GIFT_FROM_PREMIUM_TAB_DESCRIPTOR = msg({
	message: 'Buy a {premiumProductName} gift from the {premiumProductName} tab to share with friends.',
	comment: 'Gift inventory empty-state description. premiumProductName is the premium tab name and product name.',
});
const GO_TO_PREMIUM_DESCRIPTOR = msg({
	message: 'Go to {premiumProductName}',
	comment: 'CTA label that opens the premium settings tab from gift inventory.',
});
const ENTER_GIFT_CODE_DESCRIPTOR = msg({
	message: 'Enter gift code…',
	comment: 'Short label in the gift inventory tab. Keep it concise.',
});
const FAILED_TO_LOAD_GIFT_INVENTORY_DESCRIPTOR = msg({
	message: 'Failed to load gift inventory',
	comment: 'Error message in the gift inventory tab.',
});
const COULDN_T_COPY_GIFT_URL_DESCRIPTOR = msg({
	message: "Couldn't copy gift URL",
	comment: 'Title of the error modal shown when copying a gift URL fails.',
});
const PLEASE_TRY_AGAIN_LATER_DESCRIPTOR = msg({
	message: 'Try again later.',
	comment: 'Label in the gift inventory tab.',
});
const READY_TO_SEND_DESCRIPTOR = msg({
	message: 'Ready to send',
	comment: 'Heading of the gift inventory section with bought gifts that have not been sent yet.',
});
const READY_TO_SEND_HELP_DESCRIPTOR = msg({
	message: 'Nobody can claim these until you send them.',
	comment: 'One-line description of the gift inventory section with bought gifts that have not been sent yet.',
});
const READY_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, one {# ready} other {# ready}}',
	comment:
		'Line on a gift length in the gift inventory. count is how many gifts of that length are waiting to be sent.',
});
const READY_MENU_TITLE_DESCRIPTOR = msg({
	message: '{length}, {count, plural, one {# ready} other {# ready}}',
	comment:
		'Title of the action sheet for gifts that wait to be sent. length is the gift length, like 1 month. count is how many gifts of that length are waiting to be sent.',
});
const SENT_MENU_TITLE_FOR_USER_DESCRIPTOR = msg({
	message: '{length} for {userTag}',
	comment:
		'Title of the action sheet for a sent gift that one person can claim. length is the gift length, like 1 month. userTag is the display name of that person.',
});
const SENT_MENU_TITLE_FOR_COMMUNITY_DESCRIPTOR = msg({
	message: '{length} for members of {communityName}',
	comment:
		'Title of the action sheet for a sent gift that only members of one community can claim. length is the gift length, like 1 month. communityName is the community name.',
});
const SENT_MENU_TITLE_FOR_ANYONE_DESCRIPTOR = msg({
	message: '{length}, anyone with the link',
	comment:
		'Title of the action sheet for a sent gift that anyone with the link can claim. length is the gift length, like 1 month.',
});
const SEND_ONE_DESCRIPTOR = msg({
	message: 'Send one',
	comment:
		'Button on a gift length in the gift inventory. Opens the send dialog with the oldest unsent gift of that length.',
});
const SEND_SEVERAL_DESCRIPTOR = msg({
	message: 'Send several',
	comment:
		'Button on a gift length in the gift inventory. Opens the send dialog to make links for several gifts of that length at once.',
});
const COPY_LINKS_DESCRIPTOR = msg({
	message: 'Copy links',
	comment: 'Button in the heading of the sent gifts section. Copies the links of all sent gifts, one link per line.',
});
const DOWNLOAD_LINKS_DESCRIPTOR = msg({
	message: 'Download links',
	comment:
		'Accessible label of the button in the heading of the sent gifts section that downloads all sent gift links as a spreadsheet file.',
});
const MORE_GIFT_ACTIONS_DESCRIPTOR = msg({
	message: 'More actions',
	comment: 'Accessible label of the button that opens more actions for a gift in the gift inventory.',
});
const REDEEM_ONE_FOR_YOURSELF_DESCRIPTOR = msg({
	message: 'Redeem one for yourself',
	comment:
		'Menu action on a gift length in the gift inventory. Redeems one unsent gift of that length on your own account.',
});
const REDEEM_FOR_YOURSELF_TITLE_DESCRIPTOR = msg({
	message: 'Redeem this gift for yourself?',
	comment: 'Title of the confirmation before the buyer redeems one of their own gifts.',
});
const REDEEM_FOR_YOURSELF_BODY_DESCRIPTOR = msg({
	message: "It adds {duration} to your account, and you can't send it to anyone afterwards.",
	comment:
		'Body of the confirmation before the buyer redeems one of their own gifts. duration is the gift length such as "1 month of Plutonium".',
});
const REDEEM_DESCRIPTOR = msg({
	message: 'Redeem',
	comment: 'Confirm button that redeems a gift on your own account.',
});
const SHARED_DESCRIPTOR = msg({
	message: 'Sent',
	comment: 'Heading of the gift inventory section with gifts that have a working link and have not been claimed yet.',
});
const CLAIMED_DESCRIPTOR = msg({
	message: 'Claimed',
	comment: 'Heading of the gift inventory section with gifts claimed in the last 7 days.',
});
const CLAIMED_HELP_DESCRIPTOR = msg({
	message: 'Gifts claimed in the last 7 days.',
	comment: 'Description of the gift inventory section with recently claimed gifts.',
});
const CLAIMED_BY_DESCRIPTOR = msg({
	message: 'Claimed by {userTag} on {date}',
	comment: 'Line on a claimed gift in the gift inventory. userTag is the display name of the person who claimed it.',
});
const CLAIMED_ON_DESCRIPTOR = msg({
	message: 'Claimed on {date}',
	comment: 'Line on a claimed gift in the gift inventory when the person who claimed it is not known.',
});
const PURCHASED_ON_DESCRIPTOR = msg({
	message: 'Purchased on {date}',
	comment:
		'Line on a gift in the gift inventory. date is the date and time the gift was bought. Hovering it shows the full date and time with seconds.',
});
const COPY_LINK_DESCRIPTOR = msg({
	message: 'Copy link',
	comment: 'Button on a sent gift in the gift inventory. Copies the gift link.',
});
const EDIT_DESCRIPTOR = msg({
	message: 'Edit',
	comment: 'Menu action on a sent gift in the gift inventory. Opens the dialog to change who can claim it.',
});
const NEW_LINK_DESCRIPTOR = msg({
	message: 'New link',
	comment: 'Menu action on a sent gift in the gift inventory. Makes a new link and the old link stops working at once.',
});
const STOP_LINK_DESCRIPTOR = msg({
	message: 'Stop link',
	comment:
		'Menu action on a sent gift in the gift inventory. The link stops working and the gift goes back to ready to send.',
});
const LINK_STOPPED_DESCRIPTOR = msg({
	message: 'Link stopped. The gift is ready to send again.',
	comment: 'Toast after stopping a gift link.',
});
const CANT_BE_CLAIMED_DESCRIPTOR = msg({
	message: "Can't be claimed right now. Edit it to choose someone else.",
	comment: 'Line on a sent gift when the only person who can claim it deleted their account.',
});
const GIFT_URL_COPIED_DESCRIPTOR = msg({
	message: 'Gift URL copied to clipboard!',
	comment: 'Toast after copying a gift link in the gift inventory.',
});
const FOCUS_HIGHLIGHT_MS = 4000;
const logger = new Logger('GiftInventoryTab');

interface GiftCodeFormInputs {
	code: string;
}

interface ReadyGroup {
	key: string;
	gifts: Array<GiftMetadata>;
}

function groupReadyGifts(gifts: ReadonlyArray<GiftMetadata>): Array<ReadyGroup> {
	const groups = new Map<string, Array<GiftMetadata>>();
	const ready = gifts
		.filter((gift) => gift.state === 'held' || gift.state === 'expired')
		.sort((a, b) => Date.parse(a.created_at) - Date.parse(b.created_at));
	for (const gift of ready) {
		const key = giftDurationKey(gift);
		const group = groups.get(key);
		if (group) group.push(gift);
		else groups.set(key, [gift]);
	}
	return Array.from(groups, ([key, items]) => ({key, gifts: items}));
}

function getSentMenuTitle(i18n: I18n, gift: GiftMetadata, length: string): string {
	if (gift.rules.recipient) {
		return i18n._(SENT_MENU_TITLE_FOR_USER_DESCRIPTOR, {
			length,
			userTag: NicknameUtils.getDisplayName(gift.rules.recipient),
		});
	}
	const communityName = giftCommunityName(gift.rules);
	if (communityName) return i18n._(SENT_MENU_TITLE_FOR_COMMUNITY_DESCRIPTOR, {length, communityName});
	return i18n._(SENT_MENU_TITLE_FOR_ANYONE_DESCRIPTOR, {length});
}

function openSendModal(onChange: () => void, giftCode?: string, bulk = false): void {
	ModalCommands.push(
		modal(() => (
			<GiftSendModal
				giftCode={giftCode}
				onChange={onChange}
				bulk={bulk}
				data-flx="user.gift-inventory-tab.gift-send-modal"
			/>
		)),
	);
}

const ReadyGiftRow: React.FC<{group: ReadyGroup; onChange: () => void}> = observer(({group, onChange}) => {
	const {i18n} = useLingui();
	const currentUser = Users.currentUser;
	const isLifetimeUser = currentUser?.isPremium() && currentUser.premiumType === UserPremiumTypes.LIFETIME;
	const first = group.gifts[0];
	const durationText = getGiftDurationText(i18n, first);
	const canRedeemForSelf = !isLifetimeUser && first.duration_quantity !== 0;
	const canSendSeveral = group.gifts.length > 1;
	const sendSeveralInMenu = canSendSeveral && MobileLayout.enabled;
	const redeemForSelf = () => {
		ModalCommands.push(
			modal(() => (
				<ConfirmModal
					title={i18n._(REDEEM_FOR_YOURSELF_TITLE_DESCRIPTOR)}
					description={i18n._(REDEEM_FOR_YOURSELF_BODY_DESCRIPTOR, {duration: durationText})}
					primaryText={i18n._(REDEEM_DESCRIPTOR)}
					primaryVariant="primary"
					onPrimary={async () => {
						try {
							await GiftCommands.redeem(i18n, first.code, currentInstanceTarget());
							ToastCommands.createToast({
								type: 'success',
								children: i18n._(GIFT_REDEEMED_SUCCESSFULLY_DESCRIPTOR, {premiumProductName: getPremiumProductName()}),
							});
						} catch (error) {
							logger.error('Failed to redeem gift', error);
						} finally {
							onChange();
						}
					}}
					data-flx="user.gift-inventory-tab.ready-gift-row.redeem-confirm"
				/>
			)),
		);
	};
	const title = getGiftLengthText(i18n, first);
	const menuTitle = i18n._(READY_MENU_TITLE_DESCRIPTOR, {length: title, count: group.gifts.length});
	const menuGroups = (onClose: () => void): Array<MenuGroupType> => [
		{
			items: [
				...(sendSeveralInMenu
					? [
							{
								label: i18n._(SEND_SEVERAL_DESCRIPTOR),
								onClick: () =>
									ModalCommands.runAfterBottomSheetClose(onClose, () => openSendModal(onChange, first.code, true)),
							},
						]
					: []),
				...(canRedeemForSelf
					? [
							{
								label: i18n._(REDEEM_ONE_FOR_YOURSELF_DESCRIPTOR),
								onClick: () => ModalCommands.runAfterBottomSheetClose(onClose, redeemForSelf),
							},
						]
					: []),
			],
		},
	];
	return (
		<GiftListRow
			icon="active"
			title={title}
			aside={i18n._(READY_COUNT_DESCRIPTOR, {count: group.gifts.length})}
			data-flx="user.gift-inventory-tab.ready-gift-row"
		>
			{canSendSeveral && !sendSeveralInMenu && (
				<Button
					variant="secondary"
					small
					fitContent
					onClick={() => openSendModal(onChange, first.code, true)}
					data-flx="user.gift-inventory-tab.ready-gift-row.button.send-several"
				>
					{i18n._(SEND_SEVERAL_DESCRIPTOR)}
				</Button>
			)}
			<Button
				variant="primary"
				small
				fitContent
				onClick={() => openSendModal(onChange, first.code)}
				data-flx="user.gift-inventory-tab.ready-gift-row.button.send-one"
			>
				{i18n._(SEND_ONE_DESCRIPTOR)}
			</Button>
			{(canRedeemForSelf || sendSeveralInMenu) && (
				<GiftRowMenu title={menuTitle} groups={menuGroups} data-flx="user.gift-inventory-tab.ready-gift-row.menu" />
			)}
		</GiftListRow>
	);
});

const GiftRowMenu: React.FC<{
	title: string;
	groups: (onClose: () => void) => Array<MenuGroupType>;
	busy?: boolean;
}> = observer(({title, groups, busy = false}) => {
	const {i18n} = useLingui();
	const [sheetOpen, setSheetOpen] = useState(false);
	const closeSheet = useCallback(() => setSheetOpen(false), []);
	const openMenu = (event: React.MouseEvent<HTMLButtonElement>) => {
		if (isMobileExperienceEnabled()) {
			setSheetOpen(true);
			return;
		}
		ContextMenuCommands.openFromEvent(event, ({onClose}) => (
			<DataMenuRenderer groups={groups(onClose)} data-flx="user.gift-inventory-tab.gift-row-menu.menu" />
		));
	};
	return (
		<>
			<Button
				square
				small
				variant="secondary"
				icon={<DotsThreeIcon weight="bold" data-flx="user.gift-inventory-tab.gift-row-menu.dots-icon" />}
				aria-label={i18n._(MORE_GIFT_ACTIONS_DESCRIPTOR)}
				onClick={openMenu}
				submitting={busy}
				data-flx="user.gift-inventory-tab.gift-row-menu.button.more"
			/>
			{sheetOpen && (
				<MenuBottomSheet
					isOpen={true}
					onClose={closeSheet}
					title={title}
					groups={groups(closeSheet)}
					fitContent
					data-flx="user.gift-inventory-tab.gift-row-menu.sheet"
				/>
			)}
		</>
	);
});

const GiftPurchasedLine: React.FC<{purchasedAt: string}> = observer(({purchasedAt}) => {
	const {i18n} = useLingui();
	const date = new Date(purchasedAt);
	return (
		<p className={styles.giftMeta} data-flx="user.gift-inventory-tab.gift-purchased-line.meta">
			<Tooltip
				text={getFormattedDateTimeWithSeconds(date)}
				position="top"
				delay={200}
				data-flx="user.gift-inventory-tab.gift-purchased-line.tooltip"
			>
				<time dateTime={date.toISOString()} data-flx="user.gift-inventory-tab.gift-purchased-line.time">
					{i18n._(PURCHASED_ON_DESCRIPTOR, {date: getFormattedDateTime(date)})}
				</time>
			</Tooltip>
		</p>
	);
});

const GiftListRow: React.FC<{
	icon: 'active' | 'claimed';
	title: string;
	aside?: string;
	meta?: ReadonlyArray<string>;
	purchasedAt?: string;
	focused?: boolean;
	rowRef?: React.Ref<HTMLDivElement>;
	children?: React.ReactNode;
}> = ({icon, title, aside, meta = [], purchasedAt, focused = false, rowRef, children}) => (
	<div
		ref={rowRef}
		className={clsx(styles.giftRow, focused && styles.giftRowFocused)}
		data-flx="user.gift-inventory-tab.gift-list-row"
	>
		<div
			className={clsx(styles.giftIcon, icon === 'active' ? styles.giftIconActive : styles.giftIconRedeemed)}
			data-flx="user.gift-inventory-tab.gift-list-row.icon"
		>
			<GiftIcon className={styles.giftIconImage} data-flx="user.gift-inventory-tab.gift-list-row.icon-image" />
		</div>
		<div className={styles.giftInfo} data-flx="user.gift-inventory-tab.gift-list-row.info">
			<div className={styles.giftTitleLine} data-flx="user.gift-inventory-tab.gift-list-row.title-line">
				<h3 className={styles.giftTitle} data-flx="user.gift-inventory-tab.gift-list-row.title">
					{title}
				</h3>
				{aside && (
					<span className={styles.giftAside} data-flx="user.gift-inventory-tab.gift-list-row.aside">
						{aside}
					</span>
				)}
			</div>
			{meta.map((line) => (
				<p key={line} className={styles.giftMeta} data-flx="user.gift-inventory-tab.gift-list-row.meta">
					{line}
				</p>
			))}
			{purchasedAt && (
				<GiftPurchasedLine purchasedAt={purchasedAt} data-flx="user.gift-inventory-tab.gift-list-row.purchased-line" />
			)}
		</div>
		{children && (
			<div className={styles.giftRowActions} data-flx="user.gift-inventory-tab.gift-list-row.actions">
				{children}
			</div>
		)}
	</div>
);

const SharedGiftRow: React.FC<{gift: GiftMetadata; focused: boolean; onChange: () => void}> = observer(
	({gift, focused, onChange}) => {
		const {i18n} = useLingui();
		const [busy, setBusy] = useState(false);
		const rowRef = useRef<HTMLDivElement | null>(null);
		const giftUrl = gift.share_code ? giftShareUrl(gift.share_code) : null;
		const recipientGone = gift.rules.recipient?.username === DELETED_USER_USERNAME;
		const expiryText = getGiftLinkExpiryText(i18n, gift.link_expires_at);
		const meta = recipientGone
			? [i18n._(CANT_BE_CLAIMED_DESCRIPTOR)]
			: [...getGiftRuleLines(i18n, gift.rules, {includeAnyone: true}), ...(expiryText ? [expiryText] : [])];
		useEffect(() => {
			if (focused) rowRef.current?.scrollIntoView({block: 'center'});
		}, [focused]);
		const handleCopy = async () => {
			if (!giftUrl) return;
			try {
				await TextCopyCommands.copy(i18n, giftUrl, true);
				ToastCommands.createToast({type: 'success', children: i18n._(GIFT_URL_COPIED_DESCRIPTOR)});
			} catch (error) {
				logger.error('Failed to copy gift URL', error);
				showGenericErrorModal({
					title: i18n._(COULDN_T_COPY_GIFT_URL_DESCRIPTOR),
					message: i18n._(TRY_AGAIN_IN_A_MOMENT_DESCRIPTOR),
					dataFlx: 'user.user-error-modal-utils.show-user-error-modal.generic-error-modal',
				});
			}
		};
		const run = async (kind: 'new' | 'stop') => {
			setBusy(true);
			try {
				if (kind === 'new') {
					await GiftCommands.createLink(i18n, gift.code, null);
					ToastCommands.success(i18n._(GIFT_NEW_LINK_MADE_DESCRIPTOR));
				} else {
					await GiftCommands.stopLink(i18n, gift.code);
					ToastCommands.success(i18n._(LINK_STOPPED_DESCRIPTOR));
				}
			} catch (error) {
				logger.error('Failed to change gift link', error);
			} finally {
				setBusy(false);
				onChange();
			}
		};
		const title = getGiftLengthText(i18n, gift);
		const menuTitle = recipientGone ? title : getSentMenuTitle(i18n, gift, title);
		const menuGroups = (onClose: () => void): Array<MenuGroupType> => [
			{
				items: [
					{
						label: i18n._(EDIT_DESCRIPTOR),
						onClick: () => ModalCommands.runAfterBottomSheetClose(onClose, () => openSendModal(onChange, gift.code)),
					},
					{
						label: i18n._(NEW_LINK_DESCRIPTOR),
						onClick: () => ModalCommands.runAfterBottomSheetClose(onClose, () => void run('new')),
					},
					{
						label: i18n._(STOP_LINK_DESCRIPTOR),
						danger: true,
						onClick: () => ModalCommands.runAfterBottomSheetClose(onClose, () => void run('stop')),
					},
				],
			},
		];
		return (
			<GiftListRow
				icon="active"
				title={title}
				meta={meta}
				purchasedAt={gift.purchased_at}
				focused={focused}
				rowRef={rowRef}
				data-flx="user.gift-inventory-tab.shared-gift-row"
			>
				{giftUrl &&
					(MobileLayout.enabled ? (
						<Button
							square
							small
							variant="secondary"
							icon={<CopyIcon weight="bold" data-flx="user.gift-inventory-tab.shared-gift-row.copy-icon" />}
							aria-label={i18n._(COPY_LINK_DESCRIPTOR)}
							onClick={handleCopy}
							disabled={busy}
							data-flx="user.gift-inventory-tab.shared-gift-row.button.copy-icon"
						/>
					) : (
						<Button
							variant="secondary"
							small
							fitContent
							onClick={handleCopy}
							disabled={busy}
							data-flx="user.gift-inventory-tab.shared-gift-row.button.copy"
						>
							{i18n._(COPY_LINK_DESCRIPTOR)}
						</Button>
					))}
				<GiftRowMenu
					title={menuTitle}
					groups={menuGroups}
					busy={busy}
					data-flx="user.gift-inventory-tab.shared-gift-row.menu"
				/>
			</GiftListRow>
		);
	},
);

const SentGiftsActions: React.FC<{gifts: ReadonlyArray<GiftMetadata>}> = observer(({gifts}) => {
	const {i18n} = useLingui();
	return (
		<div className={styles.sectionActions} data-flx="user.gift-inventory-tab.sent-gifts-actions.row">
			{MobileLayout.enabled ? (
				<Button
					square
					small
					variant="secondary"
					icon={<CopyIcon weight="bold" data-flx="user.gift-inventory-tab.sent-gifts-actions.copy-icon" />}
					aria-label={i18n._(COPY_LINKS_DESCRIPTOR)}
					onClick={() => void copyGiftLinks(i18n, gifts)}
					data-flx="user.gift-inventory-tab.sent-gifts-actions.button.copy-links-icon"
				/>
			) : (
				<Button
					variant="secondary"
					small
					fitContent
					onClick={() => void copyGiftLinks(i18n, gifts)}
					data-flx="user.gift-inventory-tab.sent-gifts-actions.button.copy-links"
				>
					{i18n._(COPY_LINKS_DESCRIPTOR)}
				</Button>
			)}
			<Button
				square
				small
				variant="secondary"
				icon={<DownloadSimpleIcon weight="bold" data-flx="user.gift-inventory-tab.sent-gifts-actions.download-icon" />}
				aria-label={i18n._(DOWNLOAD_LINKS_DESCRIPTOR)}
				onClick={() => downloadGiftLinks(i18n, gifts)}
				data-flx="user.gift-inventory-tab.sent-gifts-actions.button.download"
			/>
		</div>
	);
});

const ClaimedGiftRow: React.FC<{gift: GiftMetadata}> = observer(({gift}) => {
	const {i18n} = useLingui();
	const date = getFormattedShortDate(new Date(gift.redeemed_at ?? gift.created_at));
	const redeemerTag = gift.redeemed_by ? NicknameUtils.getDisplayName(gift.redeemed_by) : null;
	return (
		<GiftListRow
			icon="claimed"
			title={getGiftLengthText(i18n, gift)}
			meta={[
				redeemerTag
					? i18n._(CLAIMED_BY_DESCRIPTOR, {userTag: redeemerTag, date})
					: i18n._(CLAIMED_ON_DESCRIPTOR, {date}),
			]}
			purchasedAt={gift.purchased_at}
			data-flx="user.gift-inventory-tab.claimed-gift-row"
		/>
	);
});

const GiftInventoryTab: React.FC = observer(() => {
	const {i18n} = useLingui();
	const [gifts, setGifts] = useState<Array<GiftMetadata>>([]);
	const [loading, setLoading] = useState(true);
	const [error, setError] = useState(false);
	const focusShareCode = Gifts.inventoryFocusShareCode;
	const giftRedeemGate = canPerform(Users.currentUser, TierGatedActions.GIFT_REDEEM);
	const isGiftRedeemBlocked = !giftRedeemGate.allowed;
	const giftCodeForm = useForm<GiftCodeFormInputs>({defaultValues: {code: ''}});
	const fetchGifts = useCallback(async () => {
		if (isGiftRedeemBlocked) {
			setLoading(false);
			return;
		}
		try {
			setError(false);
			const userGifts = await GiftCommands.fetchUserGifts();
			setGifts(userGifts);
			setLoading(false);
		} catch (error) {
			logger.error('Failed to fetch user gifts', error);
			setError(true);
			setLoading(false);
		}
	}, [isGiftRedeemBlocked]);
	const handleGiftCodeSubmit = useCallback(
		async (data: GiftCodeFormInputs) => {
			const trimmedCode = data.code.trim();
			if (!trimmedCode) return;
			await GiftCommands.redeem(i18n, trimmedCode, currentInstanceTarget());
			giftCodeForm.reset();
			void fetchGifts();
		},
		[fetchGifts, giftCodeForm, i18n],
	);
	const {handleSubmit: handleGiftCodeSubmitForm, isSubmitting: isGiftCodeSubmitting} = useFormSubmit({
		form: giftCodeForm,
		onSubmit: handleGiftCodeSubmit,
		defaultErrorField: 'code',
	});
	useEffect(() => {
		void fetchGifts();
	}, [fetchGifts]);
	const hasGifts = gifts.length > 0;
	useEffect(() => {
		if (hasGifts && Users.getCurrentUser()?.hasUnreadGiftInventory) {
			UserCommands.update({has_unread_gift_inventory: false});
		}
	}, [hasGifts]);
	useEffect(() => {
		if (focusShareCode === null || loading) return;
		const timer = setTimeout(() => Gifts.focusInventoryGift(null), FOCUS_HIGHLIGHT_MS);
		return () => clearTimeout(timer);
	}, [focusShareCode, loading]);
	const readyGroups = useMemo(() => groupReadyGifts(gifts), [gifts]);
	const sharedGifts = useMemo(() => gifts.filter((gift) => gift.state === 'shared'), [gifts]);
	const claimedGifts = useMemo(() => gifts.filter((gift) => gift.state === 'redeemed'), [gifts]);
	const refresh = useCallback(() => void fetchGifts(), [fetchGifts]);
	if (!giftRedeemGate.allowed) {
		return <AccountGateSlate gate={giftRedeemGate} data-flx="user.gift-inventory-tab.account-gate-slate" />;
	}
	return (
		<SettingsTabContainer data-flx="user.gift-inventory-tab.settings-tab-container">
			<SettingsSection
				id="redeem-gift"
				title={<Trans>Redeem a gift</Trans>}
				data-flx="user.gift-inventory-tab.redeem-gift"
			>
				<Form
					form={giftCodeForm}
					onSubmit={handleGiftCodeSubmitForm}
					aria-label={i18n._(REDEEM_GIFT_CODE_FORM_DESCRIPTOR)}
					data-flx="user.gift-inventory-tab.form"
				>
					<Input
						data-flx="user.gift-inventory-tab.input"
						{...giftCodeForm.register('code', {
							required: i18n._(GIFT_CODE_IS_REQUIRED_DESCRIPTOR),
							minLength: {
								value: 1,
								message: i18n._(GIFT_CODE_CANNOT_BE_EMPTY_DESCRIPTOR),
							},
							maxLength: {
								value: 100,
								message: i18n._(GIFT_CODE_IS_TOO_LONG_DESCRIPTOR),
							},
						})}
						error={giftCodeForm.formState.errors.code?.message}
						label=""
						placeholder={i18n._(ENTER_GIFT_CODE_DESCRIPTOR)}
						autoFocus={false}
						minLength={1}
						maxLength={100}
						required={true}
						rightElement={
							<Button
								type="submit"
								variant="primary"
								compact
								fitContent
								submitting={isGiftCodeSubmitting}
								disabled={!giftCodeForm.watch('code')?.trim()}
								data-flx="user.gift-inventory-tab.redeem-button.submit"
							>
								<Trans>Redeem</Trans>
							</Button>
						}
					/>
				</Form>
			</SettingsSection>
			{loading && (
				<div className={styles.loadingContainer} data-flx="user.gift-inventory-tab.loading-container">
					<Spinner data-flx="user.gift-inventory-tab.spinner" />
				</div>
			)}
			{error && (
				<StatusSlate
					Icon={NetworkSlashIcon}
					title={i18n._(FAILED_TO_LOAD_GIFT_INVENTORY_DESCRIPTOR)}
					description={i18n._(PLEASE_TRY_AGAIN_LATER_DESCRIPTOR)}
					actions={[
						{
							text: i18n._(TRY_AGAIN_DESCRIPTOR),
							onClick: fetchGifts,
							variant: 'primary',
						},
					]}
					data-flx="user.gift-inventory-tab.status-slate--2"
				/>
			)}
			{!loading && !error && !hasGifts && (
				<StatusSlate
					Icon={GiftIcon}
					title={<Trans>No gifts yet</Trans>}
					description={i18n._(BUY_GIFT_FROM_PREMIUM_TAB_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
					actions={[
						{
							text: i18n._(GO_TO_PREMIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()}),
							onClick: () => ComponentBus.dispatch('USER_SETTINGS_TAB_SELECT', {tab: 'plutonium'}),
							variant: 'primary',
							fitContent: true,
						},
					]}
					data-flx="user.gift-inventory-tab.status-slate--3"
				/>
			)}
			{!loading && !error && readyGroups.length > 0 && (
				<SettingsSection
					id="ready-gifts"
					title={i18n._(READY_TO_SEND_DESCRIPTOR)}
					description={i18n._(READY_TO_SEND_HELP_DESCRIPTOR)}
					data-flx="user.gift-inventory-tab.ready-gifts"
				>
					<div className={styles.giftsList} data-flx="user.gift-inventory-tab.ready-list">
						{readyGroups.map((group) => (
							<ReadyGiftRow
								key={group.key}
								group={group}
								onChange={refresh}
								data-flx="user.gift-inventory-tab.ready-gift-row"
							/>
						))}
					</div>
				</SettingsSection>
			)}
			{!loading && !error && sharedGifts.length > 0 && (
				<SettingsSection
					id="purchased-gifts"
					title={i18n._(SHARED_DESCRIPTOR)}
					inlineActions
					actions={
						sharedGifts.length > 1 ? (
							<SentGiftsActions gifts={sharedGifts} data-flx="user.gift-inventory-tab.sent-gifts-actions" />
						) : undefined
					}
					data-flx="user.gift-inventory-tab.purchased-gifts"
				>
					<div className={styles.giftsList} data-flx="user.gift-inventory-tab.shared-list">
						{sharedGifts.map((gift) => (
							<SharedGiftRow
								key={gift.code}
								gift={gift}
								focused={focusShareCode !== null && gift.share_code === focusShareCode}
								onChange={refresh}
								data-flx="user.gift-inventory-tab.shared-gift-row"
							/>
						))}
					</div>
				</SettingsSection>
			)}
			{!loading && !error && claimedGifts.length > 0 && (
				<SettingsSection
					id="claimed-gifts"
					title={i18n._(CLAIMED_DESCRIPTOR)}
					description={i18n._(CLAIMED_HELP_DESCRIPTOR)}
					data-flx="user.gift-inventory-tab.claimed-gifts"
				>
					<div className={styles.giftsList} data-flx="user.gift-inventory-tab.claimed-list">
						{claimedGifts.map((gift) => (
							<ClaimedGiftRow key={gift.code} gift={gift} data-flx="user.gift-inventory-tab.claimed-gift-row" />
						))}
					</div>
				</SettingsSection>
			)}
		</SettingsTabContainer>
	);
});

export default GiftInventoryTab;
