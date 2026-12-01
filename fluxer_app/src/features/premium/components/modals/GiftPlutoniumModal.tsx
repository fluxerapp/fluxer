// SPDX-License-Identifier: AGPL-3.0-or-later

import {PurchaseDisclaimer} from '@app/features/app/components/dialogs/components/PurchaseDisclaimer';
import {useCheckoutActions} from '@app/features/app/components/dialogs/components/plutonium/hooks/useCheckoutActions';
import {usePremiumData} from '@app/features/app/components/dialogs/components/plutonium/hooks/usePremiumData';
import * as Modal from '@app/features/app/components/dialogs/Modal';
import GeoIP from '@app/features/app/state/GeoIP';
import {beginChatGiftSend, clearChatGiftSend} from '@app/features/gift/state/ChatGiftSend';
import {
	CANCEL_DESCRIPTOR,
	ONE_MONTH_DURATION_DESCRIPTOR as ONE_MONTH_DESCRIPTOR,
	SAVE_PERCENT_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as PremiumCommands from '@app/features/premium/commands/PremiumCommands';
import {
	BusinessPurchaseField,
	businessPurchaseCnpj,
	CNPJ_INVALID_DESCRIPTOR,
} from '@app/features/premium/components/BusinessPurchaseField';
import styles from '@app/features/premium/components/modals/GiftPlutoniumModal.module.css';
import {usePurchaseAccountGate} from '@app/features/premium/hooks/usePurchaseAccountGate';
import {type GiftChoice, type GiftPlan, rememberGiftChoice} from '@app/features/premium/state/LastGiftChoice';
import PremiumState from '@app/features/premium/state/PremiumState';
import {
	BUY_GIFT_DESCRIPTOR,
	GIFT_PREMIUM_DESCRIPTOR,
	PAYMENT_DISPUTE_OPEN_DESCRIPTOR,
} from '@app/features/premium/utils/PremiumMessageDescriptors';
import {savingsPercent} from '@app/features/premium/utils/PremiumSavings';
import {areGiftPurchasesAvailable, getPremiumProductName} from '@app/features/premium/utils/PremiumUtils';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {Combobox} from '@app/features/ui/components/form/FormCombobox';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import Users from '@app/features/user/state/Users';
import * as LocaleUtils from '@app/features/user/utils/LocaleUtils';
import {type PurchaseBlockedReason, PurchaseBlockedReasons} from '@fluxer/constants/src/AccountTierConstants';
import {formatMinorUnitPrice} from '@fluxer/number_utils/src/PriceFormatting';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {MinusIcon, PlusIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useEffect, useMemo, useRef, useState} from 'react';

const GIFT_PLAN_MONTHS: Readonly<Record<GiftPlan, number>> = {gift_1_month: 1, gift_6_month: 6, gift_1_year: 12};
const GIFT_QUANTITY_LIMIT = 99;

const SIX_MONTHS_DESCRIPTOR = msg({
	message: '6 months',
	comment: 'Gift purchase dialog option for a six-month gift.',
});
const GIFT_QUANTITY_LABEL_DESCRIPTOR = msg({
	message: 'How many',
	comment: 'Accessible label of the control that sets how many gifts of the chosen length to buy in one purchase.',
});
const DECREASE_GIFT_QUANTITY_DESCRIPTOR = msg({
	message: 'One gift fewer',
	comment: 'Accessible label of the button that lowers the number of gifts to buy by one.',
});
const INCREASE_GIFT_QUANTITY_DESCRIPTOR = msg({
	message: 'One gift more',
	comment: 'Accessible label of the button that raises the number of gifts to buy by one.',
});
const BUY_GIFTS_DESCRIPTOR = msg({
	message: '{count, plural, one {Buy # gift for {total}} other {Buy # gifts for {total}}}',
	comment:
		'Checkout button in the gift purchase dialog when more than one gift is chosen. count is 2 or more and total is the formatted price of all of them.',
});

const ONE_YEAR_DESCRIPTOR = msg({
	message: '1 year',
	comment: 'Gift purchase dialog option for a one-year gift.',
});
const GIFT_PLAN_LABEL_DESCRIPTOR = msg({
	message: 'Gift length',
	comment: 'Accessible label of the gift length select in the gift purchase dialog.',
});
const GIFT_PLAN_OPTION_DESCRIPTOR = msg({
	message: '{length} for {price}',
	comment:
		'Accessible name of one option in the gift length select, such as "1 year for $49.99". length is the gift length and price is a formatted price.',
});
const GIFTS_UNAVAILABLE_DESCRIPTOR = msg({
	message: "Gifts aren't available right now.",
	comment: 'Message in the gift purchase dialog when gifts cannot be bought.',
});
const CLAIM_TO_GIFT_DESCRIPTOR = msg({
	message: 'Claim your account to buy gifts.',
	comment: 'Note in the gift purchase dialog for unclaimed accounts.',
});
const VERIFY_TO_GIFT_DESCRIPTOR = msg({
	message: 'Confirm your email to buy gifts.',
	comment: 'Note in the gift purchase dialog for accounts without a verified email.',
});
const BLOCKED_NOTES: Readonly<Record<PurchaseBlockedReason, MessageDescriptor>> = {
	[PurchaseBlockedReasons.UNCLAIMED]: CLAIM_TO_GIFT_DESCRIPTOR,
	[PurchaseBlockedReasons.EMAIL_UNVERIFIED]: VERIFY_TO_GIFT_DESCRIPTOR,
};

const PRICE_PLACEHOLDER = '...';

interface PlanOption {
	value: GiftPlan;
	label: string;
	name: string;
	price: string;
}

export interface GiftPlutoniumModalProps {
	chatChannelId?: string;
	initialChoice?: GiftChoice | null;
}

export const GiftPlutoniumModal = observer(({chatChannelId, initialChoice}: GiftPlutoniumModalProps) => {
	const {i18n} = useLingui();
	const currentUser = Users.currentUser;
	const premiumState = PremiumState.loadedForUserId === currentUser?.id ? PremiumState.state : null;
	const countryCode = GeoIP.countryCode;
	const {priceIds, giftMonthlyPrice, giftSixMonthPrice, giftYearlyPrice} = usePremiumData({premiumState});
	const {loadingCheckout, handleSelectPlan} = useCheckoutActions(priceIds, countryCode, MobileLayout.enabled);
	const [plan, setPlan] = useState<GiftPlan>(initialChoice?.plan ?? 'gift_1_year');
	const [requestedQuantity, setQuantity] = useState(initialChoice?.quantity ?? 1);
	const [quantityDraft, setQuantityDraft] = useState<string | null>(null);
	const decreaseRef = useRef<HTMLButtonElement | null>(null);
	const increaseRef = useRef<HTMLButtonElement | null>(null);
	const maxQuantity = Math.min(GIFT_QUANTITY_LIMIT, Math.max(1, Math.floor(priceIds?.gift_max_quantity ?? 1)));
	const quantity = Math.min(requestedQuantity, maxQuantity);
	const hasSixMonth = priceIds?.gift_6_month != null;
	const selectedPlan: GiftPlan = plan === 'gift_6_month' && !hasSixMonth ? 'gift_1_year' : plan;
	const [isBusiness, setIsBusiness] = useState(false);
	const [cnpj, setCnpj] = useState('');
	const [cnpjError, setCnpjError] = useState<string | null>(null);
	const brazil = countryCode?.toUpperCase() === 'BR' || priceIds?.currency === 'BRL';
	useEffect(() => {
		if (!currentUser?.id) return;
		void PremiumCommands.refreshPremiumState(countryCode ?? undefined);
	}, [countryCode, currentUser?.id]);
	const accountGate = usePurchaseAccountGate();
	const buy = () => {
		const companyCnpj = businessPurchaseCnpj(isBusiness, brazil, cnpj);
		if (companyCnpj === null) {
			setCnpjError(i18n._(CNPJ_INVALID_DESCRIPTOR));
			return;
		}
		accountGate.start(() => {
			if (chatChannelId) beginChatGiftSend(chatChannelId);
			else clearChatGiftSend();
			rememberGiftChoice({plan: selectedPlan, quantity});
			void handleSelectPlan(selectedPlan, {isBusiness, cnpj: companyCnpj, quantity});
		});
	};
	const userPurchaseDisabled = premiumState?.effective.premium_purchase_disabled === true;
	const giftsAvailable = areGiftPurchasesAvailable(priceIds, userPurchaseDisabled);
	const accountBlockedNote =
		accountGate.blockedReason !== null ? i18n._(BLOCKED_NOTES[accountGate.blockedReason]) : null;
	const blockedNote =
		accountBlockedNote ??
		(premiumState?.effective.payment_dispute_open === true ? i18n._(PAYMENT_DISPUTE_OPEN_DESCRIPTOR) : null);
	const pricesLoaded =
		giftMonthlyPrice !== PRICE_PLACEHOLDER &&
		giftYearlyPrice !== PRICE_PLACEHOLDER &&
		(!hasSixMonth || giftSixMonthPrice !== PRICE_PLACEHOLDER);
	const planAmounts: Readonly<Record<GiftPlan, number | null | undefined>> = {
		gift_1_month: priceIds?.gift_1_month_amount_minor,
		gift_6_month: priceIds?.gift_6_month_amount_minor,
		gift_1_year: priceIds?.gift_1_year_amount_minor,
	};
	const savingsFor = (option: GiftPlan) =>
		savingsPercent(priceIds?.gift_1_month_amount_minor, planAmounts[option], GIFT_PLAN_MONTHS[option]);
	const selectedAmount = planAmounts[selectedPlan];
	const total =
		quantity > 1 && selectedAmount != null
			? formatMinorUnitPrice(
					selectedAmount * quantity,
					priceIds?.gift_currency,
					LocaleUtils.getCurrentLocale(),
					premiumState?.pricing.country_code,
				)
			: null;
	const options = useMemo<ReadonlyArray<PlanOption>>(() => {
		const plans: Array<{value: GiftPlan; name: string; price: string}> = [
			{value: 'gift_1_year', name: i18n._(ONE_YEAR_DESCRIPTOR), price: giftYearlyPrice},
			...(hasSixMonth
				? [{value: 'gift_6_month' as const, name: i18n._(SIX_MONTHS_DESCRIPTOR), price: giftSixMonthPrice}]
				: []),
			{value: 'gift_1_month', name: i18n._(ONE_MONTH_DESCRIPTOR), price: giftMonthlyPrice},
		];
		return plans.map((plan) => ({
			...plan,
			label: i18n._(GIFT_PLAN_OPTION_DESCRIPTOR, {length: plan.name, price: plan.price}),
		}));
	}, [giftMonthlyPrice, giftSixMonthPrice, giftYearlyPrice, hasSixMonth, i18n]);
	const renderPlan = (option: PlanOption | null, showSaving: boolean) => {
		if (!option) return null;
		const saving = showSaving ? savingsFor(option.value) : null;
		return (
			<span className={styles.option} data-flx="premium.gift-plutonium-modal.option">
				<span className={styles.optionName} data-flx="premium.gift-plutonium-modal.option-name">
					<span data-flx="premium.gift-plutonium-modal.option-length">{option.name}</span>
					{saving != null && (
						<span className={styles.saving} data-flx="premium.gift-plutonium-modal.saving">
							{i18n._(SAVE_PERCENT_DESCRIPTOR, {percent: saving})}
						</span>
					)}
				</span>
				<span className={styles.optionPrice} data-flx="premium.gift-plutonium-modal.option-price">
					{option.price}
				</span>
			</span>
		);
	};
	const changeQuantity = (next: number) => {
		const clamped = Math.min(maxQuantity, Math.max(1, next));
		if (clamped === quantity) return;
		setQuantity(clamped);
		if (clamped <= 1) increaseRef.current?.focus();
		else if (clamped >= maxQuantity) decreaseRef.current?.focus();
	};
	const typeQuantity = (value: string) => {
		const digits = value.replace(/\D/g, '');
		if (digits === '') {
			setQuantityDraft('');
			return;
		}
		setQuantityDraft(null);
		setQuantity(Math.min(maxQuantity, Math.max(1, Number.parseInt(digits, 10))));
	};
	const title = i18n._(GIFT_PREMIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()});
	return (
		<Modal.Root size="small" centered data-flx="premium.gift-plutonium-modal.modal-root">
			<Modal.Header title={title} data-flx="premium.gift-plutonium-modal.modal-header" />
			<Modal.Content data-flx="premium.gift-plutonium-modal.modal-content">
				<Modal.ContentLayout data-flx="premium.gift-plutonium-modal.content-layout">
					{giftsAvailable ? (
						<>
							<div className={styles.planRow} data-flx="premium.gift-plutonium-modal.plan-row">
								<div className={styles.planSelect} data-flx="premium.gift-plutonium-modal.plan-select">
									<Combobox<GiftPlan, PlanOption>
										aria-label={i18n._(GIFT_PLAN_LABEL_DESCRIPTOR)}
										value={selectedPlan}
										options={options}
										onChange={setPlan}
										disabled={loadingCheckout}
										renderOption={(option) => renderPlan(option, true)}
										renderValue={(option) => renderPlan(option, false)}
										data-flx="premium.gift-plutonium-modal.combobox.set-plan"
									/>
								</div>
								{maxQuantity > 1 && (
									<div
										className={styles.stepper}
										role="group"
										aria-label={i18n._(GIFT_QUANTITY_LABEL_DESCRIPTOR)}
										data-flx="premium.gift-plutonium-modal.stepper"
									>
										<Button
											ref={decreaseRef}
											square
											compact
											variant="ghost"
											icon={<MinusIcon weight="bold" data-flx="premium.gift-plutonium-modal.minus-icon" />}
											aria-label={i18n._(DECREASE_GIFT_QUANTITY_DESCRIPTOR)}
											disabled={loadingCheckout || quantity <= 1}
											onClick={() => changeQuantity(quantity - 1)}
											data-flx="premium.gift-plutonium-modal.button.decrease"
										/>
										<input
											className={styles.quantityValue}
											type="text"
											inputMode="numeric"
											maxLength={String(maxQuantity).length}
											aria-label={i18n._(GIFT_QUANTITY_LABEL_DESCRIPTOR)}
											value={quantityDraft ?? String(quantity)}
											disabled={loadingCheckout}
											onChange={(event) => typeQuantity(event.target.value)}
											onBlur={() => setQuantityDraft(null)}
											onKeyDown={(event) => {
												if (event.key === 'ArrowUp' || event.key === 'ArrowDown') {
													event.preventDefault();
													setQuantityDraft(null);
													changeQuantity(quantity + (event.key === 'ArrowUp' ? 1 : -1));
												}
											}}
											data-flx="premium.gift-plutonium-modal.quantity-value"
										/>
										<Button
											ref={increaseRef}
											square
											compact
											variant="ghost"
											icon={<PlusIcon weight="bold" data-flx="premium.gift-plutonium-modal.plus-icon" />}
											aria-label={i18n._(INCREASE_GIFT_QUANTITY_DESCRIPTOR)}
											disabled={loadingCheckout || quantity >= maxQuantity}
											onClick={() => changeQuantity(quantity + 1)}
											data-flx="premium.gift-plutonium-modal.button.increase"
										/>
									</div>
								)}
							</div>
							<BusinessPurchaseField
								checked={isBusiness}
								disabled={loadingCheckout}
								onChange={setIsBusiness}
								cnpj={
									brazil
										? {
												value: cnpj,
												error: cnpjError,
												onChange: (value) => {
													setCnpj(value);
													setCnpjError(null);
												},
											}
										: undefined
								}
								hideHintUntilChecked
								data-flx="premium.gift-plutonium-modal.business-purchase-field"
							/>
							{blockedNote && (
								<p className={styles.note} role="note" data-flx="premium.gift-plutonium-modal.blocked-note">
									{blockedNote}
								</p>
							)}
							<PurchaseDisclaimer align="left" data-flx="premium.gift-plutonium-modal.disclaimer" />
						</>
					) : (
						<Modal.Description data-flx="premium.gift-plutonium-modal.unavailable">
							{i18n._(GIFTS_UNAVAILABLE_DESCRIPTOR)}
						</Modal.Description>
					)}
				</Modal.ContentLayout>
			</Modal.Content>
			{giftsAvailable ? (
				<Modal.Footer data-flx="premium.gift-plutonium-modal.modal-footer">
					<Button onClick={ModalCommands.pop} variant="secondary" data-flx="premium.gift-plutonium-modal.button.cancel">
						{i18n._(CANCEL_DESCRIPTOR)}
					</Button>
					<Button
						onClick={buy}
						submitting={loadingCheckout}
						disabled={blockedNote != null || !pricesLoaded}
						variant="primary"
						data-flx="premium.gift-plutonium-modal.button.buy"
					>
						{total ? i18n._(BUY_GIFTS_DESCRIPTOR, {count: quantity, total}) : i18n._(BUY_GIFT_DESCRIPTOR)}
					</Button>
				</Modal.Footer>
			) : (
				<Modal.DismissFooter data-flx="premium.gift-plutonium-modal.dismiss-footer" />
			)}
		</Modal.Root>
	);
});
