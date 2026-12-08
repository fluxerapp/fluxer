// SPDX-License-Identifier: AGPL-3.0-or-later

import {BACK_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import '@app/app/fonts/radio_canada_big/radio-canada-big.css';
import {Routes} from '@app/app/Routes';
import {useCheckoutActions} from '@app/features/app/components/dialogs/components/plutonium/hooks/useCheckoutActions';
import {usePremiumData} from '@app/features/app/components/dialogs/components/plutonium/hooks/usePremiumData';
import GeoIP from '@app/features/app/state/GeoIP';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {getLocaleDirection} from '@app/features/i18n/utils/LocaleDirection';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import * as PlutoniumPageCommands from '@app/features/premium/commands/PlutoniumPageCommands';
import * as PremiumCommands from '@app/features/premium/commands/PremiumCommands';
import styles from '@app/features/premium/components/plutonium_page/PlutoniumPage.module.css';
import {PlutoniumPageAtom} from '@app/features/premium/components/plutonium_page/PlutoniumPageAtom';
import {
	PlutoniumPageBanner,
	type PlutoniumPageBannerAction,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageBanner';
import {PlutoniumPageButton} from '@app/features/premium/components/plutonium_page/PlutoniumPageButton';
import {heroArtFor} from '@app/features/premium/components/plutonium_page/PlutoniumPageMedia';
import {
	CLOSING_BODY_DESCRIPTOR,
	CLOSING_GIFT_BODY_DESCRIPTOR,
	GIFT_GRACE_DESCRIPTOR,
	GIFT_PLUTONIUM_DESCRIPTOR,
	GIFTED_THANKS_DESCRIPTOR,
	GRACE_DESCRIPTOR,
	HERO_LEAD_DESCRIPTOR,
	LAPSED_DESCRIPTOR,
	MEMBER_DESCRIPTOR,
	MEMBER_THANKS_DESCRIPTOR,
	MONTHLY_PLAN_DESCRIPTOR,
	MONTHLY_PRICE_DESCRIPTOR,
	PAGE_LABEL_DESCRIPTOR,
	PREMIUM_INFO_LINK_DESCRIPTOR,
	PRICE_SAVING_DESCRIPTOR,
	REDEEM_GIFT_CODE_DESCRIPTOR,
	REDEEM_ONLY_DESCRIPTOR,
	SUBSCRIBE_MONTHLY_DESCRIPTOR,
	SUBSCRIBE_YEARLY_DESCRIPTOR,
	TAG_FOOTNOTE_DESCRIPTOR,
	TAG_FOOTNOTE_LINK_DESCRIPTOR,
	TAG_FOOTNOTE_VISIONARY_DESCRIPTOR,
	VISIONARY_THANKS_DESCRIPTOR,
	YEARLY_PLAN_DESCRIPTOR,
	YEARLY_PRICE_DESCRIPTOR,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageMessages';
import {PlutoniumPagePerks} from '@app/features/premium/components/plutonium_page/PlutoniumPagePerks';
import {
	resolvePurchaseBlockedNote,
	resolvePurchaseSurface,
} from '@app/features/premium/components/plutonium_page/PlutoniumPagePurchases';
import {
	PlutoniumPageAbout,
	PlutoniumPageFree,
	PlutoniumPageOtherWays,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageSupport';
import {usePurchaseAccountGate} from '@app/features/premium/hooks/usePurchaseAccountGate';
import PremiumState from '@app/features/premium/state/PremiumState';
import {forgetPurchaseIntent, type PurchasePlan, peekPurchaseIntent} from '@app/features/premium/state/PurchaseIntent';
import {MANAGE_SUBSCRIPTION_DESCRIPTOR} from '@app/features/premium/utils/PremiumMessageDescriptors';
import {savingsPercent as computeSavingsPercent} from '@app/features/premium/utils/PremiumSavings';
import {getPremiumProductFullName, getPremiumProductName} from '@app/features/premium/utils/PremiumUtils';
import {getSubscriptionStatus} from '@app/features/premium/utils/SubscriptionStatus';
import {getPremiumPageVariables} from '@app/features/theme/utils/InstanceBrandColors';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import Users from '@app/features/user/state/Users';
import * as LocaleUtils from '@app/features/user/utils/LocaleUtils';
import {getFormattedLongDate} from '@fluxer/date_utils/src/DateFormatting';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {GiftIcon, TicketIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useRef, useState} from 'react';

const PLAN_INTENT_UNAVAILABLE_DESCRIPTOR = msg({
	message: "Purchases aren't available for your account right now.",
	comment: 'Toast when someone arrives from a subscribe link but purchases are not available for this account.',
});
const GIFT_INTENT_UNAVAILABLE_DESCRIPTOR = msg({
	message: "Gifts aren't available for your account right now.",
	comment: 'Toast when someone arrives from a gift link but gift purchases are not available for this account.',
});

const FOOTNOTE_ID = 'plutonium-page-tag-footnote';
const PLACEHOLDER_PRICE = '...';

function splitTemplate(text: string, token: string): [string, string] {
	const index = text.indexOf(token);
	if (index === -1) return [text, ''];
	return [text.slice(0, index), text.slice(index + token.length)];
}

export const PlutoniumPage = observer(function PlutoniumPage() {
	const {i18n} = useLingui();
	const currentUser = Users.currentUser;
	const premiumState = PremiumState.loadedForUserId === currentUser?.id ? PremiumState.state : null;
	const locale = LocaleUtils.getCurrentLocale();
	const countryCode = GeoIP.countryCode;
	const isMobile = MobileLayout.enabled;
	const scrollerRef = useRef<HTMLDivElement | null>(null);
	const heroRef = useRef<HTMLElement | null>(null);
	const [pendingPlan, setPendingPlan] = useState<PurchasePlan | null>(null);
	const subscriptionStatus = getSubscriptionStatus(currentUser, premiumState);
	const {priceIds, monthlyPrice, yearlyPrice} = usePremiumData({premiumState});
	const {loadingCheckout, handleSelectPlan} = useCheckoutActions(priceIds, countryCode, isMobile, {
		hasGiftTime: subscriptionStatus.isGiftSubscription,
	});
	useEffect(() => {
		if (!currentUser?.id) return;
		void PremiumCommands.refreshPremiumState(countryCode ?? undefined);
	}, [countryCode, currentUser?.id]);
	useEffect(() => {
		if (!loadingCheckout) setPendingPlan(null);
	}, [loadingCheckout]);
	const accountGate = usePurchaseAccountGate();
	const paymentDisputeOpen = premiumState?.effective.payment_dispute_open === true;
	const purchaseDisabled = accountGate.blockedReason !== null || paymentDisputeOpen;
	const userPurchaseDisabled = premiumState?.effective.premium_purchase_disabled === true;
	const hasBillingRelationship = subscriptionStatus.hasEverPurchased || premiumState?.billing.subscription != null;
	const isMember = subscriptionStatus.shouldShowPremiumCard;
	const isSelfHosted = RuntimeConfig.isSelfHosted();
	const {purchasesAvailable, giftPurchasesAvailable, canSubscribe, heroMode} = resolvePurchaseSurface({
		priceIds,
		userPurchaseDisabled,
		isMember,
		canStartSubscription: subscriptionStatus.canStartSubscription,
		hasBillingRelationship,
	});
	const savingsPercent = computeSavingsPercent(priceIds?.monthly_amount_minor, priceIds?.yearly_amount_minor, 12);
	const purchaseBlockedNote = resolvePurchaseBlockedNote(i18n, accountGate.blockedReason, paymentDisputeOpen);
	const startCheckout = useCallback(
		(plan: PurchasePlan, onDismiss?: () => void) => {
			if (purchaseDisabled || loadingCheckout) return;
			const checkout = () => {
				setPendingPlan(plan);
				void handleSelectPlan(plan);
			};
			accountGate.start(checkout, onDismiss);
		},
		[accountGate, handleSelectPlan, loadingCheckout, purchaseDisabled],
	);
	const purchaseIntentCheckedRef = useRef(false);
	useEffect(() => {
		if (purchaseIntentCheckedRef.current || priceIds == null || currentUser?.id == null) return;
		purchaseIntentCheckedRef.current = true;
		const intendedPlan = peekPurchaseIntent();
		if (intendedPlan === null) return;
		const gift = intendedPlan === 'gift_1_month' || intendedPlan === 'gift_1_year';
		if (purchaseDisabled || !(gift ? giftPurchasesAvailable : purchasesAvailable)) {
			forgetPurchaseIntent();
			ToastCommands.createToast({
				type: 'info',
				children: i18n._(gift ? GIFT_INTENT_UNAVAILABLE_DESCRIPTOR : PLAN_INTENT_UNAVAILABLE_DESCRIPTOR),
			});
			return;
		}
		startCheckout(intendedPlan, forgetPurchaseIntent);
	}, [priceIds, currentUser?.id, startCheckout, purchaseDisabled, giftPurchasesAvailable, purchasesAvailable, i18n]);
	const scrollToId = useCallback((id: string, block: ScrollLogicalPosition = 'start') => {
		const target = scrollerRef.current?.querySelector<HTMLElement>(`#${id}`);
		target?.scrollIntoView({behavior: 'smooth', block});
	}, []);
	const handleFootnoteClick = useCallback(
		(event: React.MouseEvent<HTMLAnchorElement>) => {
			event.preventDefault();
			scrollToId(FOOTNOTE_ID, 'center');
		},
		[scrollToId],
	);
	const handleBack = useCallback(() => {
		const history = RouterUtils.getHistory();
		if (history && window.history.length > 1) {
			window.history.back();
			return;
		}
		RouterUtils.transitionTo(Routes.ME);
	}, []);
	if (!currentUser) return null;
	const pricesLoaded = monthlyPrice !== PLACEHOLDER_PRICE && yearlyPrice !== PLACEHOLDER_PRICE;
	const priceSavingText =
		savingsPercent != null && savingsPercent > 0 ? i18n._(PRICE_SAVING_DESCRIPTOR, {percent: savingsPercent}) : null;
	const giftButton = giftPurchasesAvailable ? (
		<PlutoniumPageButton
			variant="secondary"
			onClick={() => PlutoniumPageCommands.openGiftPlutoniumModal()}
			data-flx="premium.plutonium-page.hero.gift"
		>
			{i18n._(GIFT_PLUTONIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
		</PlutoniumPageButton>
	) : null;
	const memberLead = (() => {
		if (subscriptionStatus.isVisionary && !isSelfHosted) return i18n._(VISIONARY_THANKS_DESCRIPTOR);
		if (subscriptionStatus.gracePeriodInfo.showExpiredState) {
			return i18n._(LAPSED_DESCRIPTOR, {premiumProductName: getPremiumProductName()});
		}
		if (subscriptionStatus.isGiftGrace) {
			return i18n._(GIFT_GRACE_DESCRIPTOR, {premiumProductName: getPremiumProductName()});
		}
		if (subscriptionStatus.gracePeriodInfo.isInGracePeriod) return i18n._(GRACE_DESCRIPTOR);
		if (subscriptionStatus.isGiftSubscription && subscriptionStatus.actualPremiumUntil) {
			return i18n._(GIFTED_THANKS_DESCRIPTOR, {
				premiumProductName: getPremiumProductName(),
				date: getFormattedLongDate(subscriptionStatus.actualPremiumUntil, locale),
			});
		}
		return i18n._(isSelfHosted ? MEMBER_DESCRIPTOR : MEMBER_THANKS_DESCRIPTOR, {
			premiumProductName: getPremiumProductName(),
		});
	})();
	let closingBody: string | null = null;
	if (subscriptionStatus.isGiftSubscription) {
		closingBody = i18n._(CLOSING_GIFT_BODY_DESCRIPTOR);
	} else if (!isSelfHosted) {
		closingBody = i18n._(CLOSING_BODY_DESCRIPTOR, {productName: RuntimeConfig.productName});
	}
	const premiumInfoUrl = isSelfHosted ? RuntimeConfig.appPublic.branding.premium_info_url : null;
	const pageColors = getPremiumPageVariables(isSelfHosted ? RuntimeConfig.appPublic.branding.premium_page_color : null);
	const heroArt = heroArtFor(isSelfHosted);
	const visionaryHelpUrl = Routes.helpArticle('visionary');
	const [visionaryBefore, visionaryAfter] = splitTemplate(
		i18n._(TAG_FOOTNOTE_VISIONARY_DESCRIPTOR, {productName: RuntimeConfig.productName, visionaryLink: '\u0000'}),
		'\u0000',
	);
	const footnote = RuntimeConfig.usesUniqueUsernames ? null : (
		<p id={FOOTNOTE_ID} className={styles.footnote} data-flx="premium.plutonium-page.footnote">
			<span data-flx="premium.plutonium-page.footnote.tags">{`* ${i18n._(TAG_FOOTNOTE_DESCRIPTOR)}`}</span>
			{visionaryHelpUrl && (
				<>
					<span data-flx="premium.plutonium-page.footnote.visionary-before">{` ${visionaryBefore}`}</span>
					<FocusRing offset={-2} data-flx="premium.plutonium-page.footnote.visionary-focus-ring">
						<a
							className={styles.inlineLink}
							href={visionaryHelpUrl}
							target="_blank"
							rel="noopener noreferrer"
							data-flx="premium.plutonium-page.footnote.visionary-link"
						>
							{i18n._(TAG_FOOTNOTE_LINK_DESCRIPTOR)}
						</a>
					</FocusRing>
					<span data-flx="premium.plutonium-page.footnote.visionary-after">{visionaryAfter}</span>
				</>
			)}
		</p>
	);
	const renderPlan = (plan: 'yearly' | 'monthly') => {
		const yearly = plan === 'yearly';
		const [before, after] = yearly
			? splitTemplate(i18n._(YEARLY_PRICE_DESCRIPTOR, {yearlyPrice: '\u0000'}), '\u0000')
			: splitTemplate(i18n._(MONTHLY_PRICE_DESCRIPTOR, {monthlyPrice: '\u0000'}), '\u0000');
		const note = yearly ? priceSavingText : null;
		return (
			<div className={clsx(styles.plan, yearly && styles.planYearly)} data-flx={`premium.plutonium-page.plan.${plan}`}>
				<h2 className={styles.planName} data-flx="premium.plutonium-page.plan.name">
					{i18n._(yearly ? YEARLY_PLAN_DESCRIPTOR : MONTHLY_PLAN_DESCRIPTOR)}
				</h2>
				<p
					className={clsx(styles.planPrice, !pricesLoaded && styles.pending)}
					aria-hidden={pricesLoaded ? undefined : true}
					dir={getLocaleDirection(i18n.locale)}
					data-flx="premium.plutonium-page.plan.price"
				>
					{before && (
						<span className={styles.pricePeriod} data-flx="premium.plutonium-page.plan.price-before">
							{before}
						</span>
					)}
					<span className={styles.priceAmount} data-flx="premium.plutonium-page.plan.price-amount">
						{yearly ? yearlyPrice : monthlyPrice}
					</span>
					{after && (
						<span className={styles.pricePeriod} data-flx="premium.plutonium-page.plan.price-after">
							{after}
						</span>
					)}
				</p>
				<p
					className={clsx(styles.planNote, !note && styles.planNoteEmpty, !pricesLoaded && styles.pending)}
					aria-hidden={note ? undefined : true}
					data-flx="premium.plutonium-page.plan.note"
				>
					{note}
				</p>
				<PlutoniumPageButton
					variant={yearly ? 'primary' : 'secondary'}
					onClick={() => startCheckout(plan)}
					disabled={purchaseDisabled}
					loading={loadingCheckout && pendingPlan === plan}
					data-flx={`premium.plutonium-page.hero.subscribe-${plan}`}
				>
					{i18n._(yearly ? SUBSCRIBE_YEARLY_DESCRIPTOR : SUBSCRIBE_MONTHLY_DESCRIPTOR)}
				</PlutoniumPageButton>
			</div>
		);
	};
	const renderPanel = () => {
		if (heroMode === 'member' || heroMode === 'redeem-only') {
			const member = heroMode === 'member';
			return (
				<div className={clsx(styles.panel, styles.panelSimple)} data-flx="premium.plutonium-page.panel">
					<p className={styles.panelLead} data-flx="premium.plutonium-page.hero.lead">
						{member ? memberLead : i18n._(REDEEM_ONLY_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
					</p>
					<div className={styles.panelActions} data-flx="premium.plutonium-page.hero.actions">
						{member ? (
							<>
								<PlutoniumPageButton
									variant="primary"
									onClick={PlutoniumPageCommands.openSubscriptionSettings}
									directional
									data-flx="premium.plutonium-page.hero.manage"
								>
									{i18n._(MANAGE_SUBSCRIPTION_DESCRIPTOR)}
								</PlutoniumPageButton>
								{giftButton}
							</>
						) : (
							<PlutoniumPageButton
								variant="primary"
								onClick={PlutoniumPageCommands.openGiftInventorySettings}
								directional
								data-flx="premium.plutonium-page.hero.redeem"
							>
								{i18n._(REDEEM_GIFT_CODE_DESCRIPTOR)}
							</PlutoniumPageButton>
						)}
					</div>
				</div>
			);
		}
		return (
			<div className={styles.panel} data-flx="premium.plutonium-page.panel">
				<div className={styles.plans} data-flx="premium.plutonium-page.plans">
					{renderPlan('yearly')}
					{renderPlan('monthly')}
				</div>
				<div className={styles.panelFoot} data-flx="premium.plutonium-page.panel.foot">
					{purchaseBlockedNote && (
						<p className={styles.notice} role="note" data-flx="premium.plutonium-page.hero.purchase-blocked">
							{purchaseBlockedNote}
						</p>
					)}
					<div className={styles.panelLinks} data-flx="premium.plutonium-page.panel.links">
						<FocusRing offset={-2} data-flx="premium.plutonium-page.panel.redeem-focus-ring">
							<button
								type="button"
								className={styles.textButton}
								onClick={PlutoniumPageCommands.openGiftInventorySettings}
								data-flx="premium.plutonium-page.hero.redeem-link"
							>
								<TicketIcon
									weight="fill"
									className={styles.textButtonIcon}
									aria-hidden="true"
									data-flx="premium.plutonium-page.panel.redeem-icon"
								/>
								<span data-flx="premium.plutonium-page.panel.redeem-text">{i18n._(REDEEM_GIFT_CODE_DESCRIPTOR)}</span>
							</button>
						</FocusRing>
						{isSelfHosted && giftPurchasesAvailable && (
							<FocusRing offset={-2} data-flx="premium.plutonium-page.panel.gift-focus-ring">
								<button
									type="button"
									className={styles.textButton}
									onClick={() => PlutoniumPageCommands.openGiftPlutoniumModal()}
									data-flx="premium.plutonium-page.hero.gift-link"
								>
									<GiftIcon
										weight="fill"
										className={styles.textButtonIcon}
										aria-hidden="true"
										data-flx="premium.plutonium-page.panel.gift-icon"
									/>
									<span data-flx="premium.plutonium-page.panel.gift-text">
										{i18n._(GIFT_PLUTONIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
									</span>
								</button>
							</FocusRing>
						)}
					</div>
				</div>
			</div>
		);
	};
	let bannerAction: PlutoniumPageBannerAction | null = null;
	let bannerStatus: string | null = null;
	if (heroMode === 'member') {
		bannerAction = {
			label: i18n._(MANAGE_SUBSCRIPTION_DESCRIPTOR),
			onClick: PlutoniumPageCommands.openSubscriptionSettings,
			disabled: false,
		};
	} else if (heroMode === 'redeem-only') {
		bannerAction = {
			label: i18n._(REDEEM_GIFT_CODE_DESCRIPTOR),
			onClick: PlutoniumPageCommands.openGiftInventorySettings,
			disabled: false,
		};
	} else {
		bannerAction = {
			label: i18n._(SUBSCRIBE_YEARLY_DESCRIPTOR),
			onClick: () => startCheckout('yearly'),
			disabled: purchaseDisabled || loadingCheckout,
		};
		if (pricesLoaded) bannerStatus = i18n._(YEARLY_PRICE_DESCRIPTOR, {yearlyPrice});
	}
	let heroLead: string | null = null;
	if (heroMode === 'member-purchase') heroLead = memberLead;
	else if (heroMode === 'purchase' && !isSelfHosted) {
		heroLead = i18n._(HERO_LEAD_DESCRIPTOR, {
			premiumProductName: getPremiumProductName(),
			productName: RuntimeConfig.productName,
		});
	}
	return (
		<div
			className={styles.root}
			style={(pageColors ?? undefined) as React.CSSProperties | undefined}
			role="main"
			aria-label={i18n._(PAGE_LABEL_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
			data-flx="premium.plutonium-page.root"
		>
			<div ref={scrollerRef} className={styles.scroller} data-flx="premium.plutonium-page.scroller">
				<PlutoniumPageBanner
					scrollerRef={scrollerRef}
					heroRef={heroRef}
					artSrc={heroArt.src}
					title={getPremiumProductName()}
					status={bannerStatus}
					action={bannerAction}
					back={isMobile ? {label: i18n._(BACK_DESCRIPTOR), onClick: handleBack} : null}
					data-flx="premium.plutonium-page.plutonium-page.plutonium-page-banner"
				/>
				{isMobile && (
					<div className={styles.mobileBar} data-flx="premium.plutonium-page.mobile-bar">
						<FocusRing offset={-2} data-flx="premium.plutonium-page.plutonium-page.focus-ring--3">
							<button
								type="button"
								className={styles.backButton}
								onClick={handleBack}
								aria-label={i18n._(BACK_DESCRIPTOR)}
								data-flx="premium.plutonium-page.mobile-bar.back"
							>
								<ArrowLeftIcon
									weight="bold"
									className={styles.backIcon}
									aria-hidden="true"
									data-flx="premium.plutonium-page.plutonium-page.back-icon"
								/>
							</button>
						</FocusRing>
					</div>
				)}
				<section ref={heroRef} className={styles.heroWrap} data-flx="premium.plutonium-page.hero">
					<div className={styles.hero} data-flx="premium.plutonium-page.hero.band">
						<PlutoniumPageAtom
							art={heroArt}
							live={!isSelfHosted}
							data-flx="premium.plutonium-page.plutonium-page.plutonium-page-atom"
						/>
						<h1 className={styles.displayHeading} data-flx="premium.plutonium-page.hero.title">
							{getPremiumProductFullName()}
						</h1>
						{heroLead && (
							<p className={styles.heroLead} data-flx="premium.plutonium-page.hero.lead">
								{heroLead}
							</p>
						)}
						{premiumInfoUrl && (
							<p className={styles.heroLead} data-flx="premium.plutonium-page.hero.premium-info">
								<FocusRing offset={-2} data-flx="premium.plutonium-page.hero.premium-info-focus-ring">
									<a
										className={styles.inlineLink}
										href={premiumInfoUrl}
										target="_blank"
										rel="noopener noreferrer"
										data-flx="premium.plutonium-page.hero.premium-info-link"
									>
										{i18n._(PREMIUM_INFO_LINK_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
									</a>
								</FocusRing>
							</p>
						)}
					</div>
					{renderPanel()}
				</section>
				<div className={styles.sections} data-flx="premium.plutonium-page.sections">
					{!isSelfHosted && <PlutoniumPageAbout data-flx="premium.plutonium-page.about-section" />}
					<PlutoniumPagePerks
						footnoteId={FOOTNOTE_ID}
						onFootnoteClick={handleFootnoteClick}
						footnote={footnote}
						data-flx="premium.plutonium-page.perks-section"
					/>
					{!isSelfHosted && <PlutoniumPageFree data-flx="premium.plutonium-page.free-section" />}
					{!isSelfHosted && (
						<PlutoniumPageOtherWays
							giftAvailable={giftPurchasesAvailable}
							data-flx="premium.plutonium-page.support-section"
						/>
					)}
					{canSubscribe && closingBody && (
						<p className={styles.closing} data-flx="premium.plutonium-page.closing">
							{closingBody}
						</p>
					)}
				</div>
			</div>
		</div>
	);
});
