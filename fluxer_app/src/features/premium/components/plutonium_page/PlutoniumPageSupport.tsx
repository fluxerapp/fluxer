// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {marketingUrl} from '@app/features/messaging/utils/MessagingUrlUtils';
import * as PlutoniumPageCommands from '@app/features/premium/commands/PlutoniumPageCommands';
import styles from '@app/features/premium/components/plutonium_page/PlutoniumPage.module.css';
import {
	PlutoniumPageIcon,
	type PlutoniumPageIconName,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageIcons';
import {FOUNDER_AVATAR} from '@app/features/premium/components/plutonium_page/PlutoniumPageMedia';
import {
	ABOUT_COMPANY_DESCRIPTOR,
	ABOUT_FOUNDER_ROLE_DESCRIPTOR,
	ABOUT_LINK_DESCRIPTOR,
	DONATE_BODY_DESCRIPTOR,
	DONATE_TITLE_DESCRIPTOR,
	FREE_ACCOUNT_TITLE_DESCRIPTOR,
	FREE_ANIMATED_ICON_DESCRIPTOR,
	FREE_CALLS_DESCRIPTOR,
	FREE_CHANNELS_DESCRIPTOR,
	FREE_COMMUNITIES_DESCRIPTOR,
	FREE_COMMUNITY_TITLE_DESCRIPTOR,
	FREE_EMOJIS_DESCRIPTOR,
	FREE_MESSAGE_LENGTH_DESCRIPTOR,
	FREE_NO_BOOSTS_DESCRIPTOR,
	FREE_ROLE_ICONS_DESCRIPTOR,
	FREE_ROLES_DESCRIPTOR,
	FREE_STICKERS_DESCRIPTOR,
	FREE_TITLE_DESCRIPTOR,
	GIFT_BODY_DESCRIPTOR,
	GIFT_PLUTONIUM_DESCRIPTOR,
	OPERATOR_PASS_BODY_DESCRIPTOR,
	OPERATOR_PASS_TITLE_DESCRIPTOR,
	PERK_ANIMATED_EMOJIS_DESCRIPTOR,
	PERK_CUSTOM_THEMES_DESCRIPTOR,
	SHOWCASE_UPLOAD_TITLE_DESCRIPTOR,
	SUPPORT_LEAD_DESCRIPTOR,
	SUPPORT_TITLE_DESCRIPTOR,
} from '@app/features/premium/components/plutonium_page/PlutoniumPageMessages';
import {resolveTierCount, resolveTierValue} from '@app/features/premium/components/plutonium_page/PlutoniumPagePerks';
import {isOperatorPassAvailable} from '@app/features/premium/utils/OperatorPassUtils';
import {getPremiumProductName} from '@app/features/premium/utils/PremiumUtils';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {
	MAX_GUILD_CHANNELS,
	MAX_GUILD_EMOJIS,
	MAX_GUILD_ROLES,
	MAX_GUILD_STICKERS,
} from '@fluxer/constants/src/LimitConstants';
import {useLingui} from '@lingui/react/macro';
import {ArrowSquareOutIcon, GiftIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

const WHY_PLUTONIUM_HELP_SLUG = 'why-plutonium';
const FOUNDER_NAME = 'Hampus Kraft';

export const PlutoniumPageAbout = observer(function PlutoniumPageAbout() {
	const {i18n} = useLingui();
	const helpUrl = Routes.helpArticle(WHY_PLUTONIUM_HELP_SLUG);
	return (
		<div className={styles.about} data-flx="premium.plutonium-page.about">
			<figure className={styles.quote} data-flx="premium.plutonium-page.about.quote">
				<blockquote className={styles.quoteBubble} data-flx="premium.plutonium-page.about.quote-bubble">
					<p className={styles.quoteText} data-flx="premium.plutonium-page.about.company">
						{i18n._(ABOUT_COMPANY_DESCRIPTOR)}
					</p>
				</blockquote>
				<figcaption className={styles.quoteAuthor} data-flx="premium.plutonium-page.about.quote-author">
					<img
						className={styles.quoteAvatar}
						src={FOUNDER_AVATAR.src}
						srcSet={FOUNDER_AVATAR.srcSet}
						width={FOUNDER_AVATAR.size}
						height={FOUNDER_AVATAR.size}
						alt=""
						loading="lazy"
						decoding="async"
						data-flx="premium.plutonium-page.about.quote-avatar"
					/>
					<span className={styles.quoteWho} data-flx="premium.plutonium-page.about.quote-who">
						<span className={styles.quoteName} data-flx="premium.plutonium-page.about.quote-name">
							{FOUNDER_NAME}
						</span>
						<span className={styles.quoteRole} data-flx="premium.plutonium-page.about.quote-role">
							{i18n._(ABOUT_FOUNDER_ROLE_DESCRIPTOR)}
						</span>
					</span>
				</figcaption>
			</figure>
			{helpUrl && (
				<p className={styles.aboutLink} data-flx="premium.plutonium-page.about.link-line">
					<FocusRing offset={-2} data-flx="premium.plutonium-page.about.link-focus-ring">
						<a
							className={styles.inlineLink}
							href={helpUrl}
							target="_blank"
							rel="noopener noreferrer"
							data-flx="premium.plutonium-page.about.link"
						>
							{i18n._(ABOUT_LINK_DESCRIPTOR)}
						</a>
					</FocusRing>
				</p>
			)}
		</div>
	);
});

function FreeItem({children}: {children: string}) {
	return (
		<li className={styles.freeItem} data-flx="premium.plutonium-page.free.item">
			<PlutoniumPageIcon
				name="check"
				className={styles.freeItemIcon}
				data-flx="premium.plutonium-page.free.item.icon"
			/>
			<span data-flx="premium.plutonium-page.free.item.text">{children}</span>
		</li>
	);
}

export const PlutoniumPageFree = observer(function PlutoniumPageFree() {
	const {i18n} = useLingui();
	const premiumProductName = getPremiumProductName();
	const communities = resolveTierCount('max_guilds', 'free');
	const messageLength = resolveTierCount('max_message_length', 'free');
	const uploadSize = resolveTierValue('max_attachment_file_size', 'free', i18n.locale);
	return (
		<section
			className={styles.section}
			aria-labelledby="plutonium-page-free-heading"
			data-flx="premium.plutonium-page.free"
		>
			<h2
				id="plutonium-page-free-heading"
				className={styles.sectionHeading}
				data-flx="premium.plutonium-page.free.title"
			>
				{i18n._(FREE_TITLE_DESCRIPTOR)}
			</h2>
			<div className={styles.freeGroups} data-flx="premium.plutonium-page.free.groups">
				<div className={styles.card} data-flx="premium.plutonium-page.free.account">
					<h3 className={styles.groupHeading} data-flx="premium.plutonium-page.free.account.title">
						{i18n._(FREE_ACCOUNT_TITLE_DESCRIPTOR)}
					</h3>
					<ul className={styles.freeList} data-flx="premium.plutonium-page.free.account.list">
						{communities !== null && (
							<FreeItem data-flx="premium.plutonium-page.free.account.communities">
								{i18n._(FREE_COMMUNITIES_DESCRIPTOR, {count: communities})}
							</FreeItem>
						)}
						{uploadSize !== null && (
							<FreeItem data-flx="premium.plutonium-page.free.account.upload">
								{i18n._(SHOWCASE_UPLOAD_TITLE_DESCRIPTOR, {size: uploadSize})}
							</FreeItem>
						)}
						{messageLength !== null && (
							<FreeItem data-flx="premium.plutonium-page.free.account.message-length">
								{i18n._(FREE_MESSAGE_LENGTH_DESCRIPTOR, {count: messageLength})}
							</FreeItem>
						)}
						<FreeItem data-flx="premium.plutonium-page.free.account.calls">{i18n._(FREE_CALLS_DESCRIPTOR)}</FreeItem>
						<FreeItem data-flx="premium.plutonium-page.free.account.animated-emojis">
							{i18n._(PERK_ANIMATED_EMOJIS_DESCRIPTOR)}
						</FreeItem>
						<FreeItem data-flx="premium.plutonium-page.free.account.themes">
							{i18n._(PERK_CUSTOM_THEMES_DESCRIPTOR)}
						</FreeItem>
					</ul>
				</div>
				<div className={styles.card} data-flx="premium.plutonium-page.free.community">
					<h3 className={styles.groupHeading} data-flx="premium.plutonium-page.free.community.title">
						{i18n._(FREE_COMMUNITY_TITLE_DESCRIPTOR)}
					</h3>
					<ul className={styles.freeList} data-flx="premium.plutonium-page.free.community.list">
						<FreeItem data-flx="premium.plutonium-page.free.community.emojis">
							{i18n._(FREE_EMOJIS_DESCRIPTOR, {count: MAX_GUILD_EMOJIS})}
						</FreeItem>
						<FreeItem data-flx="premium.plutonium-page.free.community.stickers">
							{i18n._(FREE_STICKERS_DESCRIPTOR, {count: MAX_GUILD_STICKERS})}
						</FreeItem>
						<FreeItem data-flx="premium.plutonium-page.free.community.role-icons">
							{i18n._(FREE_ROLE_ICONS_DESCRIPTOR)}
						</FreeItem>
						<FreeItem data-flx="premium.plutonium-page.free.community.animated-icon">
							{i18n._(FREE_ANIMATED_ICON_DESCRIPTOR)}
						</FreeItem>
						<FreeItem data-flx="premium.plutonium-page.free.community.roles">
							{i18n._(FREE_ROLES_DESCRIPTOR, {count: MAX_GUILD_ROLES})}
						</FreeItem>
						<FreeItem data-flx="premium.plutonium-page.free.community.channels">
							{i18n._(FREE_CHANNELS_DESCRIPTOR, {count: MAX_GUILD_CHANNELS})}
						</FreeItem>
					</ul>
				</div>
			</div>
			<p className={styles.noBoosts} data-flx="premium.plutonium-page.free.no-boosts">
				{i18n._(FREE_NO_BOOSTS_DESCRIPTOR, {premiumProductName})}
			</p>
		</section>
	);
});

function ExternalWay({
	icon,
	title,
	body,
	href,
	flx,
}: {
	icon: PlutoniumPageIconName;
	title: string;
	body: string;
	href: string;
	flx: string;
}) {
	return (
		<li className={styles.card} data-flx={`premium.plutonium-page.support.${flx}`}>
			<PlutoniumPageIcon name={icon} className={styles.wayIcon} data-flx="premium.plutonium-page.support.way-icon" />
			<FocusRing offset={-2} data-flx="premium.plutonium-page.support.way-focus-ring">
				<a
					className={styles.wayTitle}
					href={href}
					target="_blank"
					rel="noopener noreferrer"
					data-flx={`premium.plutonium-page.support.${flx}-link`}
				>
					<span data-flx="premium.plutonium-page.support.way-title-text">{title}</span>
					<ArrowSquareOutIcon
						weight="bold"
						className={styles.wayTitleIcon}
						aria-hidden="true"
						data-flx="premium.plutonium-page.support.way-title-icon"
					/>
				</a>
			</FocusRing>
			<p className={styles.wayBody} data-flx="premium.plutonium-page.support.way-body">
				{body}
			</p>
		</li>
	);
}

export const PlutoniumPageOtherWays = observer(function PlutoniumPageOtherWays({
	giftAvailable,
}: {
	giftAvailable: boolean;
}) {
	const {i18n} = useLingui();
	const productName = RuntimeConfig.productName;
	const premiumProductName = getPremiumProductName();
	return (
		<section
			className={styles.section}
			aria-labelledby="plutonium-page-support-heading"
			data-flx="premium.plutonium-page.support"
		>
			<h2
				id="plutonium-page-support-heading"
				className={styles.sectionHeading}
				data-flx="premium.plutonium-page.support.title"
			>
				{i18n._(SUPPORT_TITLE_DESCRIPTOR, {productName})}
			</h2>
			<p className={styles.sectionLead} data-flx="premium.plutonium-page.support.lead">
				{i18n._(SUPPORT_LEAD_DESCRIPTOR, {productName})}
			</p>
			<ul className={styles.ways} data-flx="premium.plutonium-page.support.ways">
				{isOperatorPassAvailable() && (
					<ExternalWay
						icon="certificate"
						title={i18n._(OPERATOR_PASS_TITLE_DESCRIPTOR)}
						body={i18n._(OPERATOR_PASS_BODY_DESCRIPTOR)}
						href={Routes.operatorPassInfo()}
						flx="operator-pass"
						data-flx="premium.plutonium-page.support.operator-pass-way"
					/>
				)}
				<ExternalWay
					icon="heart"
					title={i18n._(DONATE_TITLE_DESCRIPTOR)}
					body={i18n._(DONATE_BODY_DESCRIPTOR)}
					href={marketingUrl('donate')}
					flx="donate"
					data-flx="premium.plutonium-page.support.donate-way"
				/>
				{giftAvailable && (
					<li className={styles.card} data-flx="premium.plutonium-page.support.gift">
						<GiftIcon
							weight="fill"
							className={styles.wayIcon}
							aria-hidden="true"
							data-flx="premium.plutonium-page.support.gift-icon"
						/>
						<FocusRing offset={-2} data-flx="premium.plutonium-page.support.gift-focus-ring">
							<button
								type="button"
								className={styles.wayTitle}
								onClick={() => PlutoniumPageCommands.openGiftPlutoniumModal()}
								data-flx="premium.plutonium-page.support.gift-button"
							>
								<span data-flx="premium.plutonium-page.support.gift-title-text">
									{i18n._(GIFT_PLUTONIUM_DESCRIPTOR, {premiumProductName})}
								</span>
							</button>
						</FocusRing>
						<p className={styles.wayBody} data-flx="premium.plutonium-page.support.gift-body">
							{i18n._(GIFT_BODY_DESCRIPTOR, {premiumProductName})}
						</p>
					</li>
				)}
			</ul>
		</section>
	);
});
