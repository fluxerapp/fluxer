// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {CONTINUE_TO_APP_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import {giftIdentity} from '@app/features/auth/flow/AuthResourceIdentity';
import identityStyles from '@app/features/auth/flow/AuthResourceIdentity.module.css';
import {AuthActions, AuthStep, type AuthStepIdentity} from '@app/features/auth/flow/AuthStep';
import type {ResourceAuthPageConfig} from '@app/features/auth/flow/ResourceAuthPages';
import type {Gift} from '@app/features/gift/commands/GiftCommands';
import * as GiftCommands from '@app/features/gift/commands/GiftCommands';
import Gifts from '@app/features/gift/state/Gifts';
import {GIFT_NOT_FOUND_TITLE_DESCRIPTOR} from '@app/features/gift/utils/GiftMessageDescriptors';
import {getPremiumGiftDurationText} from '@app/features/gift/utils/GiftUtils';
import {setPathQueryParams} from '@app/features/messaging/utils/MessagingUrlUtils';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {Button} from '@app/features/ui/button/Button';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {useEffect, useMemo} from 'react';

const CLAIM_GIFT_DESCRIPTOR = msg({message: 'Claim gift', comment: 'Action label on the gift redemption flow.'});
const GIFT_EXPIRED_STATUS_DESCRIPTOR = msg({
	message: 'This gift expired',
	comment: 'Heading on a gift link that can no longer be claimed because it expired.',
});
const GIFT_ALREADY_CLAIMED_STATUS_DESCRIPTOR = msg({
	message: 'This gift was already claimed',
	comment: 'Heading on a gift link that someone already claimed.',
});
const GIFT_CLAIMED_FROM_SENDER_DESCRIPTOR = msg({
	message: "{sender}'s gift of {duration} was already claimed. Ask them if that's a mistake.",
	comment:
		'Line under the heading on a gift link that someone already claimed. duration is what the gift was, such as 1 month of Plutonium. sender is the display name of the person who sent it.',
});
const GIFT_EXPIRED_FROM_SENDER_DESCRIPTOR = msg({
	message: "{sender}'s gift of {duration} expired. Ask them for a new link.",
	comment:
		'Line under the heading on a gift link that expired before anyone claimed it. duration is what the gift was, such as 1 month of Plutonium. sender is the display name of the person who sent it.',
});
const GIFT_CLAIMED_DESCRIPTOR = msg({
	message: 'This gift of {duration} was already claimed.',
	comment:
		'Line under the heading on a gift link that someone already claimed, when the sender is unknown. duration is what the gift was, such as 1 month of Plutonium.',
});
const GIFT_EXPIRED_DESCRIPTOR = msg({
	message: 'This gift of {duration} expired before anyone claimed it.',
	comment:
		'Line under the heading on a gift link that expired, when the sender is unknown. duration is what the gift was, such as 1 month of Plutonium.',
});

function UnclaimableGiftState({
	gift,
	identity,
	prefix,
}: {
	readonly gift: Gift;
	readonly identity: AuthStepIdentity;
	readonly prefix: string;
}) {
	const {i18n} = useLingui();
	const sender = gift.created_by ? NicknameUtils.getDisplayName(gift.created_by) : null;
	const duration = getPremiumGiftDurationText(i18n, gift);
	return (
		<AuthStep
			media={
				<span className={identityStyles.tileInactive} data-flx={`${prefix}.unclaimable.media`}>
					{identity.media}
				</span>
			}
			title={i18n._(gift.redeemed ? GIFT_ALREADY_CLAIMED_STATUS_DESCRIPTOR : GIFT_EXPIRED_STATUS_DESCRIPTOR)}
			subtitle={
				sender === null
					? i18n._(gift.redeemed ? GIFT_CLAIMED_DESCRIPTOR : GIFT_EXPIRED_DESCRIPTOR, {duration})
					: i18n._(gift.redeemed ? GIFT_CLAIMED_FROM_SENDER_DESCRIPTOR : GIFT_EXPIRED_FROM_SENDER_DESCRIPTOR, {
							duration,
							sender,
						})
			}
			subtitleRole="status"
			single
			focusHeading
			data-flx={`${prefix}.unclaimable`}
		>
			<AuthActions
				primary={
					<Button
						onClick={() =>
							RouterUtils.transitionTo(setPathQueryParams(Routes.LOGIN, {redirect_to: Routes.giftRegister(gift.code)}))
						}
						data-flx={`${prefix}.unclaimable.sign-in`}
					>
						{i18n._(CONTINUE_TO_APP_DESCRIPTOR, {productName: RuntimeConfig.productName})}
					</Button>
				}
				data-flx={`${prefix}.unclaimable.actions`}
			/>
		</AuthStep>
	);
}

export const giftAuthPageConfig: ResourceAuthPageConfig<Gift> = {
	kind: 'gift',
	dataFlxPrefix: (mode) => `expressions.gift-${mode}-page`,
	useResource: (code, snapshot) => {
		const target = useMemo(() => instanceTargetFromSnapshot(snapshot), [snapshot.apiCodeVersion, snapshot.apiEndpoint]);
		const state = Gifts.getGift(code, target);
		useEffect(() => {
			if (!Gifts.getGift(code, target) && code) void GiftCommands.fetchWithCoalescing(code, target).catch(() => {});
		}, [code, target]);
		return {loading: !state || state.loading, error: Boolean(state?.error), resource: state?.data ?? null};
	},
	identity: (i18n, gift) => giftIdentity(i18n, gift, true),
	renderBlockingState: (gift, identity, prefix) =>
		gift.redeemed || gift.expired ? (
			<UnclaimableGiftState
				gift={gift}
				identity={identity}
				prefix={prefix}
				data-flx="expressions.gift-auth-page-config.render-blocking-state.unclaimable-gift-state"
			/>
		) : null,
	documentTitle: (i18n) => i18n._(CLAIM_GIFT_DESCRIPTOR),
	errorTitle: (i18n) => i18n._(GIFT_NOT_FOUND_TITLE_DESCRIPTOR),
	errorText: <Trans>This gift link is invalid.</Trans>,
	registerPath: Routes.giftRegister,
	loginPath: (code, redirect) =>
		redirect ? setPathQueryParams(Routes.giftLogin(code), {redirect_to: redirect}) : Routes.giftLogin(code),
	redirectPath: (code, redirect) => setPathQueryParams(Routes.giftRegister(code), {redirect_to: redirect}),
	fallbackRedirectPath: () => '/',
	registerRedirectPath: () => '/',
	onComplete: (code, _i18n, snapshot) => GiftCommands.openAcceptModal(code, instanceTargetFromSnapshot(snapshot)),
	submitLabel: <Trans>Create account to claim gift</Trans>,
};
