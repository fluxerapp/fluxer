// SPDX-License-Identifier: AGPL-3.0-or-later

import {GenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModal';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import {promptForAccountTier} from '@app/features/auth/utils/AccountTierPrompt';
import DeveloperOptions from '@app/features/devtools/state/DeveloperOptions';
import {GiftAcceptModal} from '@app/features/expressions/components/modals/GiftAcceptModal';
import {GiftSendToFriendModal} from '@app/features/expressions/components/modals/GiftSendToFriendModal';
import {GiftSendModal, type GiftSendModalProps} from '@app/features/gift/components/GiftSendModal';
import Gifts from '@app/features/gift/state/Gifts';
import {
	FAILED_TO_REDEEM_GIFT_DESCRIPTOR,
	GIFT_ALREADY_REDEEMED_TITLE_DESCRIPTOR,
	GIFT_BUSY_DESCRIPTOR,
	GIFT_NOT_FOUND_TITLE_DESCRIPTOR,
	GIFT_UPDATE_FAILED_TITLE_DESCRIPTOR,
} from '@app/features/gift/utils/GiftMessageDescriptors';
import {extractGiftCode, getGiftClaimErrorText} from '@app/features/gift/utils/GiftUtils';
import {TRY_AGAIN_IN_A_MOMENT_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {type InstanceHTTPTarget, instanceRequest} from '@app/features/platform/transport/InstanceHTTP';
import {http} from '@app/features/platform/transport/RestTransport';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import Users from '@app/features/user/state/Users';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {MS_PER_DAY} from '@fluxer/date_utils/src/DateConstants';
import type {UserPartial} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const GIFT_REDEEMED_SUCCESSFULLY_DESCRIPTOR = msg({
	message: 'Gift redeemed!',
	comment: 'Success toast after a gift code is successfully redeemed.',
});
const INVALID_GIFT_CODE_DESCRIPTOR = msg({
	comment: 'Gift redemption error modal title for an invalid or already used code.',
	message: 'Invalid gift code',
});
const THIS_GIFT_CODE_IS_INVALID_OR_HAS_ALREADY_BEEN_REDEEMED_DESCRIPTOR = msg({
	comment: 'Gift redemption error modal body for an invalid or already used code.',
	message: 'This code is invalid or already used.',
});
const THIS_GIFT_CODE_HAS_ALREADY_BEEN_REDEEMED_DESCRIPTOR = msg({
	comment: 'Gift redemption error modal body for a code that was already redeemed.',
	message: 'This code was already redeemed.',
});
const THIS_GIFT_CODE_COULD_NOT_BE_FOUND_DESCRIPTOR = msg({
	comment: 'Gift redemption error modal body for a code that does not exist.',
	message: "This code doesn't exist.",
});
const WE_COULDN_T_REDEEM_THIS_GIFT_CODE_PLEASE_TRY_AGAIN_DESCRIPTOR = msg({
	comment: 'Generic gift redemption error modal body. Keep calm and concise.',
	message: "Couldn't redeem this gift. Try again.",
});

interface ApiErrorResponse {
	code?: string;
	message?: string;
	errors?: Record<string, unknown>;
}

const logger = new Logger('Gifts');
const MOCK_USER_PARTIAL: UserPartial = {
	id: '000000000000000000',
	username: 'MockUser',
	discriminator: '0000',
	global_name: null,
	avatar: null,
	avatar_color: null,
	flags: 0,
};

export type GiftDurationType = 'days' | 'weeks' | 'months' | 'years';

function mapLegacyDurationMonthsToFields(durationMonths: number): {
	duration_type: GiftDurationType;
	duration_quantity: number;
} {
	if (durationMonths !== 0 && durationMonths % 12 === 0) {
		return {
			duration_type: 'years',
			duration_quantity: durationMonths / 12,
		};
	}
	return {
		duration_type: 'months',
		duration_quantity: durationMonths,
	};
}

function currentUserPartial(): UserPartial {
	const currentUser = Users.getCurrentUser();
	return currentUser
		? {
				id: currentUser.id,
				username: currentUser.username,
				discriminator: currentUser.discriminator,
				global_name: currentUser.globalName,
				avatar: currentUser.avatar,
				avatar_color: currentUser.avatarColor ?? null,
				flags: currentUser.flags,
			}
		: MOCK_USER_PARTIAL;
}

function errorCode(error: HttpError): string | undefined {
	return (error.body as ApiErrorResponse | undefined)?.code;
}

function giftErrorModal(title: string, message: string): void {
	ModalCommands.push(
		modal(() => (
			<GenericErrorModal
				title={title}
				message={message}
				data-flx="gift.gift-commands.gift-error-modal.generic-error-modal"
			/>
		)),
	);
}

async function offerGiftToFriend(code: string): Promise<void> {
	const ownGift = await fetchUserGifts()
		.then((gifts) => gifts.find((gift) => gift.code === code && gift.share_code !== code) ?? null)
		.catch(() => null);
	if (ownGift) {
		openSendModal({giftCode: ownGift.code});
		return;
	}
	ModalCommands.push(
		modal(() => (
			<GiftSendToFriendModal
				code={code}
				data-flx="gift.gift-commands.handle-redeem-failure.gift-send-to-friend-modal"
			/>
		)),
	);
}

function handleRedeemFailure(i18n: I18n, code: string, target: InstanceHTTPTarget, error: HttpError): void {
	const claimErrorText = getGiftClaimErrorText(i18n, errorCode(error), Gifts.getGift(code, target)?.data ?? null);
	if (claimErrorText !== null) {
		void Gifts.refetchGift(code, target);
		giftErrorModal(i18n._(FAILED_TO_REDEEM_GIFT_DESCRIPTOR), claimErrorText);
		return;
	}
	switch (errorCode(error)) {
		case APIErrorCodes.CANNOT_REDEEM_PLUTONIUM_WITH_VISIONARY:
			void offerGiftToFriend(code);
			break;
		case APIErrorCodes.UNKNOWN_GIFT_CODE:
			Gifts.markAsInvalid(code, target);
			giftErrorModal(
				i18n._(INVALID_GIFT_CODE_DESCRIPTOR),
				i18n._(THIS_GIFT_CODE_IS_INVALID_OR_HAS_ALREADY_BEEN_REDEEMED_DESCRIPTOR),
			);
			break;
		case APIErrorCodes.GIFT_CODE_ALREADY_REDEEMED:
			Gifts.markAsRedeemed(code, target);
			giftErrorModal(
				i18n._(GIFT_ALREADY_REDEEMED_TITLE_DESCRIPTOR),
				i18n._(THIS_GIFT_CODE_HAS_ALREADY_BEEN_REDEEMED_DESCRIPTOR),
			);
			break;
		default:
			if (error.status === 404) {
				Gifts.markAsInvalid(code, target);
				giftErrorModal(i18n._(GIFT_NOT_FOUND_TITLE_DESCRIPTOR), i18n._(THIS_GIFT_CODE_COULD_NOT_BE_FOUND_DESCRIPTOR));
			} else {
				giftErrorModal(
					i18n._(FAILED_TO_REDEEM_GIFT_DESCRIPTOR),
					i18n._(WE_COULDN_T_REDEEM_THIS_GIFT_CODE_PLEASE_TRY_AGAIN_DESCRIPTOR),
				);
			}
	}
}

function fallbackRedeemFailure(i18n: I18n): void {
	giftErrorModal(
		i18n._(FAILED_TO_REDEEM_GIFT_DESCRIPTOR),
		i18n._(WE_COULDN_T_REDEEM_THIS_GIFT_CODE_PLEASE_TRY_AGAIN_DESCRIPTOR),
	);
}

function mockGiftMetadata(): Array<GiftMetadata> {
	const userPartial = currentUserPartial();
	const now = new Date();
	const sevenDaysAgo = new Date(now.getTime() - 7 * MS_PER_DAY);
	const twoDaysAgo = new Date(now.getTime() - 2 * MS_PER_DAY);
	const durationMonths = DeveloperOptions.mockGiftDurationMonths ?? 12;
	const isRedeemed = DeveloperOptions.mockGiftRedeemed ?? false;
	const duration = mapLegacyDurationMonthsToFields(durationMonths);
	return [
		{
			code: 'MOCK-GIFT-TEST-1234',
			duration_type: duration.duration_type,
			duration_quantity: duration.duration_quantity,
			created_at: sevenDaysAgo.toISOString(),
			purchased_at: sevenDaysAgo.toISOString(),
			created_by: userPartial,
			redeemed_at: isRedeemed ? twoDaysAgo.toISOString() : null,
			redeemed_by: isRedeemed ? userPartial : null,
			state: isRedeemed ? 'redeemed' : 'held',
			share_code: null,
			link_expires_at: null,
			rules: EMPTY_GIFT_CLAIM_RULES,
		},
	];
}

export interface GiftClaimGuild {
	id: string;
	name: string;
	icon: string | null;
}

export interface GiftClaimRules {
	recipient: UserPartial | null;
	guild: GiftClaimGuild | null;
	non_premium_only: boolean;
}

export const EMPTY_GIFT_CLAIM_RULES: GiftClaimRules = Object.freeze({
	recipient: null,
	guild: null,
	non_premium_only: false,
});

export interface Gift {
	code: string;
	duration_type: GiftDurationType;
	duration_quantity: number;
	redeemed: boolean;
	created_by?: UserPartial | null;
	rules: GiftClaimRules;
	expired: boolean;
}

export type GiftShareState = 'held' | 'shared' | 'expired' | 'redeemed';

export interface GiftMetadata {
	code: string;
	duration_type: GiftDurationType;
	duration_quantity: number;
	created_at: string;
	purchased_at: string;
	created_by: UserPartial;
	redeemed_at: string | null;
	redeemed_by: UserPartial | null;
	state: GiftShareState;
	share_code: string | null;
	link_expires_at: string | null;
	rules: GiftClaimRules;
}

type GiftWire = Omit<Gift, 'rules' | 'expired'> & Partial<Pick<Gift, 'rules' | 'expired'>>;
type GiftMetadataWire = Omit<GiftMetadata, 'purchased_at' | 'state' | 'share_code' | 'link_expires_at' | 'rules'> &
	Partial<Pick<GiftMetadata, 'purchased_at' | 'state' | 'share_code' | 'link_expires_at' | 'rules'>>;

function normaliseGift(gift: GiftWire): Gift {
	return {...gift, rules: gift.rules ?? EMPTY_GIFT_CLAIM_RULES, expired: gift.expired ?? false};
}

function normaliseGiftMetadata(gift: GiftMetadataWire): GiftMetadata {
	const redeemed = gift.redeemed_at != null;
	const legacyShareCode = redeemed ? null : gift.code;
	return {
		...gift,
		purchased_at: gift.purchased_at ?? gift.created_at,
		state: gift.state ?? (redeemed ? 'redeemed' : 'shared'),
		share_code: gift.share_code === undefined ? legacyShareCode : gift.share_code,
		link_expires_at: gift.link_expires_at ?? null,
		rules: gift.rules ?? EMPTY_GIFT_CLAIM_RULES,
	};
}

export interface GiftClaimRulesUpdate {
	recipient_user_id: string | null;
	guild_id: string | null;
	non_premium_only: boolean;
}

export const GIFT_LINK_EXPIRY_SECONDS = Object.freeze([3600, 86400, 604800, 2592000] as const);
export type GiftLinkExpirySeconds = (typeof GIFT_LINK_EXPIRY_SECONDS)[number];

export async function fetch(rawCode: string, target: InstanceHTTPTarget): Promise<Gift> {
	const code = extractGiftCode(rawCode);
	try {
		const response = await instanceRequest<GiftWire>({method: 'GET', path: Endpoints.GIFT(code), target});
		const gift = normaliseGift(response.body);
		logger.debug('Gift fetched', {code});
		return gift;
	} catch (error) {
		logger.error('Gift fetch failed', error);
		throw error;
	}
}

export async function fetchWithCoalescing(rawCode: string, target: InstanceHTTPTarget): Promise<Gift> {
	return Gifts.fetchGift(extractGiftCode(rawCode), target);
}

export async function openAcceptModal(rawCode: string, target: InstanceHTTPTarget): Promise<void> {
	const code = extractGiftCode(rawCode);
	void fetchWithCoalescing(code, target).catch(() => {});
	ModalCommands.pushWithKey(
		modal(() => (
			<GiftAcceptModal code={code} target={target} data-flx="gift.gift-commands.open-accept-modal.gift-accept-modal" />
		)),
		giftAcceptModalKey(code),
	);
}

export function openSendModal(props: GiftSendModalProps): void {
	ModalCommands.push(
		modal(() => <GiftSendModal {...props} data-flx="gift.gift-commands.open-send-modal.gift-send-modal" />),
	);
}

function giftAcceptModalKey(code: string): string {
	return `gift-accept-${code}`;
}

export async function redeem(i18n: I18n, rawCode: string, target: InstanceHTTPTarget): Promise<void> {
	const code = extractGiftCode(rawCode);
	try {
		await instanceRequest({method: 'POST', path: Endpoints.GIFT_REDEEM(code), target});
		logger.debug('Gift redeemed', {code});
		Gifts.markAsRedeemed(code, target);
		ModalCommands.popWithKey(giftAcceptModalKey(code));
		ToastCommands.success(i18n._(GIFT_REDEEMED_SUCCESSFULLY_DESCRIPTOR));
	} catch (error) {
		logger.error('Gift redeem failed', error);
		const retry = () => void redeem(i18n, rawCode, target).catch(() => {});
		if (!promptForAccountTier(error, retry)) {
			if (error instanceof HttpError) {
				handleRedeemFailure(i18n, code, target, error);
			} else {
				fallbackRedeemFailure(i18n);
			}
		}
		throw error;
	}
}

export async function fetchUserGifts(): Promise<Array<GiftMetadata>> {
	if (DeveloperOptions.mockGiftInventory) {
		logger.debug('Returning mock user gifts', {count: 1});
		return mockGiftMetadata();
	}
	try {
		const response = await http.get<Array<GiftMetadataWire>>(Endpoints.USER_GIFTS);
		const gifts = response.body.map(normaliseGiftMetadata);
		logger.debug('User gifts fetched', {count: gifts.length});
		return gifts;
	} catch (error) {
		logger.error('User gifts fetch failed', error);
		throw error;
	}
}

function showGiftUpdateFailure(i18n: I18n, error: unknown): void {
	const code = error instanceof HttpError ? errorCode(error) : undefined;
	let message: string;
	if (code === APIErrorCodes.STRIPE_GIFT_REDEMPTION_IN_PROGRESS) {
		message = i18n._(GIFT_BUSY_DESCRIPTOR);
	} else if (code === APIErrorCodes.GIFT_CODE_ALREADY_REDEEMED) {
		message = i18n._(THIS_GIFT_CODE_HAS_ALREADY_BEEN_REDEEMED_DESCRIPTOR);
	} else if (code === APIErrorCodes.UNKNOWN_GIFT_CODE) {
		message = i18n._(THIS_GIFT_CODE_COULD_NOT_BE_FOUND_DESCRIPTOR);
	} else {
		message = i18n._(TRY_AGAIN_IN_A_MOMENT_DESCRIPTOR);
	}
	giftErrorModal(i18n._(GIFT_UPDATE_FAILED_TITLE_DESCRIPTOR), message);
}

async function manageGift(
	i18n: I18n,
	action: string,
	code: string,
	request: () => Promise<{body: GiftMetadataWire}>,
): Promise<GiftMetadata> {
	try {
		const response = await request();
		logger.debug(action, {code});
		return normaliseGiftMetadata(response.body);
	} catch (error) {
		logger.error(`${action} failed`, error);
		showGiftUpdateFailure(i18n, error);
		throw error;
	}
}

export function updateClaimRules(i18n: I18n, code: string, rules: GiftClaimRulesUpdate): Promise<GiftMetadata> {
	return manageGift(i18n, 'Gift claim rules updated', code, () =>
		http.patch<GiftMetadataWire>(Endpoints.USER_GIFT(code), {body: rules}),
	);
}

export function createLink(i18n: I18n, code: string, expiresIn: GiftLinkExpirySeconds | null): Promise<GiftMetadata> {
	return manageGift(i18n, 'Gift link created', code, () =>
		http.post<GiftMetadataWire>(Endpoints.USER_GIFT_LINK(code), {body: {expires_in: expiresIn}}),
	);
}

export function stopLink(i18n: I18n, code: string): Promise<GiftMetadata> {
	return manageGift(i18n, 'Gift link stopped', code, () =>
		http.delete<GiftMetadataWire>(Endpoints.USER_GIFT_LINK(code)),
	);
}

export interface GiftBulkLinkRequest {
	duration_type: GiftDurationType;
	duration_quantity: number;
	count: number;
	guild_id: string | null;
	non_premium_only: boolean;
	expires_in: GiftLinkExpirySeconds | null;
	idempotency_key: string;
}

export interface GiftBulkLinkResult {
	requested: number;
	gifts: Array<GiftMetadata>;
}

export async function createLinks(i18n: I18n, request: GiftBulkLinkRequest): Promise<GiftBulkLinkResult> {
	try {
		const response = await http.post<{requested: number; gifts: Array<GiftMetadataWire>}>(Endpoints.USER_GIFT_LINKS, {
			body: {
				duration_type: request.duration_type,
				duration_quantity: request.duration_quantity,
				count: request.count,
				guild_id: request.guild_id,
				non_premium_only: request.non_premium_only,
				expires_in: request.expires_in,
				idempotency_key: request.idempotency_key,
			},
		});
		const gifts = response.body.gifts.map(normaliseGiftMetadata);
		logger.debug('Gift links created', {requested: response.body.requested, created: gifts.length});
		return {requested: response.body.requested, gifts};
	} catch (error) {
		logger.error('Gift links failed', error);
		showGiftUpdateFailure(i18n, error);
		throw error;
	}
}
