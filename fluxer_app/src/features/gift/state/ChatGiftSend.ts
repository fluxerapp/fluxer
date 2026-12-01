// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import type {GiftDurationType} from '@app/features/gift/commands/GiftCommands';
import * as GiftCommands from '@app/features/gift/commands/GiftCommands';
import {giftShareUrl} from '@app/features/gift/utils/GiftUtils';
import * as MessageCommands from '@app/features/messaging/commands/MessageCommands';
import * as MessageSubmitUtils from '@app/features/messaging/utils/MessageSubmitUtils';
import Permission from '@app/features/permissions/state/Permission';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import Users from '@app/features/user/state/Users';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {fromTimestamp} from '@fluxer/snowflake/src/SnowflakeUtils';
import {i18n} from '@lingui/core';
import {observable, runInAction} from 'mobx';

const INTENT_STORAGE_KEY = 'Gifts:chatSendIntent';
const OFFERS_STORAGE_KEY = 'Gifts:chatSendOffers';
const INTENT_MAX_AGE_MS = 30 * 60 * 1000;
const CREATED_AT_SKEW_MS = 5 * 60 * 1000;

interface ChatGiftSendIntent {
	readonly channelId: string;
	readonly startedAt: number;
	readonly knownCodes: ReadonlyArray<string>;
}

export interface ChatGiftSendOffer {
	readonly codes: ReadonlyArray<string>;
	readonly duration_type: GiftDurationType;
	readonly duration_quantity: number;
}

type ChatGiftSendOffers = Record<string, ChatGiftSendOffer>;

const offersRevision = observable.box(0);
let detecting = false;
const sending = new Set<string>();

function readIntent(): ChatGiftSendIntent | null {
	const stored = AppStorage.getJSON<Partial<ChatGiftSendIntent>>(INTENT_STORAGE_KEY);
	if (typeof stored?.channelId !== 'string' || typeof stored.startedAt !== 'number') return null;
	if (Date.now() - stored.startedAt > INTENT_MAX_AGE_MS) {
		AppStorage.removeItem(INTENT_STORAGE_KEY);
		return null;
	}
	const knownCodes = Array.isArray(stored.knownCodes)
		? stored.knownCodes.filter((code) => typeof code === 'string')
		: [];
	return {channelId: stored.channelId, startedAt: stored.startedAt, knownCodes};
}

function readOffers(): ChatGiftSendOffers {
	const stored = AppStorage.getJSON<ChatGiftSendOffers>(OFFERS_STORAGE_KEY);
	return stored !== null && typeof stored === 'object' ? stored : {};
}

function writeOffers(offers: ChatGiftSendOffers): void {
	if (Object.keys(offers).length === 0) AppStorage.removeItem(OFFERS_STORAGE_KEY);
	else AppStorage.setJSON(OFFERS_STORAGE_KEY, offers);
	runInAction(() => offersRevision.set(offersRevision.get() + 1));
}

export function beginChatGiftSend(channelId: string): void {
	const startedAt = Date.now();
	AppStorage.setJSON(INTENT_STORAGE_KEY, {channelId, startedAt, knownCodes: []});
	void GiftCommands.fetchUserGifts()
		.then((gifts) => {
			if (readIntent()?.startedAt !== startedAt) return;
			AppStorage.setJSON(INTENT_STORAGE_KEY, {channelId, startedAt, knownCodes: gifts.map((gift) => gift.code)});
		})
		.catch(() => {});
}

export function clearChatGiftSend(): void {
	AppStorage.removeItem(INTENT_STORAGE_KEY);
}

export function hasPendingChatGiftSend(): boolean {
	return readIntent() !== null;
}

export function getChatGiftSendOffer(channelId: string): ChatGiftSendOffer | null {
	offersRevision.get();
	const offer = readOffers()[channelId];
	if (!offer || !Array.isArray(offer.codes) || offer.codes.length === 0) return null;
	return offer;
}

export function dismissChatGiftSendOffer(channelId: string): void {
	const {[channelId]: _dismissed, ...rest} = readOffers();
	writeOffers(rest);
}

function canSendTo(channelId: string): boolean {
	const channel = Channels.getChannel(channelId);
	if (!channel) return false;
	return channel.guildId == null || Permission.can(Permissions.SEND_MESSAGES, channel);
}

export async function detectPurchasedChatGift(): Promise<boolean> {
	const intent = readIntent();
	const currentUser = Users.getCurrentUser();
	if (intent === null || currentUser === undefined || detecting) return false;
	detecting = true;
	try {
		const known = new Set(intent.knownCodes);
		const gifts = await GiftCommands.fetchUserGifts();
		const purchased = gifts.filter(
			(gift) =>
				!known.has(gift.code) &&
				(gift.state === 'held' || gift.state === 'shared') &&
				gift.created_by.id === currentUser.id &&
				Date.parse(gift.created_at) >= intent.startedAt - CREATED_AT_SKEW_MS,
		);
		if (purchased.length === 0 || readIntent()?.startedAt !== intent.startedAt) return false;
		AppStorage.removeItem(INTENT_STORAGE_KEY);
		if (!canSendTo(intent.channelId)) return true;
		const [first] = purchased;
		writeOffers({
			...readOffers(),
			[intent.channelId]: {
				codes: purchased.map((gift) => gift.code),
				duration_type: first.duration_type,
				duration_quantity: first.duration_quantity,
			},
		});
		return true;
	} catch {
		return false;
	} finally {
		detecting = false;
	}
}

function postGiftLink(channelId: string, shareCode: string): void {
	const currentUser = Users.getCurrentUser();
	if (currentUser === undefined) return;
	const nonce = fromTimestamp(Date.now());
	if (!MessageCommands.reserveSend(channelId, nonce)) return;
	const message = MessageSubmitUtils.createOptimisticMessage(
		{content: giftShareUrl(shareCode), channelId, nonce, currentUser},
		[],
	);
	MessageCommands.createOptimistic(channelId, message.toJSON());
	void MessageCommands.send(channelId, {content: message.content, nonce, flags: message.flags});
}

export async function sendChatGiftSendOffer(channelId: string): Promise<void> {
	const offer = getChatGiftSendOffer(channelId);
	if (offer === null || sending.has(channelId)) return;
	sending.add(channelId);
	try {
		const held = new Set(
			(await GiftCommands.fetchUserGifts()).filter((gift) => gift.state === 'held').map((gift) => gift.code),
		);
		const codes = offer.codes.filter((code) => held.has(code));
		dismissChatGiftSendOffer(channelId);
		if (codes.length === 0 || !canSendTo(channelId)) return;
		const channel = Channels.getChannel(channelId);
		const recipientId = channel?.isDM() ? channel.getRecipientId() : undefined;
		if (!recipientId) {
			GiftCommands.openSendModal({channelId, giftCode: codes[0], purchased: true});
			return;
		}
		for (const code of codes) {
			await GiftCommands.updateClaimRules(i18n, code, {
				recipient_user_id: recipientId,
				guild_id: null,
				non_premium_only: false,
			});
			const linked = await GiftCommands.createLink(i18n, code, null);
			if (linked.share_code !== null) postGiftLink(channelId, linked.share_code);
		}
	} finally {
		sending.delete(channelId);
	}
}
