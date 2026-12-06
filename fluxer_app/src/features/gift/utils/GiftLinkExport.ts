// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GiftMetadata, GiftShareState} from '@app/features/gift/commands/GiftCommands';
import {GIFT_LINK_EXPIRED_SHORT_DESCRIPTOR} from '@app/features/gift/utils/GiftMessageDescriptors';
import {getGiftLengthText, getGiftRuleLines, giftShareUrl} from '@app/features/gift/utils/GiftUtils';
import {NEVER_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {downloadTextFile} from '@app/features/platform/utils/DownloadFile';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const LENGTH_COLUMN_DESCRIPTOR = msg({
	message: 'Length',
	comment: 'Column heading in the downloaded spreadsheet of gift links. The gift length, such as "1 month".',
});
const LINK_COLUMN_DESCRIPTOR = msg({
	message: 'Link',
	comment: 'Column heading in the downloaded spreadsheet of gift links. The gift link.',
});
const PURCHASED_COLUMN_DESCRIPTOR = msg({
	message: 'Purchased',
	comment:
		'Column heading in the downloaded spreadsheet of gift links. The date and time each gift was bought, in UTC.',
});
const RULES_COLUMN_DESCRIPTOR = msg({
	message: 'Who can claim it',
	comment: 'Column heading in the downloaded spreadsheet of gift links. Who can claim each gift, in plain words.',
});
const EXPIRES_COLUMN_DESCRIPTOR = msg({
	message: 'Link stops working',
	comment:
		'Column heading in the downloaded spreadsheet of gift links. The date and time the link stops working, or "Never".',
});
const STATUS_COLUMN_DESCRIPTOR = msg({
	message: 'Status',
	comment: 'Column heading in the downloaded spreadsheet of gift links. Whether each gift was claimed.',
});
const STATUS_SENT_DESCRIPTOR = msg({
	message: 'Not claimed yet',
	comment: 'Status of a gift in the downloaded spreadsheet of gift links. The link works and nobody has claimed it.',
});
const STATUS_CLAIMED_DESCRIPTOR = msg({
	message: 'Claimed',
	comment: 'Status of a gift in the downloaded spreadsheet of gift links. Someone claimed the gift.',
});
const STATUS_HELD_DESCRIPTOR = msg({
	message: 'Ready to send',
	comment: 'Status of a gift in the downloaded spreadsheet of gift links. The gift has no working link.',
});

const STATUS_LABELS: Readonly<Record<GiftShareState, MessageDescriptor>> = {
	shared: STATUS_SENT_DESCRIPTOR,
	redeemed: STATUS_CLAIMED_DESCRIPTOR,
	expired: GIFT_LINK_EXPIRED_SHORT_DESCRIPTOR,
	held: STATUS_HELD_DESCRIPTOR,
};

function linkedGifts(gifts: ReadonlyArray<GiftMetadata>): Array<GiftMetadata & {share_code: string}> {
	return gifts.filter((gift): gift is GiftMetadata & {share_code: string} => gift.share_code !== null);
}

function pad(value: number): string {
	return String(value).padStart(2, '0');
}

function formatSheetDateTime(value: Date): string {
	return `${value.getFullYear()}-${pad(value.getMonth() + 1)}-${pad(value.getDate())} ${pad(value.getHours())}:${pad(value.getMinutes())}`;
}

function formatSheetUtcDateTime(value: Date): string {
	return value.toISOString().replace(/\.\d{3}Z$/, 'Z');
}

function csvCell(value: string): string {
	const safe = /^[=+\-@\t\r]/.test(value) ? `'${value}` : value;
	return /[",\r\n]/.test(safe) ? `"${safe.replaceAll('"', '""')}"` : safe;
}

function giftLinksText(gifts: ReadonlyArray<GiftMetadata>): string {
	return linkedGifts(gifts)
		.map((gift) => giftShareUrl(gift.share_code))
		.join('\n');
}

export function giftLinksCsv(i18n: I18n, gifts: ReadonlyArray<GiftMetadata>): string {
	const header = [
		LENGTH_COLUMN_DESCRIPTOR,
		LINK_COLUMN_DESCRIPTOR,
		PURCHASED_COLUMN_DESCRIPTOR,
		RULES_COLUMN_DESCRIPTOR,
		EXPIRES_COLUMN_DESCRIPTOR,
		STATUS_COLUMN_DESCRIPTOR,
	].map((descriptor) => i18n._(descriptor));
	const rows = linkedGifts(gifts).map((gift) => [
		getGiftLengthText(i18n, gift),
		giftShareUrl(gift.share_code),
		formatSheetUtcDateTime(new Date(gift.purchased_at)),
		getGiftRuleLines(i18n, gift.rules, {includeAnyone: true}).join(', '),
		gift.link_expires_at ? formatSheetDateTime(new Date(gift.link_expires_at)) : i18n._(NEVER_DESCRIPTOR),
		i18n._(STATUS_LABELS[gift.state]),
	]);
	return `﻿${[header, ...rows].map((row) => row.map(csvCell).join(',')).join('\r\n')}\r\n`;
}

export function copyGiftLinks(i18n: I18n, gifts: ReadonlyArray<GiftMetadata>): Promise<boolean> {
	return TextCopyCommands.copy(i18n, giftLinksText(gifts));
}

export function downloadGiftLinks(i18n: I18n, gifts: ReadonlyArray<GiftMetadata>, now = new Date()): void {
	const date = `${now.getFullYear()}-${pad(now.getMonth() + 1)}-${pad(now.getDate())}`;
	downloadTextFile(giftLinksCsv(i18n, gifts), `gift-links-${date}.csv`, 'text/csv;charset=utf-8');
}
