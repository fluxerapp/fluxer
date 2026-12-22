// SPDX-License-Identifier: AGPL-3.0-or-later

import AppStorage from '@app/features/platform/state/PersistentStorage';

export type GiftPlan = 'gift_1_month' | 'gift_6_month' | 'gift_1_year';

export interface GiftChoice {
	readonly plan: GiftPlan;
	readonly quantity: number;
}

const STORAGE_KEY = 'Gifts:lastPurchaseChoice';
const GIFT_PLANS: ReadonlySet<string> = new Set(['gift_1_month', 'gift_6_month', 'gift_1_year']);

function isGiftPlan(value: unknown): value is GiftPlan {
	return typeof value === 'string' && GIFT_PLANS.has(value);
}

export function rememberGiftChoice(choice: GiftChoice): void {
	AppStorage.setJSON(STORAGE_KEY, choice);
}

export function lastGiftChoice(): GiftChoice | null {
	const stored = AppStorage.getJSON<Partial<GiftChoice>>(STORAGE_KEY);
	if (!isGiftPlan(stored?.plan) || typeof stored.quantity !== 'number' || !Number.isFinite(stored.quantity)) {
		return null;
	}
	return {plan: stored.plan, quantity: Math.max(1, Math.floor(stored.quantity))};
}
