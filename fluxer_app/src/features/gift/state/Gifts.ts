// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Gift} from '@app/features/gift/commands/GiftCommands';
import * as GiftCommands from '@app/features/gift/commands/GiftCommands';
import {AccountScopedWork} from '@app/features/platform/state/AccountScopedWork';
import {type InstanceHTTPTarget, instanceTargetIdentity} from '@app/features/platform/transport/InstanceHTTP';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {MS_PER_MINUTE} from '@fluxer/date_utils/src/DateConstants';
import {makeAutoObservable, observable, runInAction} from 'mobx';

interface GiftState {
	loading: boolean;
	error: Error | null;
	data: Gift | null;
	invalid?: boolean;
	fetchedAt: number;
}

function giftResourceKey(code: string, target: InstanceHTTPTarget): string {
	return `${instanceTargetIdentity(target)}\u0000${code}`;
}

const MAX_CACHED_GIFTS = 4096;
const GIFT_STALE_AFTER_MS = MS_PER_MINUTE;

class Gifts {
	gifts: Map<string, GiftState> = observable.map();
	pendingRequests: Map<string, Promise<Gift>> = observable.map();
	inventoryFocusShareCode: string | null = null;

	constructor() {
		makeAutoObservable(
			this,
			{
				gifts: false,
				pendingRequests: false,
			},
			{autoBind: true},
		);
	}

	getGift(code: string, target: InstanceHTTPTarget): GiftState | null {
		return this.gifts.get(giftResourceKey(code, target)) ?? null;
	}

	isStale(state: GiftState): boolean {
		return state.data !== null && Date.now() - state.fetchedAt >= GIFT_STALE_AFTER_MS;
	}

	markAsRedeemed(code: string, target: InstanceHTTPTarget): void {
		const resourceKey = giftResourceKey(code, target);
		const existingGift = this.gifts.get(resourceKey);
		if (existingGift?.data) {
			const updatedGift: Gift = {
				...existingGift.data,
				redeemed: true,
			};
			this.gifts.set(resourceKey, {
				...existingGift,
				data: updatedGift,
			});
		}
	}

	markAsInvalid(code: string, target: InstanceHTTPTarget): void {
		this.storeGift(giftResourceKey(code, target), {
			loading: false,
			error: new Error('Gift code not found'),
			data: null,
			invalid: true,
			fetchedAt: Date.now(),
		});
	}

	private storeGift(resourceKey: string, state: GiftState): void {
		this.gifts.delete(resourceKey);
		this.gifts.set(resourceKey, state);
		if (this.gifts.size <= MAX_CACHED_GIFTS) return;
		for (const key of Array.from(this.gifts.keys())) {
			if (this.gifts.size <= MAX_CACHED_GIFTS) break;
			if (this.pendingRequests.has(key)) continue;
			this.gifts.delete(key);
		}
	}

	async fetchGift(code: string, target: InstanceHTTPTarget): Promise<Gift> {
		const resourceKey = giftResourceKey(code, target);
		const existingGift = this.gifts.get(resourceKey);
		if (existingGift?.invalid) {
			throw new Error('Gift code not found');
		}
		const existingRequest = this.pendingRequests.get(resourceKey);
		if (existingRequest) {
			return existingRequest;
		}
		if (existingGift?.data && !this.isStale(existingGift)) {
			return existingGift.data;
		}
		const cachedGift = existingGift?.data ?? null;
		if (!cachedGift) {
			this.storeGift(resourceKey, {loading: true, error: null, data: null, fetchedAt: 0});
		}
		const promise = GiftCommands.fetch(code, target);
		this.pendingRequests.set(resourceKey, promise);
		try {
			const gift = await promise;
			runInAction(() => {
				this.pendingRequests.delete(resourceKey);
				const redeemedMeanwhile = this.gifts.get(resourceKey)?.data?.redeemed === true;
				this.storeGift(resourceKey, {
					loading: false,
					error: null,
					data: redeemedMeanwhile ? {...gift, redeemed: true} : gift,
					fetchedAt: Date.now(),
				});
			});
			return gift;
		} catch (error) {
			const invalid = error instanceof HttpError && error.status === 404;
			runInAction(() => {
				this.pendingRequests.delete(resourceKey);
				if (cachedGift && !invalid) return;
				this.storeGift(resourceKey, {
					loading: false,
					error: error as Error,
					data: null,
					invalid,
					fetchedAt: Date.now(),
				});
			});
			throw error;
		}
	}

	async refetchGift(code: string, target: InstanceHTTPTarget): Promise<void> {
		const resourceKey = giftResourceKey(code, target);
		if (this.pendingRequests.has(resourceKey)) return;
		this.gifts.delete(resourceKey);
		await this.fetchGift(code, target).catch(() => {});
	}

	focusInventoryGift(shareCode: string | null): void {
		this.inventoryFocusShareCode = shareCode;
	}

	reset(): void {
		this.gifts.clear();
		this.pendingRequests.clear();
		this.inventoryFocusShareCode = null;
	}
}

const gifts = new Gifts();

AccountScopedWork.registerCancellation(() => gifts.reset());

export default gifts;
