// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID, UserID} from '@app/api/BrandedTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {type GiftCode, generateUniqueGiftCode, getGiftShareState} from '@app/api/models/GiftCode';
import {bumpGiftInventory} from '@app/api/user/GiftInventory';
import type {GiftClaimRules} from '@app/api/user/repositories/GiftCodeRepository';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {UnknownGuildError} from '@fluxer/errors/src/domains/guild/UnknownGuildError';
import {GiftCodeAlreadyRedeemedError} from '@fluxer/errors/src/domains/payment/GiftCodeAlreadyRedeemedError';
import {StripeGiftRedemptionInProgressError} from '@fluxer/errors/src/domains/payment/StripeGiftRedemptionInProgressError';
import {UnknownGiftCodeError} from '@fluxer/errors/src/domains/payment/UnknownGiftCodeError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import {seconds} from 'itty-time';

export interface GiftClaimRulesUpdate {
	recipientUserId?: UserID | null;
	guildId?: GuildID | null;
	nonPremiumOnly?: boolean | null;
}

export interface GiftClaimGuild {
	id: GuildID;
	name: string;
	iconHash: string | null;
}

export function giftRedeemLockKey(code: string): string {
	return `gift_redeem_lock:${code}`;
}

export class GiftSharingService {
	constructor(
		private userRepository: UserRepository,
		private guildRepository: GuildRepository,
		private cacheService: ICacheService,
		private gatewayService: IGatewayService,
	) {}

	async findClaimGuild(guildId: GuildID): Promise<GiftClaimGuild | null> {
		const guild = await this.guildRepository.findUnique(guildId);
		if (!guild) {
			return null;
		}
		return {id: guild.id, name: guild.name, iconHash: guild.iconHash};
	}

	async isGuildMember(guildId: GuildID, userId: UserID): Promise<boolean> {
		return (await this.guildRepository.getMember(guildId, userId)) !== null;
	}

	async updateClaimRules(ownerId: UserID, code: string, update: GiftClaimRulesUpdate): Promise<GiftCode> {
		return this.withOwnedGift(ownerId, code, async (gift) => {
			const rules = this.mergeClaimRules(gift, update);
			if (rules.recipientUserId !== null && rules.recipientUserId !== gift.recipientUserId) {
				await this.assertRecipientAllowed(ownerId, rules.recipientUserId);
			}
			if (rules.recipientGuildId !== null && rules.recipientGuildId !== gift.recipientGuildId) {
				await this.assertOwnerInGuild(ownerId, rules.recipientGuildId);
			}
			await this.userRepository.setGiftClaimRules(gift.code, rules);
		});
	}

	async createLink(ownerId: UserID, code: string, expiresInSeconds: number | null): Promise<GiftCode> {
		return this.withOwnedGift(ownerId, code, async (gift) => {
			const linkCode = await generateUniqueGiftCode((candidate) => this.userRepository.isGiftCodeTaken(candidate));
			const createdAt = new Date();
			const expiresAt = expiresInSeconds === null ? null : new Date(createdAt.getTime() + expiresInSeconds * 1000);
			await this.userRepository.replaceGiftLink(gift.code, gift.linkCode, {linkCode, createdAt, expiresAt});
		});
	}

	async stopLink(ownerId: UserID, code: string): Promise<GiftCode> {
		return this.withOwnedGift(ownerId, code, async (gift) => {
			await this.userRepository.replaceGiftLink(gift.code, gift.linkCode, null);
		});
	}

	async shareHeldGiftsByLink(ownerId: UserID, gifts: Array<GiftCode>): Promise<Array<GiftCode>> {
		const shared: Array<GiftCode> = [];
		let linked = 0;
		for (const gift of gifts) {
			if (!this.needsLinkForClientWithoutGiftLinks(gift)) {
				shared.push(gift);
				continue;
			}
			const updated = await this.openLinkWithoutExpiry(ownerId, gift).catch(async (error: unknown) => {
				Logger.warn(
					{error, userId: ownerId},
					'Could not make a link for a held gift listed by a client without gift links',
				);
				return (await this.userRepository.findGiftCode(gift.code)) ?? gift;
			});
			if (updated.linkCode !== gift.linkCode) {
				linked++;
			}
			shared.push(updated);
		}
		if (linked > 0) {
			Logger.info({userId: ownerId, linked}, 'Made links for held gifts listed by a client without gift links');
			try {
				await bumpGiftInventory(this.userRepository, this.gatewayService, ownerId);
			} catch (error) {
				Logger.warn({error, userId: ownerId}, 'Could not bump the gift inventory after making gift links');
			}
		}
		return shared;
	}

	private needsLinkForClientWithoutGiftLinks(gift: GiftCode): boolean {
		const state = getGiftShareState(gift);
		return gift.revokedAt === null && (state === 'held' || state === 'expired');
	}

	private async openLinkWithoutExpiry(ownerId: UserID, gift: GiftCode): Promise<GiftCode> {
		return this.withGiftLock(gift.code, async () => {
			const fresh = await this.findUnredeemedGift(gift.code, ownerId);
			if (!this.needsLinkForClientWithoutGiftLinks(fresh)) {
				return fresh;
			}
			const linkCode = await generateUniqueGiftCode((candidate) => this.userRepository.isGiftCodeTaken(candidate));
			await this.userRepository.replaceGiftLink(fresh.code, fresh.linkCode, {
				linkCode,
				createdAt: new Date(),
				expiresAt: null,
			});
			const updated = await this.userRepository.findGiftCode(fresh.code);
			if (!updated) {
				throw new UnknownGiftCodeError();
			}
			return updated;
		});
	}

	async stopLinkAsStaff(code: string): Promise<GiftCode> {
		const gift = await this.findUnredeemedGift(code);
		return this.withGiftLock(gift.code, async () => {
			const fresh = await this.findUnredeemedGift(gift.code);
			await this.userRepository.replaceGiftLink(fresh.code, fresh.linkCode, null);
			return this.afterChange(fresh);
		});
	}

	private mergeClaimRules(gift: GiftCode, update: GiftClaimRulesUpdate): GiftClaimRules {
		let recipientUserId = update.recipientUserId === undefined ? gift.recipientUserId : update.recipientUserId;
		let recipientGuildId = update.guildId === undefined ? gift.recipientGuildId : update.guildId;
		if (update.recipientUserId != null) {
			recipientGuildId = null;
		}
		if (update.guildId != null) {
			recipientUserId = null;
		}
		const nonPremiumOnly = update.nonPremiumOnly === undefined ? gift.nonPremiumOnly : (update.nonPremiumOnly ?? false);
		return {recipientUserId, recipientGuildId, nonPremiumOnly};
	}

	private async assertRecipientAllowed(ownerId: UserID, recipientUserId: UserID): Promise<void> {
		if (recipientUserId === ownerId) {
			throw InputValidationError.fromCode('recipient_user_id', ValidationErrorCodes.GIFT_RECIPIENT_IS_SELF);
		}
		const recipient = await this.userRepository.findUnique(recipientUserId);
		if (!recipient || recipient.isBot || (recipient.flags & UserFlags.DELETED) !== 0n) {
			throw new UnknownUserError();
		}
	}

	private async assertOwnerInGuild(ownerId: UserID, guildId: GuildID): Promise<void> {
		const [guild, ownerIsMember] = await Promise.all([
			this.guildRepository.findUnique(guildId),
			this.isGuildMember(guildId, ownerId),
		]);
		if (!guild || !ownerIsMember) {
			throw new UnknownGuildError();
		}
	}

	private async withOwnedGift(
		ownerId: UserID,
		code: string,
		change: (gift: GiftCode) => Promise<void>,
	): Promise<GiftCode> {
		const gift = await this.findUnredeemedGift(code, ownerId);
		return this.withGiftLock(gift.code, async () => {
			const fresh = await this.findUnredeemedGift(gift.code, ownerId);
			await change(fresh);
			return this.afterChange(fresh);
		});
	}

	private async withGiftLock<T>(code: string, run: () => Promise<T>): Promise<T> {
		const lockKey = giftRedeemLockKey(code);
		const lockToken = await this.cacheService.acquireLock(lockKey, seconds('30 seconds'));
		if (!lockToken) {
			throw new StripeGiftRedemptionInProgressError();
		}
		try {
			return await run();
		} finally {
			await this.cacheService.releaseLock(lockKey, lockToken);
		}
	}

	private async afterChange(gift: GiftCode): Promise<GiftCode> {
		const updated = await this.userRepository.findGiftCode(gift.code);
		if (!updated) {
			throw new UnknownGiftCodeError();
		}
		try {
			await bumpGiftInventory(this.userRepository, this.gatewayService, gift.createdByUserId);
		} catch (error) {
			Logger.warn({error, userId: gift.createdByUserId}, 'Could not bump the gift inventory after a gift change');
		}
		return updated;
	}

	private async findUnredeemedGift(code: string, ownerId: UserID | null = null): Promise<GiftCode> {
		const gift = await this.userRepository.findGiftCode(code);
		if (!gift || gift.revokedAt !== null || (ownerId !== null && gift.createdByUserId !== ownerId)) {
			throw new UnknownGiftCodeError();
		}
		if (gift.redeemedAt !== null || gift.redeemedByUserId !== null) {
			throw new GiftCodeAlreadyRedeemedError();
		}
		return gift;
	}
}
