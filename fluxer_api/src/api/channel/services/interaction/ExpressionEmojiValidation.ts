// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {ReactionEmojiKey} from '@app/api/channel/repositories/MessageInteractionRepository';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {checkUserGlobalExpressions} from '@app/api/utils/EmojiUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {isValidSingleUnicodeEmoji} from '@fluxer/schema/src/primitives/EmojiValidators';

export interface ResolvedEmoji {
	id?: string;
	name: string;
	animated?: boolean;
}

export async function resolveExpressionEmoji({
	emojiKey,
	guildId,
	userId,
	hasPermission,
	field,
	userRepository,
	guildRepository,
	limitConfigService,
}: {
	emojiKey: ReactionEmojiKey;
	guildId?: string | undefined;
	userId?: UserID;
	hasPermission?: (permission: bigint) => Promise<boolean>;
	field: string;
	userRepository: UserRepository;
	guildRepository: GuildRepository;
	limitConfigService: LimitConfigService;
}): Promise<ResolvedEmoji> {
	if (emojiKey.id !== undefined) {
		const hasGlobalExpressions = userId
			? await checkUserGlobalExpressions(userId, userRepository, limitConfigService)
			: 0;
		const emoji = await guildRepository.getEmojiById(emojiKey.id);
		if (!emoji) {
			throw InputValidationError.fromCode(field, ValidationErrorCodes.CUSTOM_EMOJI_NOT_FOUND);
		}
		const isExternalEmoji = emoji.guildId.toString() !== guildId;
		if (hasGlobalExpressions === 0 && isExternalEmoji) {
			throw InputValidationError.fromCode(field, ValidationErrorCodes.CUSTOM_EMOJIS_REQUIRE_PREMIUM_OUTSIDE_SOURCE);
		}
		if (hasPermission && isExternalEmoji) {
			const canUseExternalEmojis = await hasPermission(Permissions.USE_EXTERNAL_EMOJIS);
			if (!canUseExternalEmojis) {
				throw new MissingPermissionsError();
			}
		}
		return {
			id: emojiKey.id.toString(),
			name: emoji.name,
			animated: emoji.isAnimated,
		};
	}
	if (!isValidSingleUnicodeEmoji(emojiKey.name)) {
		throw InputValidationError.fromCode(field, ValidationErrorCodes.NOT_A_VALID_UNICODE_EMOJI);
	}
	return {name: emojiKey.name};
}
