// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import type {MemeID, UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {mapFavoriteMemeToResponse} from '@app/api/favorite_meme/FavoriteMemeModel';
import type {FavoriteMemeRepository} from '@app/api/favorite_meme/FavoriteMemeRepository';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import type {FavoriteMeme} from '@app/api/models/FavoriteMeme';
import type {User} from '@app/api/models/User';
import type {LimitKey} from '@fluxer/constants/src/LimitConfigMetadata';
import {MAX_FAVORITE_MEME_TAGS} from '@fluxer/constants/src/LimitConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {UnknownFavoriteMemeError} from '@fluxer/errors/src/domains/core/UnknownFavoriteMemeError';

export class FavoriteMemeService {
	constructor(
		private readonly apiContext: ApiContext,
		private readonly favoriteMemeRepository: FavoriteMemeRepository,
		private readonly storageService: IStorageService,
		private readonly limitConfigService: LimitConfigService,
	) {}

	async update({
		user,
		memeId,
		name,
		altText,
		tags,
	}: {
		user: User;
		memeId: MemeID;
		name?: string;
		altText?: string | null;
		tags?: Array<string>;
	}): Promise<FavoriteMeme> {
		const existingMeme = await this.favoriteMemeRepository.findById(user.id, memeId);
		if (!existingMeme) {
			throw new UnknownFavoriteMemeError();
		}
		const updatedTags = tags ?? existingMeme.tags;
		this.ensureFavoriteMemeTagLimit(user, updatedTags);
		const updatedRow = {
			user_id: user.id,
			meme_id: memeId,
			name: name ?? existingMeme.name,
			alt_text: altText !== undefined ? altText : existingMeme.altText,
			tags: updatedTags,
			attachment_id: existingMeme.attachmentId,
			filename: existingMeme.filename,
			content_type: existingMeme.contentType,
			content_hash: existingMeme.contentHash,
			size: existingMeme.size,
			width: existingMeme.width,
			height: existingMeme.height,
			duration: existingMeme.duration,
			is_gifv: existingMeme.isGifv,
			gif_slug: existingMeme.gifSlug,
			gif_provider: existingMeme.gifProvider,
			media_formats: existingMeme.mediaFormats,
			placeholder: existingMeme.placeholder,
			nsfw: existingMeme.nsfw,
			version: existingMeme.version,
		};
		const updatedMeme = await this.favoriteMemeRepository.update(user.id, memeId, updatedRow);
		const responseData = mapFavoriteMemeToResponse(updatedMeme);
		await this.apiContext.services.gateway.dispatchPresence({
			userId: user.id,
			event: 'FAVORITE_MEME_UPDATE',
			data: responseData,
		});
		Logger.debug({userId: user.id, memeId}, 'Updated favorite meme');
		return updatedMeme;
	}

	async delete(userId: UserID, memeId: MemeID): Promise<void> {
		const meme = await this.favoriteMemeRepository.findById(userId, memeId);
		if (!meme) {
			return;
		}
		try {
			await this.storageService.deleteObject(Config.s3.buckets.cdn, meme.storageKey);
		} catch (error) {
			Logger.error({error, userId, memeId}, 'Failed to delete meme from storage');
		}
		await this.favoriteMemeRepository.delete(userId, memeId);
		await this.apiContext.services.gateway.dispatchPresence({
			userId,
			event: 'FAVORITE_MEME_DELETE',
			data: {meme_id: memeId.toString()},
		});
		Logger.debug({userId, memeId}, 'Deleted favorite meme');
	}

	private ensureFavoriteMemeTagLimit(user: User, tags?: Array<string>): void {
		const limit = this.resolveUserLimit(user, 'max_favorite_meme_tags', MAX_FAVORITE_MEME_TAGS);
		if ((tags?.length ?? 0) > limit) {
			throw InputValidationError.fromCode('tags', ValidationErrorCodes.MAX_FAVORITE_MEME_TAGS_EXCEEDED, {limit});
		}
	}

	private resolveUserLimit(user: User, key: LimitKey, fallback: number): number {
		const ctx = createLimitMatchContext({user});
		return resolveLimitSafe(this.limitConfigService.getConfigSnapshot(), ctx, key, fallback);
	}
}
