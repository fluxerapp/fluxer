// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import type {GuildUpdateLocks} from '@app/api/guild/GuildUpdateLock';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {ContentHelpers} from '@app/api/guild/services/content/ContentHelpers';
import {EmojiService} from '@app/api/guild/services/content/EmojiService';
import type {ExpressionAssetPurger} from '@app/api/guild/services/content/ExpressionAssetPurger';
import {SoundboardService} from '@app/api/guild/services/content/SoundboardService';
import {StickerService} from '@app/api/guild/services/content/StickerService';
import type {AvatarService} from '@app/api/infrastructure/AvatarService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {IMediaService} from '@app/api/infrastructure/IMediaService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';

export class GuildContentService {
	private readonly contentHelpers: ContentHelpers;
	readonly emojis: EmojiService;
	readonly stickers: StickerService;
	readonly soundboard: SoundboardService;

	constructor(
		guildRepository: GuildRepository,
		userCacheService: UserCacheService,
		gatewayService: IGatewayService,
		avatarService: AvatarService,
		snowflakeService: ISnowflakeService,
		guildAuditLogService: GuildAuditLogService,
		expressionAssetPurger: ExpressionAssetPurger,
		limitConfigService: LimitConfigService,
		mediaService: IMediaService,
		storageService: IStorageService,
		guildUpdateLocks: GuildUpdateLocks,
	) {
		this.contentHelpers = new ContentHelpers(gatewayService, guildAuditLogService);
		this.emojis = new EmojiService(
			guildRepository,
			userCacheService,
			gatewayService,
			avatarService,
			snowflakeService,
			this.contentHelpers,
			expressionAssetPurger,
			limitConfigService,
		);
		this.stickers = new StickerService(
			guildRepository,
			userCacheService,
			gatewayService,
			avatarService,
			snowflakeService,
			this.contentHelpers,
			expressionAssetPurger,
			limitConfigService,
		);
		this.soundboard = new SoundboardService(
			guildRepository,
			userCacheService,
			gatewayService,
			snowflakeService,
			this.contentHelpers,
			expressionAssetPurger,
			limitConfigService,
			mediaService,
			storageService,
			guildUpdateLocks,
		);
	}
}
