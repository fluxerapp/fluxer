// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {AttachmentUploadTraceRepository} from '@app/api/channel/repositories/message/AttachmentUploadTraceRepository';
import {CrosspostPropagation} from '@app/api/channel/services/message/CrosspostPropagation';
import {MessageChannelAuthService} from '@app/api/channel/services/message/MessageChannelAuthService';
import {MessageCrosspostService} from '@app/api/channel/services/message/MessageCrosspostService';
import {MessageDeleteService} from '@app/api/channel/services/message/MessageDeleteService';
import {MessageEditService} from '@app/api/channel/services/message/MessageEditService';
import {MessageMentionService} from '@app/api/channel/services/message/MessageMentionService';
import {MessageOperationsHelpers} from '@app/api/channel/services/message/MessageOperationsHelpers';
import type {MessagePersistenceService} from '@app/api/channel/services/message/MessagePersistenceService';
import {MessagePollBuilder} from '@app/api/channel/services/message/MessagePollBuilder';
import {MessagePollService} from '@app/api/channel/services/message/MessagePollService';
import {MessageProcessingService} from '@app/api/channel/services/message/MessageProcessingService';
import {createMessageResponseDataService} from '@app/api/channel/services/message/MessageResponseDataService';
import {MessageRetrievalService} from '@app/api/channel/services/message/MessageRetrievalService';
import {MessageSearchService} from '@app/api/channel/services/message/MessageSearchService';
import {MessageSendService} from '@app/api/channel/services/message/MessageSendService';
import {MessageSystemService} from '@app/api/channel/services/message/MessageSystemService';
import {MessageValidationService} from '@app/api/channel/services/message/MessageValidationService';
import {MessageWriteLock} from '@app/api/channel/services/message/MessageWriteLock';
import {ThreadMessageActivity} from '@app/api/channel/services/message/ThreadMessageActivity';
import type {FavoriteMemeRepository} from '@app/api/favorite_meme/FavoriteMemeRepository';
import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IPurgeQueue} from '@app/api/infrastructure/CachePurgeQueue';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {IMediaService} from '@app/api/infrastructure/IMediaService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {ReadStateService} from '@app/api/read_state/ReadStateService';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import type {IRateLimitService} from '@pkgs/rate_limit/src/IRateLimitService';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';

export class MessageService {
	public readonly validation: MessageValidationService;
	public readonly mention: MessageMentionService;
	public readonly search: MessageSearchService;
	public readonly persistence: MessagePersistenceService;
	public readonly channelAuth: MessageChannelAuthService;
	public readonly processing: MessageProcessingService;
	public readonly system: MessageSystemService;
	public readonly send: MessageSendService;
	public readonly edit: MessageEditService;
	public readonly deletion: MessageDeleteService;
	public readonly retrieval: MessageRetrievalService;
	public readonly writeLock: MessageWriteLock;
	public readonly crosspostPropagation: CrosspostPropagation;
	public readonly crosspost: MessageCrosspostService;
	public readonly threadActivity: ThreadMessageActivity;
	public readonly polls: MessagePollService;

	constructor(
		channelRepository: ChannelRepository,
		userRepository: UserRepository,
		guildRepository: GuildRepository,
		userCacheService: UserCacheService,
		readStateService: ReadStateService,
		cacheService: ICacheService,
		storageService: IStorageService,
		gatewayService: IGatewayService,
		mediaService: IMediaService,
		workerService: IWorkerService<WorkerTaskName>,
		snowflakeService: ISnowflakeService,
		rateLimitService: IRateLimitService,
		purgeQueue: IPurgeQueue,
		favoriteMemeRepository: FavoriteMemeRepository,
		guildAuditLogService: GuildAuditLogService,
		persistenceService: MessagePersistenceService,
		attachmentUploadTraceRepository: AttachmentUploadTraceRepository,
		limitConfigService: LimitConfigService,
	) {
		this.validation = new MessageValidationService(limitConfigService);
		this.writeLock = new MessageWriteLock(cacheService, channelRepository.messages);
		this.crosspostPropagation = new CrosspostPropagation({rateLimitService, workerService});
		this.mention = new MessageMentionService(
			userRepository,
			guildRepository,
			gatewayService,
			workerService,
			createMessageResponseDataService(),
		);
		this.search = new MessageSearchService(userRepository, workerService);
		this.persistence = persistenceService;
		this.channelAuth = new MessageChannelAuthService(
			channelRepository,
			userRepository,
			guildRepository,
			gatewayService,
		);
		this.processing = new MessageProcessingService(
			channelRepository,
			userRepository,
			userCacheService,
			gatewayService,
			readStateService,
			this.mention,
		);
		this.system = new MessageSystemService(
			channelRepository,
			guildRepository,
			snowflakeService,
			this.persistence,
			gatewayService,
		);
		const operationsHelpers = new MessageOperationsHelpers({
			channelRepository,
			cacheService,
			storageService,
			mediaService,
			snowflakeService,
			favoriteMemeRepository,
		});
		this.threadActivity = new ThreadMessageActivity(channelRepository, gatewayService);
		this.send = new MessageSendService({
			threadActivity: this.threadActivity,
			channelRepository,
			userRepository,
			storageService,
			gatewayService,
			snowflakeService,
			rateLimitService,
			favoriteMemeRepository,
			validationService: this.validation,
			mentionService: this.mention,
			searchService: this.search,
			persistenceService: this.persistence,
			channelAuthService: this.channelAuth,
			processingService: this.processing,
			embedAttachmentResolver: this.persistence.getEmbedAttachmentResolver(),
			attachmentUploadTraceRepository,
			operationsHelpers,
			limitConfigService,
			messageWriteLock: this.writeLock,
			crosspostPropagation: this.crosspostPropagation,
			pollBuilder: new MessagePollBuilder(channelRepository, userRepository, guildRepository, limitConfigService),
		});
		this.polls = new MessagePollService({
			channelRepository,
			channelAuthService: this.channelAuth,
			gatewayService,
			snowflakeService,
			workerService,
			cacheService,
			messageWriteLock: this.writeLock,
			sendService: this.send,
		});
		this.edit = new MessageEditService({
			channelRepository,
			userRepository,
			validationService: this.validation,
			persistenceService: this.persistence,
			channelAuthService: this.channelAuth,
			processingService: this.processing,
			gatewayService,
			searchService: this.search,
			embedAttachmentResolver: this.persistence.getEmbedAttachmentResolver(),
			mentionService: this.mention,
			messageWriteLock: this.writeLock,
			crosspostPropagation: this.crosspostPropagation,
			storageService,
			purgeQueue,
		});
		this.deletion = new MessageDeleteService({
			channelRepository,
			storageService,
			purgeQueue,
			validationService: this.validation,
			channelAuthService: this.channelAuth,
			gatewayService,
			searchService: this.search,
			guildAuditLogService,
			crosspostPropagation: this.crosspostPropagation,
		});
		this.crosspost = new MessageCrosspostService({
			channelRepository,
			channelAuthService: this.channelAuth,
			gatewayService,
			rateLimitService,
			messageWriteLock: this.writeLock,
			crosspostPropagation: this.crosspostPropagation,
			cacheService,
		});
		this.retrieval = new MessageRetrievalService(
			channelRepository,
			userCacheService,
			this.channelAuth,
			this.processing,
			this.search,
			userRepository,
		);
	}
}
