// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AttachmentID, ChannelID, GuildID, MessageID, RoleID, UserID, WebhookID} from '@app/api/BrandedTypes';
import {
	channelIdToMessageId,
	createAttachmentID,
	createChannelID,
	createGuildID,
	createMessageID,
	createStickerID,
	createUserID,
} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {AttachmentRequestData, AttachmentToProcess} from '@app/api/channel/AttachmentDTOs';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {MessageRequest, MessageUpdateRequest} from '@app/api/channel/MessageTypes';
import type {AttachmentUploadTraceRepository} from '@app/api/channel/repositories/message/AttachmentUploadTraceRepository';
import type {AuthenticatedChannel} from '@app/api/channel/services/AuthenticatedChannel';
import {takeBulkMentionSlot} from '@app/api/channel/services/message/BulkMentionAdmission';
import type {CrosspostPropagation} from '@app/api/channel/services/message/CrosspostPropagation';
import type {MessageChannelAuthService} from '@app/api/channel/services/message/MessageChannelAuthService';
import type {MessageEmbedAttachmentResolver} from '@app/api/channel/services/message/MessageEmbedAttachmentResolver';
import {
	dispatchMessageCreateBroadcast,
	dispatchMessageCreateToUser,
	dispatchMessageUpdateBroadcast,
} from '@app/api/channel/services/message/MessageGatewayDispatch';
import {
	createMessageSnapshotsForForward,
	ensureTextChannel,
	type ForwardMediaSelection,
	isOperationDisabled,
} from '@app/api/channel/services/message/MessageHelpers';
import {assertMessageWithinHistoryCutoff} from '@app/api/channel/services/message/MessageHistoryCutoff';
import type {MessageMentionService} from '@app/api/channel/services/message/MessageMentionService';
import type {MessageOperationsHelpers} from '@app/api/channel/services/message/MessageOperationsHelpers';
import type {MessagePersistenceService} from '@app/api/channel/services/message/MessagePersistenceService';
import type {MessagePollBuilder} from '@app/api/channel/services/message/MessagePollBuilder';
import type {MessageProcessingService} from '@app/api/channel/services/message/MessageProcessingService';
import type {MessageSearchService} from '@app/api/channel/services/message/MessageSearchService';
import type {MessageValidationService} from '@app/api/channel/services/message/MessageValidationService';
import type {MessageWriteLock} from '@app/api/channel/services/message/MessageWriteLock';
import type {ThreadMessageActivity} from '@app/api/channel/services/message/ThreadMessageActivity';
import {isPersonalNotesChannelId} from '@app/api/channel/services/PersonalNotesChannelRepair';
import {assertThreadAllowed} from '@app/api/channel/services/thread/ThreadDenials';
import {enqueueThreadSearchSync} from '@app/api/channel/threads/ThreadJobs';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import type {MessageAttachment, MessageEmbed, MessageReference} from '@app/api/database/types/MessageTypes';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import type {FavoriteMemeRepository} from '@app/api/favorite_meme/FavoriteMemeRepository';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import {emitProductEvent} from '@app/api/infrastructure/events/ProductEvents';
import type {GatewayChannelMention, IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {Channel} from '@app/api/models/Channel';
import type {Message} from '@app/api/models/Message';
import type {MessageSnapshot} from '@app/api/models/MessageSnapshot';
import type {User} from '@app/api/models/User';
import type {Webhook} from '@app/api/models/Webhook';
import {assertAccountNotLimited} from '@app/api/user/AccountLimit';
import {assertMayStartConversation} from '@app/api/user/NewConversationLimit';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {systemDmsHidden} from '@app/api/user/services/SystemDmMessage';
import {isContentHidden, isDirectDeliverySuppressed} from '@app/api/user/UserHelpers';
import {startEarly} from '@app/api/utils/ConcurrencyUtils';
import {assertGuildMemberCanCommunicate} from '@app/api/utils/GuildCommunicationUtils';
import {checkGuildVerificationWithResponse} from '@app/api/utils/GuildVerificationUtils';
import {
	AllowedMentionParseTypes,
	ChannelTypes,
	MessageReferenceTypes,
	MessageTypes,
	type MessageTypeValue,
	Permissions,
	SENDABLE_MESSAGE_FLAGS,
} from '@fluxer/constants/src/ChannelConstants';
import {GuildOperations} from '@fluxer/constants/src/GuildConstants';
import {threadWriteBlock} from '@fluxer/constants/src/ThreadPermissionUtils';
import {DELETED_USER_ID, UserFlags} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {CannotForwardPollError} from '@fluxer/errors/src/domains/channel/CannotForwardPollError';
import {CannotSendPollInPersonalNotesError} from '@fluxer/errors/src/domains/channel/CannotSendPollInPersonalNotesError';
import {DirectMessagesDisabledError} from '@fluxer/errors/src/domains/channel/DirectMessagesDisabledError';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {CannotExecuteOnDmError} from '@fluxer/errors/src/domains/core/CannotExecuteOnDmError';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {RateLimitError} from '@fluxer/errors/src/domains/core/RateLimitError';
import {SlowmodeRateLimitError} from '@fluxer/errors/src/domains/core/SlowmodeRateLimitError';
import {NsfwContentAgeRestrictedError} from '@fluxer/errors/src/domains/moderation/NsfwContentAgeRestrictedError';
import type {GuildMemberResponse} from '@fluxer/schema/src/domains/guild/GuildMemberSchemas';
import type {GuildResponse} from '@fluxer/schema/src/domains/guild/GuildResponseSchemas';
import type {AllowedMentionsRequest} from '@fluxer/schema/src/domains/message/SharedMessageSchemas';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {IRateLimitService} from '@pkgs/rate_limit/src/IRateLimitService';

const WEBHOOK_DEFAULT_ALLOWED_MENTIONS: AllowedMentionsRequest = {parse: [AllowedMentionParseTypes.USERS]};

interface MessageSendServiceDeps {
	threadActivity: ThreadMessageActivity;
	channelRepository: ChannelRepository;
	userRepository: UserRepository;
	storageService: IStorageService;
	gatewayService: IGatewayService;
	snowflakeService: ISnowflakeService;
	rateLimitService: IRateLimitService;
	favoriteMemeRepository: FavoriteMemeRepository;
	validationService: MessageValidationService;
	mentionService: MessageMentionService;
	searchService: MessageSearchService;
	persistenceService: MessagePersistenceService;
	channelAuthService: MessageChannelAuthService;
	processingService: MessageProcessingService;
	operationsHelpers: MessageOperationsHelpers;
	embedAttachmentResolver: MessageEmbedAttachmentResolver;
	attachmentUploadTraceRepository: AttachmentUploadTraceRepository;
	limitConfigService: LimitConfigService;
	messageWriteLock: MessageWriteLock;
	crosspostPropagation: CrosspostPropagation;
	pollBuilder: MessagePollBuilder;
}

interface SendMessageResult {
	message: Message;
	authChannel: AuthenticatedChannel;
}

interface SendMentionData {
	flags: number;
	mentionUserIds: Array<UserID>;
	mentionRoleIds: Array<RoleID>;
	mentionChannelIds: Array<ChannelID>;
	mentionChannels: Array<GatewayChannelMention>;
	mentionEveryone: boolean;
	mentionHere: boolean;
}

export class MessageSendService {
	constructor(private readonly deps: MessageSendServiceDeps) {}

	private async admitBulkMention(
		guildId: GuildID | null,
		guild: GuildResponse | null | undefined,
		mentionData: SendMentionData,
	): Promise<void> {
		const isBulk = mentionData.mentionEveryone || mentionData.mentionRoleIds.length > 0;
		if (guildId === null || !isBulk) return;
		const memberCount = guild?.member_count ?? guild?.approximate_member_count ?? 0;
		const result = await takeBulkMentionSlot(this.deps.rateLimitService, guildId, memberCount);
		if (result === null) return;
		throw new RateLimitError({
			retryAfter: result.retryAfter,
			retryAfterDecimal: result.retryAfterDecimal,
			limit: result.limit,
			resetTime: result.resetTime,
			resetAfterDecimal: result.resetAfterDecimal,
			scope: 'shared',
		});
	}

	private cacheMentionChannels(params: {
		requestCache: RequestCache;
		messageId: MessageID;
		mentionChannels?: Array<GatewayChannelMention>;
	}): void {
		if (params.mentionChannels && params.mentionChannels.length > 0) {
			params.requestCache.messageMentionChannels.set(params.messageId.toString(), params.mentionChannels);
		}
	}

	private logPostCreateFailure(params: {messageId: MessageID; step: string; error: unknown}): void {
		Logger.warn(
			{messageId: params.messageId.toString(), step: params.step, error: params.error},
			'Message was persisted but post-create work failed',
		);
	}

	private async settlePostCreateWork(
		messageId: MessageID,
		work: Array<{step: string; promise: Promise<void>}>,
	): Promise<void> {
		const results = await Promise.allSettled(work.map((item) => item.promise));
		for (const [index, result] of results.entries()) {
			if (result.status === 'rejected') {
				this.logPostCreateFailure({messageId, step: work[index]!.step, error: result.reason});
			}
		}
	}

	private attachmentsToProcess(attachments?: Array<AttachmentRequestData>): Array<AttachmentToProcess> | undefined {
		if (!attachments) return undefined;
		const processed = attachments.filter(
			(att): att is AttachmentToProcess =>
				'upload_filename' in att && typeof att.upload_filename === 'string' && att.upload_filename.length > 0,
		);
		return processed.length > 0 ? processed : undefined;
	}

	private async resolveWebhookAttachmentUploadUserId(
		webhook: Webhook,
		attachments?: Array<AttachmentRequestData>,
	): Promise<UserID | undefined> {
		if (this.attachmentsToProcess(attachments) === undefined) {
			return webhook.creatorId ?? undefined;
		}
		if (!webhook.creatorId) {
			return createUserID(DELETED_USER_ID);
		}
		const creator = await this.deps.userRepository.findUnique(webhook.creatorId);
		return creator ? webhook.creatorId : createUserID(DELETED_USER_ID);
	}

	private getOneToOneDmRecipientId(channel: Channel, senderId: UserID): UserID | null {
		if (channel.guildId || channel.type !== ChannelTypes.DM) {
			return null;
		}
		const recipientIds = Array.from(channel.recipientIds).filter((id) => id !== senderId);
		return recipientIds.length === 1 ? recipientIds[0]! : null;
	}

	private async checkMessageSendPermissions({
		guild,
		member,
		channel,
		data,
		user,
		checkPermission,
		hasPermission,
	}: {
		guild: GuildResponse | null;
		member: GuildMemberResponse | null;
		channel: Channel;
		data: MessageRequest;
		user: User;
		checkPermission: (permission: bigint) => Promise<void>;
		hasPermission: (permission: bigint) => Promise<boolean>;
	}): Promise<{
		canEmbedLinks: boolean;
		canMentionEveryone: boolean;
		canAttachFiles: boolean;
	}> {
		const [canEmbedLinks, canMentionEveryone, canAttachFiles] = await Promise.all([
			hasPermission(Permissions.EMBED_LINKS),
			hasPermission(Permissions.MENTION_EVERYONE),
			hasPermission(Permissions.ATTACH_FILES),
		]);
		const hasFavoriteMeme = data.favorite_meme_id != null || data.favorite_item_id != null;
		const hasUploadedAttachments = this.attachmentsToProcess(data.attachments) !== undefined;
		if (data.embeds && data.embeds.length > 0 && !canEmbedLinks) {
			throw new MissingPermissionsError();
		}
		if (hasFavoriteMeme && !canEmbedLinks) {
			throw new MissingPermissionsError();
		}
		if ((hasFavoriteMeme || hasUploadedAttachments) && !canAttachFiles) {
			throw new MissingPermissionsError();
		}
		if (data.poll && guild && !(await hasPermission(Permissions.SEND_POLLS))) {
			throw new MissingPermissionsError();
		}
		if (guild) {
			if (!member) {
				throw new UnknownChannelError();
			}
			if (isOperationDisabled(guild, GuildOperations.SEND_MESSAGE)) {
				throw new FeatureTemporarilyDisabledError();
			}
			await checkPermission(Permissions.SEND_MESSAGES);
			assertGuildMemberCanCommunicate(member);
			if (data.tts) {
				const hasTtsPermission = await hasPermission(Permissions.SEND_TTS_MESSAGES);
				if (!hasTtsPermission) {
					data.tts = false;
				}
			}
			checkGuildVerificationWithResponse({user, guild, member});
		} else if (channel.type === ChannelTypes.DM || channel.type === ChannelTypes.GROUP_DM) {
			await this.deps.channelAuthService.validateDMSendPermissions({channel, userId: user.id});
		}
		return {canEmbedLinks, canMentionEveryone, canAttachFiles};
	}

	private assertThreadSendAllowed(authChannel: AuthenticatedChannel): void {
		if (authChannel.thread) {
			assertThreadAllowed(threadWriteBlock('send', authChannel.thread.actor));
		}
	}

	private assertForwardableReference(isForwardMessage: boolean, referencedMessage: Message | null): void {
		if (
			isForwardMessage &&
			(referencedMessage?.poll ||
				referencedMessage?.type === MessageTypes.POLL_RESULT ||
				referencedMessage?.messageSnapshots?.[0]?.type === MessageTypes.POLL_RESULT)
		) {
			throw new CannotForwardPollError();
		}
		if (isForwardMessage && referencedMessage?.type === MessageTypes.THREAD_CREATED) {
			throw InputValidationError.fromCode('message_reference', ValidationErrorCodes.CANNOT_REPLY_TO_SYSTEM_MESSAGE);
		}
	}

	private async generateMessageId(channel: Channel): Promise<MessageID> {
		let messageId = createMessageID(await this.deps.snowflakeService.generateForChannel(channel.id));
		for (let attempt = 0; channel.isThread() && BigInt(messageId) <= BigInt(channel.id) && attempt < 3; attempt++) {
			messageId = createMessageID(await this.deps.snowflakeService.generateForChannel(channel.id));
		}
		if (channel.isThread() && BigInt(messageId) <= BigInt(channel.id)) {
			throw new Error('Thread message id must be greater than the thread id');
		}
		return messageId;
	}

	async validateForumStarter({
		user,
		parentAuth,
		data,
	}: {
		user: User;
		parentAuth: AuthenticatedChannel;
		data: MessageRequest;
	}): Promise<void> {
		if (!user.isBot && user.id !== SYSTEM_USER_ID && !(user.flags & UserFlags.HAS_SESSION_STARTED)) {
			throw InputValidationError.fromCode('content', ValidationErrorCodes.MUST_START_SESSION_BEFORE_SENDING);
		}
		const {channel, guild, member, checkPermission, hasPermission} = parentAuth;
		await this.checkMessageSendPermissions({guild, member, channel, data, user, checkPermission, hasPermission});
		this.ensureMessageRequestIsValid({user, data, guildFeatures: guild?.features ?? null});
		this.deps.embedAttachmentResolver.validateAttachmentReferences({
			embeds: data.embeds,
			attachments: data.attachments,
		});
		await this.ensureAttachmentsExist({
			attachments: data.attachments,
			user,
			channelId: channel.id,
			guildFeatures: guild?.features ?? null,
		});
	}

	async validateWebhookForumStarter({parent, data}: {parent: Channel; data: MessageRequest}): Promise<void> {
		if (!parent.guildId) throw new CannotExecuteOnDmError();
		const guild = await this.deps.gatewayService.getGuildData({
			guildId: parent.guildId,
			userId: createUserID(0n),
			skipMembershipCheck: true,
		});
		this.ensureMessageRequestIsValid({user: null, data, guildFeatures: guild?.features ?? null});
		this.deps.embedAttachmentResolver.validateAttachmentReferences({
			embeds: data.embeds,
			attachments: data.attachments,
		});
	}

	private assertNotThreadStarterReference(
		referenceIsThread: boolean,
		referenceChannelId: ChannelID,
		messageId: bigint | string,
	): void {
		if (referenceIsThread && String(messageId) === referenceChannelId.toString()) {
			throw InputValidationError.fromCode('message_reference', ValidationErrorCodes.CANNOT_REPLY_TO_SYSTEM_MESSAGE);
		}
	}

	private async ensureAttachmentsExist({
		attachments,
		user,
		channelId,
		guildFeatures,
	}: {
		attachments?: Array<AttachmentRequestData>;
		user: User;
		channelId: ChannelID;
		guildFeatures: Iterable<string> | null;
	}): Promise<void> {
		if (!attachments || attachments.length === 0) return;
		const uploads = attachments.flatMap((attachment, index) =>
			'upload_filename' in attachment && attachment.upload_filename
				? [
						{
							index,
							filename: attachment.filename,
							pendingUploadTask: startEarly(
								this.deps.attachmentUploadTraceRepository.getPendingUpload({
									uploadKey: attachment.upload_filename,
									userId: user.id,
									channelId,
								}),
							),
							metadataTask: startEarly(
								this.deps.storageService.getObjectMetadata(Config.s3.buckets.uploads, attachment.upload_filename),
							),
						},
					]
				: [],
		);
		const uploadedAttachmentSizes: Array<{
			size: number | bigint;
		}> = [];
		for (const {index, filename, pendingUploadTask, metadataTask} of uploads) {
			const pendingUpload = await pendingUploadTask;
			if (!pendingUpload) {
				throw InputValidationError.fromCode(
					`attachments.${index}.upload_filename`,
					ValidationErrorCodes.UPLOADED_ATTACHMENT_NOT_FOUND,
					{filename},
				);
			}
			const metadata = await metadataTask;
			if (!metadata) {
				throw InputValidationError.fromCode(
					`attachments.${index}.upload_filename`,
					ValidationErrorCodes.UPLOADED_ATTACHMENT_NOT_FOUND,
					{filename},
				);
			}
			uploadedAttachmentSizes.push({size: metadata.contentLength});
		}
		if (uploadedAttachmentSizes.length > 0) {
			this.deps.validationService.validateTotalAttachmentSize(uploadedAttachmentSizes, user, guildFeatures);
		}
	}

	private ensureMessageRequestIsValid({
		user,
		data,
		guildFeatures,
	}: {
		user: User | null;
		data: MessageRequest;
		guildFeatures: Iterable<string> | null;
	}): boolean {
		const isForwardMessage = data.message_reference?.type === MessageReferenceTypes.FORWARD;
		if (isForwardMessage) {
			if (!data.message_reference?.channel_id || !data.message_reference?.message_id) {
				throw InputValidationError.fromCode(
					'message_reference',
					ValidationErrorCodes.FORWARD_REFERENCE_REQUIRES_CHANNEL_AND_MESSAGE,
				);
			}
			if (
				data.content ||
				(data.embeds && data.embeds.length > 0) ||
				(data.attachments && data.attachments.length > 0) ||
				(data.sticker_ids && data.sticker_ids.length > 0)
			) {
				throw InputValidationError.fromCode(
					'message_reference',
					ValidationErrorCodes.FORWARD_MESSAGES_CANNOT_CONTAIN_CONTENT,
				);
			}
		} else {
			this.deps.validationService.validateMessageContent(
				data,
				user,
				user ? {guildFeatures} : {guildFeatures, messageAuthorType: 'webhook'},
			);
		}
		return isForwardMessage;
	}

	private async resolveReferenceContext({
		data,
		channelId,
		channelIsThread,
		isForwardMessage,
		user,
		viewer,
		forwardCopyKeys,
		assertForwardMediaAllowed,
	}: {
		data: MessageRequest;
		channelId: ChannelID;
		channelIsThread: boolean;
		isForwardMessage: boolean;
		user: User;
		viewer: ThreadViewer;
		forwardCopyKeys: Array<string>;
		assertForwardMediaAllowed?: (media: {hasAttachments: boolean; hasEmbeds: boolean}) => void;
	}): Promise<{
		referencedMessage: Message | null;
		referencedChannelGuildId?: GuildID | null;
		messageSnapshots?: Array<MessageSnapshot>;
		forwardSource?: AuthenticatedChannel;
	}> {
		let referenceChannelId = channelId;
		let forwardReferenceAuthChannel: AuthenticatedChannel | null = null;
		let referencedChannelGuildId: GuildID | null | undefined;
		if (isForwardMessage) {
			forwardReferenceAuthChannel = await this.deps.channelAuthService.getChannelAuthenticated({
				userId: user.id,
				viewer,
				channelId: createChannelID(data.message_reference!.channel_id!),
			});
			await this.ensureForwardSourceAccess(forwardReferenceAuthChannel);
			referenceChannelId = forwardReferenceAuthChannel.channel.id;
			referencedChannelGuildId = forwardReferenceAuthChannel.channel.guildId ?? null;
			this.ensureForwardGuildMatches({data, referencedChannelGuildId});
		}
		const referencedMessage = data.message_reference
			? await this.deps.channelRepository.messages.getMessage(
					referenceChannelId,
					createMessageID(data.message_reference.message_id),
				)
			: null;
		if (data.message_reference && !referencedMessage) {
			this.assertNotThreadStarterReference(
				forwardReferenceAuthChannel?.channel.isThread() ?? channelIsThread,
				referenceChannelId,
				data.message_reference.message_id,
			);
			throw new UnknownMessageError();
		}
		this.assertForwardableReference(isForwardMessage, referencedMessage);
		if (
			isForwardMessage &&
			forwardReferenceAuthChannel?.guild &&
			!(await forwardReferenceAuthChannel.hasPermission(Permissions.READ_MESSAGE_HISTORY))
		) {
			assertMessageWithinHistoryCutoff({message: referencedMessage, guild: forwardReferenceAuthChannel.guild});
		}
		let messageSnapshots: Array<MessageSnapshot> | undefined;
		if (isForwardMessage && referencedMessage) {
			messageSnapshots = await createMessageSnapshotsForForward(
				referencedMessage,
				user,
				channelId,
				this.deps.storageService,
				this.deps.snowflakeService,
				this.deps.limitConfigService,
				forwardCopyKeys,
				this.getForwardMediaSelection(data),
				assertForwardMediaAllowed,
			);
		}
		return {
			referencedMessage,
			referencedChannelGuildId,
			messageSnapshots,
			forwardSource: forwardReferenceAuthChannel ?? undefined,
		};
	}

	private getForwardMediaSelection(data: MessageRequest): ForwardMediaSelection | undefined {
		const reference = data.message_reference;
		if (reference?.type !== MessageReferenceTypes.FORWARD) {
			return undefined;
		}
		const attachmentIds = reference.attachment_ids?.length
			? new Set<AttachmentID>(reference.attachment_ids.map((id) => createAttachmentID(id)))
			: undefined;
		const embedIndices = reference.embed_indices?.length ? new Set(reference.embed_indices) : undefined;
		if (!attachmentIds && !embedIndices) {
			return undefined;
		}
		return {attachmentIds, embedIndices};
	}

	private snapshotsContainNsfwContent(snapshots: Array<MessageSnapshot>): boolean {
		for (const snapshot of snapshots) {
			for (const att of snapshot.attachments) {
				if (att.nsfw) return true;
			}
			for (const embed of snapshot.embeds) {
				if (embed.nsfw) return true;
				for (const child of embed.children ?? []) {
					if (child.nsfw) return true;
				}
			}
		}
		return false;
	}

	private async ensureForwardSourceAccess(authChannel: AuthenticatedChannel): Promise<void> {
		if (authChannel.guild) {
			await authChannel.checkPermission(Permissions.VIEW_CHANNEL);
		}
	}

	private ensureForwardGuildMatches({
		data,
		referencedChannelGuildId,
	}: {
		data: MessageRequest;
		referencedChannelGuildId: GuildID | null;
	}): void {
		if (data.message_reference?.guild_id === undefined) {
			return;
		}
		const providedGuildId = createGuildID(data.message_reference.guild_id);
		if (providedGuildId !== referencedChannelGuildId) {
			throw InputValidationError.fromCode(
				'message_reference.guild_id',
				ValidationErrorCodes.GUILD_ID_MUST_MATCH_REFERENCED_MESSAGE,
			);
		}
	}

	private async prepareMessageAttachments({
		user,
		channelId,
		data,
	}: {
		user: User;
		channelId: ChannelID;
		data: MessageRequest;
	}): Promise<{
		attachmentsToProcess?: Array<AttachmentToProcess>;
		favoriteMemeAttachment?: MessageAttachment;
	}> {
		const attachmentsToProcess = this.attachmentsToProcess(data.attachments);
		let favoriteMemeAttachment: MessageAttachment | undefined;
		const savedItemId = data.favorite_item_id ?? data.favorite_meme_id;
		if (savedItemId) {
			favoriteMemeAttachment = await this.deps.operationsHelpers.processFavoriteMeme({
				user,
				channelId,
				favoriteMemeId: savedItemId,
				viaFavorites: data.favorite_item_id != null,
			});
		}
		return {attachmentsToProcess, favoriteMemeAttachment};
	}

	private getMessageTypeForRequest(data: MessageRequest): number {
		if (!data.message_reference) {
			return MessageTypes.DEFAULT;
		}
		const referenceType = data.message_reference.type ?? MessageReferenceTypes.DEFAULT;
		return referenceType === MessageReferenceTypes.FORWARD ? MessageTypes.DEFAULT : MessageTypes.REPLY;
	}

	private buildMessageReferencePayload({
		data,
		referencedMessage,
		guild,
		isForwardMessage,
		referencedChannelGuildId,
	}: {
		data: MessageRequest;
		referencedMessage: Message | null;
		guild: GuildResponse | null;
		isForwardMessage: boolean;
		referencedChannelGuildId?: GuildID | null;
	}): MessageReference | undefined {
		if (!data.message_reference) {
			return undefined;
		}
		const channelId = referencedMessage
			? referencedMessage.channelId
			: createChannelID(data.message_reference.channel_id!);
		let guildId: GuildID | null;
		if (isForwardMessage) {
			guildId = referencedChannelGuildId ?? null;
		} else {
			guildId = guild?.id ? createGuildID(BigInt(guild.id)) : null;
		}
		return {
			message_id: createMessageID(data.message_reference.message_id),
			channel_id: channelId,
			guild_id: guildId,
			type: data.message_reference.type ?? MessageReferenceTypes.DEFAULT,
		};
	}

	async sendMessage({
		user,
		viewer,
		channelId,
		data,
		requestCache,
		forumStarter,
	}: {
		user: User;
		viewer: ThreadViewer;
		channelId: ChannelID;
		data: MessageRequest;
		requestCache: RequestCache;
		forumStarter?: {parentAuth: AuthenticatedChannel};
	}): Promise<SendMessageResult> {
		const authChannel = await this.deps.channelAuthService.getChannelAuthenticated({
			userId: user.id,
			viewer,
			channelId,
		});
		if (!user.isBot && user.id !== SYSTEM_USER_ID && !(user.flags & UserFlags.HAS_SESSION_STARTED)) {
			throw InputValidationError.fromCode('content', ValidationErrorCodes.MUST_START_SESSION_BEFORE_SENDING);
		}
		if (isPersonalNotesChannelId({userId: user.id, channelId})) {
			const message = await this.sendPersonalNoteMessage({authChannel, user, viewer, channelId, data, requestCache});
			return {message, authChannel};
		}
		assertAccountNotLimited(user);
		const {channel, guild, member} = authChannel;
		if (
			(channel.type === ChannelTypes.DM || channel.type === ChannelTypes.GROUP_DM) &&
			user.id !== SYSTEM_USER_ID &&
			(await systemDmsHidden())
		) {
			throw new DirectMessagesDisabledError();
		}
		const {checkPermission, hasPermission} = forumStarter?.parentAuth ?? authChannel;
		const uploadChannelId = forumStarter?.parentAuth.channel.id ?? channelId;
		const {canEmbedLinks, canMentionEveryone, canAttachFiles} = await this.checkMessageSendPermissions({
			guild,
			member,
			channel,
			data,
			user,
			checkPermission,
			hasPermission,
		});
		const needsSlowmodeCheck =
			!forumStarter && guild && channel.rateLimitPerUser && channel.rateLimitPerUser > 0 && !user.isBot;
		const slowmodeBypass = needsSlowmodeCheck ? await hasPermission(Permissions.BYPASS_SLOWMODE) : false;
		const slowmodeKey = needsSlowmodeCheck && !slowmodeBypass ? `slowmode:${channelId}:${user.id}` : null;
		ensureTextChannel(channel);
		this.assertThreadSendAllowed(authChannel);
		const isForwardMessage = this.ensureMessageRequestIsValid({user, data, guildFeatures: guild?.features ?? null});
		this.deps.embedAttachmentResolver.validateAttachmentReferences({
			embeds: data.embeds,
			attachments: data.attachments,
		});
		return this.deps.operationsHelpers.sendOncePerNonce({
			userId: user.id,
			nonce: data.nonce,
			expectedChannelId: channelId,
			existing: (message) => ({message, authChannel}),
			send: (recordNonce) =>
				this.deleteForwardCopiesOnFailure(async (forwardCopyKeys, keepForwardCopies) => {
					const referenceContextTask = startEarly(
						this.resolveReferenceContext({
							data,
							channelId,
							channelIsThread: channel.isThread(),
							isForwardMessage,
							user,
							viewer,
							forwardCopyKeys,
							assertForwardMediaAllowed: guild
								? ({hasAttachments, hasEmbeds}) => {
										if ((hasEmbeds && !canEmbedLinks) || (hasAttachments && !canAttachFiles)) {
											throw new MissingPermissionsError();
										}
									}
								: undefined,
						}),
					);
					const dmRecipientId = this.getOneToOneDmRecipientId(channel, user.id);
					const conversationTask = startEarly(
						dmRecipientId !== null
							? assertMayStartConversation({
									user,
									targetId: dmRecipientId,
									users: this.deps.userRepository,
									messages: this.deps.channelRepository.messages,
									channel,
								})
							: Promise.resolve(),
					);
					const attachmentsExistTask = startEarly(
						this.ensureAttachmentsExist({
							attachments: data.attachments,
							user,
							channelId: uploadChannelId,
							guildFeatures: guild?.features ?? null,
						}),
					);
					const dmNsfwContextTask = startEarly(
						guild ? Promise.resolve(undefined) : this.deps.persistenceService.resolveDmNsfwContext(channel, user.id),
					);
					const messageIdTask = startEarly(
						forumStarter ? Promise.resolve(channelIdToMessageId(channel.id)) : this.generateMessageId(channel),
					);
					const referenceContext = await referenceContextTask;
					const {referencedMessage, referencedChannelGuildId, forwardSource} = referenceContext;
					const messageId = await messageIdTask;
					const poll = data.poll
						? await this.deps.pollBuilder.build({
								poll: data.poll,
								channel,
								guildFeatures: guild?.features ?? null,
								author: user,
								hasPermission: guild ? hasPermission : undefined,
								createdAt: snowflakeToDate(messageId),
							})
						: undefined;
					const messageSnapshots =
						isForwardMessage && referenceContext.messageSnapshots && forwardSource
							? await this.deps.persistenceService.screenForwardSnapshots({
									snapshots: referenceContext.messageSnapshots,
									source: forwardSource,
									destination: {channel, guild},
									channelId,
								})
							: referenceContext.messageSnapshots;
					if (isForwardMessage && messageSnapshots && this.snapshotsContainNsfwContent(messageSnapshots)) {
						const scopeChannel = authChannel.thread?.parent ?? channel;
						const destAllowsNsfw =
							guild != null
								? await this.deps.persistenceService.isEffectivelyNsfw(scopeChannel, guild)
								: scopeChannel.isNsfw;
						if (!destAllowsNsfw) {
							throw new NsfwContentAgeRestrictedError();
						}
					}
					if (data.message_reference && guild && !isForwardMessage) {
						const hasReadHistory = await hasPermission(Permissions.READ_MESSAGE_HISTORY);
						if (!hasReadHistory) {
							assertMessageWithinHistoryCutoff({
								message: referencedMessage,
								guild,
							});
						}
					}
					if (data.message_reference && referencedMessage && !isForwardMessage) {
						const replyableTypes: ReadonlySet<Message['type']> = new Set([MessageTypes.DEFAULT, MessageTypes.REPLY]);
						if (!replyableTypes.has(referencedMessage.type)) {
							throw InputValidationError.fromCode(
								'message_reference',
								ValidationErrorCodes.CANNOT_REPLY_TO_SYSTEM_MESSAGE,
							);
						}
					}
					await conversationTask;
					await attachmentsExistTask;
					const {attachmentsToProcess, favoriteMemeAttachment} = await this.prepareMessageAttachments({
						user,
						channelId,
						data,
					});
					const dmNsfwContext = await dmNsfwContextTask;
					let mentionData: SendMentionData | undefined;
					const shouldExtractMentions =
						channel && !isForwardMessage && (data.content !== undefined || data.message_reference != null);
					if (shouldExtractMentions) {
						const mentionContent = data.content ?? '';
						const mentions = await this.deps.mentionService.extractMentions({
							content: mentionContent,
							referencedMessage: referencedMessage || null,
							message: {
								id: messageId,
								channelId,
								authorId: user.id,
								content: mentionContent,
								flags: this.deps.validationService.calculateMessageFlags(data),
							} as Message,
							channelType: channel.type,
							allowedMentions: data.allowed_mentions || null,
							guild,
							canMentionEveryone,
						});
						const {validUserIds, validRoleIds, validChannelMentions} = await this.deps.mentionService.validateMentions({
							userMentions: mentions.userMentions,
							roleMentions: mentions.roleMentions,
							channelMentions: mentions.channelMentions,
							channel,
							message: {authorId: user.id, webhookId: null},
							guild,
							canMentionRoles: canMentionEveryone,
						});
						mentionData = {
							flags: mentions.flags,
							mentionUserIds: validUserIds,
							mentionRoleIds: validRoleIds,
							mentionChannelIds: validChannelMentions.map((mentionedChannel) =>
								createChannelID(BigInt(mentionedChannel.id)),
							),
							mentionChannels: validChannelMentions,
							mentionEveryone: mentions.mentionsEveryone || mentions.mentionsHere,
							mentionHere: mentions.mentionsHere,
						};
					}
					const messageReference = this.buildMessageReferencePayload({
						data,
						referencedMessage,
						guild,
						isForwardMessage,
						referencedChannelGuildId,
					});
					if (slowmodeKey) {
						const slowmodeResult = await this.deps.rateLimitService.checkLimit({
							identifier: slowmodeKey,
							maxAttempts: 1,
							windowMs: channel.rateLimitPerUser! * 1000,
						});
						if (!slowmodeResult.allowed) {
							throw new SlowmodeRateLimitError({
								retryAfter: slowmodeResult.retryAfter,
								retryAfterDecimal: slowmodeResult.retryAfterDecimal,
							});
						}
					}
					if (authChannel.thread && !forumStarter) {
						await this.deps.threadActivity.beforeUserSend({
							channel,
							parent: authChannel.thread.parent,
							state: authChannel.thread.state,
							member: authChannel.thread.member,
							userId: user.id,
							isBot: user.isBot,
						});
					}
					if (mentionData) await this.admitBulkMention(channel.guildId, guild, mentionData);
					const suppressDmRecipientDelivery = dmRecipientId !== null && isDirectDeliverySuppressed(user);
					const suppressDelivery = suppressDmRecipientDelivery || isContentHidden(user, messageId);
					keepForwardCopies();
					const {message, enqueueDeferredEmbeds} = await this.deps.persistenceService.createMessage({
						messageId,
						channelId,
						user,
						type: this.getMessageTypeForRequest(data),
						content: data.content,
						flags: this.deps.validationService.calculateMessageFlags(data),
						embeds: data.embeds,
						poll,
						attachments: attachmentsToProcess,
						attachmentUploadUserId: user.id,
						uploadChannelId,
						favoriteMemeAttachment,
						stickerIds: data.sticker_ids
							? data.sticker_ids.flatMap((stickerId) => createStickerID(stickerId))
							: undefined,
						messageReference,
						messageSnapshots,
						guildId: guild?.id ? createGuildID(BigInt(guild.id)) : null,
						channel,
						referencedMessage,
						allowedMentions: data.allowed_mentions,
						guild,
						member,
						hasPermission: guild ? hasPermission : undefined,
						mentionData,
						allowEmbeds: canEmbedLinks,
						dmNsfwContext,
						threadInsert: authChannel.thread !== undefined,
					});
					await recordNonce(messageId);
					this.cacheMentionChannels({
						requestCache,
						messageId,
						mentionChannels: mentionData?.mentionChannels,
					});
					if (!suppressDelivery) {
						await this.settlePostCreateWork(messageId, [
							{
								step: 'update_dm_recipients',
								promise: this.deps.processingService.updateDMRecipients({channel, channelId, messageId, requestCache}),
							},
							{
								step: 'process_message_after_creation',
								promise: this.deps.processingService.processMessageAfterCreation({
									message,
									channel,
									guild,
									user,
									data,
									referencedMessage,
									mentionHere: mentionData?.mentionHere ?? false,
								}),
							},
							{
								step: 'update_read_states',
								promise: this.deps.processingService.updateReadStates({user, guild, channel, channelId, messageId}),
							},
							...(authChannel.thread && mentionData && mentionData.mentionUserIds.length > 0
								? [
										{
											step: 'thread_mention_members',
											promise: this.deps.mentionService
												.withoutUsersBlockingAuthor(user.id, mentionData.mentionUserIds)
												.then((mentionUserIds) =>
													this.deps.threadActivity.addMentionedUsers({
														channel,
														parent: authChannel.thread!.parent,
														isModerator: authChannel.thread!.isModerator,
														authorId: user.id,
														mentionUserIds,
													}),
												),
										},
									]
								: []),
						]);
					}
					await this.settlePostCreateWork(messageId, [
						{
							step: 'dispatch',
							promise: suppressDelivery
								? dispatchMessageCreateToUser({
										gatewayService: this.deps.gatewayService,
										channel,
										message,
										userId: user.id,
										currentUserId: user.id,
										nonce: data.nonce,
										tts: data.tts,
										mentionHere: mentionData?.mentionHere ?? false,
									})
								: dispatchMessageCreateBroadcast({
										gatewayService: this.deps.gatewayService,
										channel,
										message,
										currentUserId: user.id,
										nonce: data.nonce,
										tts: data.tts,
										mentionHere: mentionData?.mentionHere ?? false,
									}),
						},
					]);
					emitProductEvent(
						'message.created',
						{
							message_id: message.id.toString(),
							channel_id: channel.id.toString(),
							guild_id: guild?.id ?? null,
							author_id: user.id.toString(),
							delivered: !suppressDelivery,
						},
						{naturalId: message.id.toString()},
					);
					void enqueueDeferredEmbeds().catch((error) => {
						Logger.warn({error, messageId: messageId.toString()}, 'Failed to enqueue deferred embed extraction');
					});
					void Promise.resolve()
						.then(() => getFavorites().service.touchSentCopies(user.id, data.content))
						.catch((error) => {
							Logger.warn({error, messageId: messageId.toString()}, 'Failed to keep sent favorite copies');
						});
					if (authChannel.thread) enqueueThreadSearchSync(channel.id, {activity: true});
					if (channel.indexedAt != null && !suppressDmRecipientDelivery) {
						this.deps.searchService.indexMessage(message, user.isBot);
					}
					return {message, authChannel};
				}),
		});
	}

	async sendSystemMessage(params: {
		channel: Channel;
		messageId: MessageID;
		authorId: UserID | null;
		webhook?: {id: WebhookID; name: string | null; avatarHash: string | null};
		type: MessageTypeValue;
		content: string | null;
		embeds?: Array<MessageEmbed>;
		messageReference?: MessageReference;
		mentionUserIds: Array<UserID>;
	}): Promise<Message> {
		const {channel, messageId, authorId, webhook, type, content, embeds, messageReference, mentionUserIds} = params;
		const {message} = await this.deps.persistenceService.createMessage({
			messageId,
			channelId: channel.id,
			userId: authorId ?? undefined,
			webhookId: webhook?.id,
			webhookName: webhook?.name ?? undefined,
			webhookAvatar: webhook?.avatarHash,
			type,
			content,
			flags: 0,
			guildId: channel.guildId,
			channel,
			messageReference,
			processedEmbeds: embeds,
			mentionData: {
				flags: 0,
				mentionUserIds,
				mentionRoleIds: [],
				mentionChannelIds: [],
				mentionEveryone: false,
			},
			allowEmbeds: embeds !== undefined,
			skipDeferredEmbeds: true,
			skipAuthorAck: true,
			threadInsert: channel.isThread(),
		});
		await this.deps.mentionService.handleMentionTasks({guildId: channel.guildId, message, authorId: SYSTEM_USER_ID});
		await dispatchMessageCreateBroadcast({gatewayService: this.deps.gatewayService, channel, message});
		if (channel.indexedAt != null) {
			this.deps.searchService.indexMessage(message, false);
		}
		return message;
	}

	async editSystemGuildMessage(params: {
		channel: Channel;
		messageId: MessageID;
		content: string;
		mentionUserIds: Array<UserID>;
	}): Promise<Message | null> {
		const {channel, messageId, content, mentionUserIds} = params;
		const updated = await this.deps.messageWriteLock.withFreshMessage(channel.id, messageId, async (fresh) => {
			if (!fresh || fresh.authorId !== SYSTEM_USER_ID) return null;
			const previous = fresh.toRow();
			return this.deps.channelRepository.messages.upsertMessage(
				{
					...previous,
					content,
					edited_timestamp: new Date(),
					mention_users: mentionUserIds.length > 0 ? new Set(mentionUserIds) : null,
				},
				previous,
			);
		});
		if (!updated) return null;
		await dispatchMessageUpdateBroadcast({gatewayService: this.deps.gatewayService, channel, message: updated});
		if (channel.indexedAt != null) {
			this.deps.searchService.updateMessageIndex(updated);
		}
		return updated;
	}

	async sendWebhookMessage({
		webhook,
		thread,
		data,
		username,
		avatar,
		requestCache,
		forumStarter,
	}: {
		webhook: Webhook;
		thread?: Channel | null;
		data: MessageRequest;
		username?: string | null;
		avatar?: string | null;
		requestCache: RequestCache;
		forumStarter?: boolean;
	}): Promise<Message> {
		const channelId = thread?.id ?? webhook.channelId!;
		const channel = thread ?? (await this.deps.channelRepository.channelData.findUnique(channelId));
		if (!channel?.guildId) {
			throw new CannotExecuteOnDmError();
		}
		const guild = await this.deps.gatewayService.getGuildData({
			guildId: channel.guildId,
			userId: createUserID(0n),
			skipMembershipCheck: true,
		});
		const isForwardMessage = this.ensureMessageRequestIsValid({
			user: null,
			data,
			guildFeatures: guild?.features ?? null,
		});
		this.deps.embedAttachmentResolver.validateAttachmentReferences({
			embeds: data.embeds,
			attachments: data.attachments,
		});
		const webhookActorId = createUserID(BigInt(webhook.id));
		return this.deps.operationsHelpers.sendOncePerNonce({
			userId: webhookActorId,
			nonce: data.nonce,
			expectedChannelId: channelId,
			forumParentId: forumStarter ? (thread?.parentId ?? undefined) : undefined,
			existing: (message) => message,
			send: (recordNonce) =>
				this.deleteForwardCopiesOnFailure(async (forwardCopyKeys, keepForwardCopies) => {
					const messageIdTask = startEarly(
						thread && forumStarter ? Promise.resolve(channelIdToMessageId(thread.id)) : this.generateMessageId(channel),
					);
					const attachmentUploadUserIdTask = startEarly(
						this.resolveWebhookAttachmentUploadUserId(webhook, data.attachments),
					);
					let referencedMessage: Message | null = null;
					let messageSnapshots: Array<MessageSnapshot> | undefined;
					if (data.message_reference) {
						const referenceChannelId = isForwardMessage
							? createChannelID(data.message_reference.channel_id!)
							: channelId;
						if (referenceChannelId !== channelId) {
							throw new UnknownMessageError();
						}
						referencedMessage = await this.deps.channelRepository.messages.getMessage(
							referenceChannelId,
							createMessageID(data.message_reference.message_id),
						);
						if (!referencedMessage || (isForwardMessage && referencedMessage.webhookId !== webhook.id)) {
							throw new UnknownMessageError();
						}
						this.assertForwardableReference(isForwardMessage, referencedMessage);
						if (isForwardMessage) {
							messageSnapshots = await createMessageSnapshotsForForward(
								referencedMessage,
								null,
								channelId,
								this.deps.storageService,
								this.deps.snowflakeService,
								this.deps.limitConfigService,
								forwardCopyKeys,
								this.getForwardMediaSelection(data),
							);
						} else {
							const replyableTypes: ReadonlySet<Message['type']> = new Set([MessageTypes.DEFAULT, MessageTypes.REPLY]);
							if (!replyableTypes.has(referencedMessage.type)) {
								throw InputValidationError.fromCode(
									'message_reference',
									ValidationErrorCodes.CANNOT_REPLY_TO_SYSTEM_MESSAGE,
								);
							}
						}
					}
					const messageReference = this.buildMessageReferencePayload({
						data,
						referencedMessage,
						guild,
						isForwardMessage,
						referencedChannelGuildId: channel.guildId,
					});
					if (thread && !forumStarter) {
						await this.deps.threadActivity.beforeWebhookSend(thread);
					}
					const messageId = await messageIdTask;
					const poll = data.poll
						? await this.deps.pollBuilder.build({
								poll: data.poll,
								channel,
								guildFeatures: guild?.features ?? null,
								author: null,
								webhookId: webhook.id,
								createdAt: snowflakeToDate(messageId),
							})
						: undefined;
					let mentionData: SendMentionData | undefined;
					const shouldExtractWebhookMentions =
						channel && !isForwardMessage && (data.content !== undefined || data.message_reference != null);
					if (shouldExtractWebhookMentions) {
						const mentionContent = data.content ?? '';
						const mentions = await this.deps.mentionService.extractMentions({
							content: mentionContent,
							referencedMessage: referencedMessage,
							message: {
								id: messageId,
								channelId,
								webhookId: webhook.id,
								content: mentionContent,
								flags: this.deps.validationService.calculateMessageFlags(data),
							} as Message,
							channelType: channel.type,
							allowedMentions: data.allowed_mentions ?? WEBHOOK_DEFAULT_ALLOWED_MENTIONS,
							guild,
						});
						const {validUserIds, validRoleIds, validChannelMentions} = await this.deps.mentionService.validateMentions({
							userMentions: mentions.userMentions,
							roleMentions: mentions.roleMentions,
							channelMentions: mentions.channelMentions,
							channel,
							message: {authorId: null, webhookId: webhook.id},
							guild,
						});
						mentionData = {
							flags: mentions.flags,
							mentionUserIds: validUserIds,
							mentionRoleIds: validRoleIds,
							mentionChannelIds: validChannelMentions.map((mentionedChannel) =>
								createChannelID(BigInt(mentionedChannel.id)),
							),
							mentionChannels: validChannelMentions,
							mentionEveryone: mentions.mentionsEveryone || mentions.mentionsHere,
							mentionHere: mentions.mentionsHere,
						};
						await this.admitBulkMention(channel.guildId, guild, mentionData);
					}
					const attachmentUploadUserId = await attachmentUploadUserIdTask;
					keepForwardCopies();
					const {message, enqueueDeferredEmbeds} = await this.deps.persistenceService.createMessage({
						messageId,
						channelId,
						webhookId: webhook.id,
						webhookName: username ?? webhook.name!,
						webhookAvatar: avatar ?? webhook.avatarHash,
						type: this.getMessageTypeForRequest(data),
						content: data.content,
						flags: this.deps.validationService.calculateMessageFlags(data),
						embeds: data.embeds,
						poll,
						attachments: this.attachmentsToProcess(data.attachments),
						attachmentUploadUserId,
						uploadChannelId: thread ? (webhook.channelId ?? undefined) : undefined,
						stickerIds: data.sticker_ids
							? data.sticker_ids.flatMap((stickerId) => createStickerID(stickerId))
							: undefined,
						messageReference,
						messageSnapshots,
						guildId: channel.guildId,
						channel,
						guild,
						referencedMessage,
						mentionData,
						allowEmbeds: true,
						threadInsert: thread != null,
					});
					await recordNonce(messageId);
					this.cacheMentionChannels({
						requestCache,
						messageId,
						mentionChannels: mentionData?.mentionChannels,
					});
					await this.deps.mentionService.handleMentionTasks({
						guildId: channel.guildId,
						message,
						authorId: webhookActorId,
						mentionHere: mentionData?.mentionHere ?? false,
					});
					await dispatchMessageCreateBroadcast({
						gatewayService: this.deps.gatewayService,
						channel,
						message,
						nonce: data.nonce,
						mentionHere: mentionData?.mentionHere ?? false,
					});
					void enqueueDeferredEmbeds().catch((error) => {
						Logger.warn({error, messageId: messageId.toString()}, 'Failed to enqueue deferred embed extraction');
					});
					if (thread) enqueueThreadSearchSync(thread.id, {activity: true});
					if (channel.indexedAt != null) {
						this.deps.searchService.indexMessage(message, false);
					}
					return message;
				}),
		});
	}

	async editWebhookMessage({
		webhook,
		thread,
		messageId,
		data,
		requestCache,
	}: {
		webhook: Webhook;
		thread?: Channel | null;
		messageId: MessageID;
		data: MessageUpdateRequest;
		requestCache: RequestCache;
	}): Promise<Message> {
		const channelId = thread?.id ?? webhook.channelId!;
		const channel = thread ?? (await this.deps.channelRepository.channelData.findUnique(channelId));
		if (!channel?.guildId) {
			throw new CannotExecuteOnDmError();
		}
		const existingMessage = await this.deps.channelRepository.messages.getMessage(channelId, messageId);
		if (existingMessage?.webhookId !== webhook.id) throw new UnknownMessageError();
		if (thread) {
			await this.deps.threadActivity.assertWebhookCanEdit(thread);
		}
		const guild = await this.deps.gatewayService.getGuildData({
			guildId: channel.guildId,
			userId: createUserID(0n),
			skipMembershipCheck: true,
		});
		this.deps.validationService.validateMessageEditable(existingMessage);
		this.deps.validationService.validateMessageContent(data, null, {
			isUpdate: true,
			guildFeatures: guild?.features ?? null,
			messageAuthorType: 'webhook',
		});
		if (data.embeds) {
			this.deps.embedAttachmentResolver.validateAttachmentReferences({
				embeds: data.embeds,
				attachments: data.attachments,
				existingAttachments: existingMessage.attachments.map((att) => ({filename: att.filename})),
			});
		}
		const attachmentUploadUserId = await this.resolveWebhookAttachmentUploadUserId(webhook, data.attachments);
		const {message: editedMessage, enqueueDeferredEmbeds} = await this.deps.messageWriteLock.withFreshMessage(
			channelId,
			messageId,
			async (fresh) => {
				if (fresh?.webhookId !== webhook.id) throw new UnknownMessageError();
				return this.deps.crosspostPropagation.withPublishedEditBudget({fresh, actor: 'webhook'}, () =>
					this.deps.persistenceService.updateMessage({
						message: fresh,
						messageId,
						data,
						channel,
						guild,
						attachmentUploadUserId,
						allowEmbeds: true,
					}),
				);
			},
		);
		const updatedMessage = await this.reparseWebhookEditMentions({
			channel,
			guild,
			message: editedMessage,
			data,
			requestCache,
		});
		await dispatchMessageUpdateBroadcast({gatewayService: this.deps.gatewayService, channel, message: updatedMessage});
		await this.deps.crosspostPropagation.propagateEdit(updatedMessage);
		void enqueueDeferredEmbeds().catch((error) => {
			Logger.warn({error, messageId: messageId.toString()}, 'Failed to enqueue deferred embed extraction after edit');
		});
		if (channel.indexedAt != null) {
			this.deps.searchService.updateMessageIndex(updatedMessage);
		}
		return updatedMessage;
	}

	private async reparseWebhookEditMentions({
		channel,
		guild,
		message,
		data,
		requestCache,
	}: {
		channel: Channel;
		guild: GuildResponse | null;
		message: Message;
		data: MessageUpdateRequest;
		requestCache: RequestCache;
	}): Promise<Message> {
		if (data.content === undefined && data.allowed_mentions === undefined && data.embeds === undefined) return message;
		const referencedMessage = message.reference?.messageId
			? await this.deps.channelRepository.messages.getMessage(message.channelId, message.reference.messageId)
			: null;
		const repliedAuthorId = referencedMessage?.authorId;
		const result = await this.deps.processingService.handleMentions({
			channel,
			message,
			referencedMessageOnSend: referencedMessage,
			allowedMentions: data.allowed_mentions ?? {
				...WEBHOOK_DEFAULT_ALLOWED_MENTIONS,
				replied_user: repliedAuthorId != null && message.mentionedUserIds.has(repliedAuthorId),
			},
			guild,
			canMentionEveryone: true,
			canMentionRoles: true,
		});
		this.cacheMentionChannels({requestCache, messageId: message.id, mentionChannels: result.mentionChannels});
		return result.message;
	}

	private async sendPersonalNoteMessage({
		authChannel,
		user,
		viewer,
		channelId,
		data,
	}: {
		authChannel: AuthenticatedChannel;
		user: User;
		viewer: ThreadViewer;
		channelId: ChannelID;
		data: MessageRequest;
		requestCache: RequestCache;
	}): Promise<Message> {
		const {channel} = authChannel;
		if (data.poll) throw new CannotSendPollInPersonalNotesError();
		const isForwardMessage = this.ensureMessageRequestIsValid({user, data, guildFeatures: null});
		this.deps.embedAttachmentResolver.validateAttachmentReferences({
			embeds: data.embeds,
			attachments: data.attachments,
		});
		return this.deps.operationsHelpers.sendOncePerNonce({
			userId: user.id,
			nonce: data.nonce,
			expectedChannelId: channelId,
			existing: (message) => message,
			send: (recordNonce) =>
				this.deleteForwardCopiesOnFailure(async (forwardCopyKeys, keepForwardCopies) => {
					const {referencedMessage, referencedChannelGuildId, messageSnapshots} = await this.resolveReferenceContext({
						data,
						channelId,
						channelIsThread: channel.isThread(),
						isForwardMessage,
						user,
						viewer,
						forwardCopyKeys,
					});
					await this.ensureAttachmentsExist({
						attachments: data.attachments,
						user,
						channelId,
						guildFeatures: null,
					});
					const {attachmentsToProcess, favoriteMemeAttachment} = await this.prepareMessageAttachments({
						user,
						channelId,
						data,
					});
					const messageId = createMessageID(await this.deps.snowflakeService.generateForChannel(channelId));
					const messageReference = this.buildMessageReferencePayload({
						data,
						referencedMessage,
						guild: null,
						isForwardMessage,
						referencedChannelGuildId,
					});
					keepForwardCopies();
					const {message, enqueueDeferredEmbeds} = await this.deps.persistenceService.createMessage({
						messageId,
						channelId,
						user,
						type: this.getMessageTypeForRequest(data),
						content: data.content,
						flags: data.flags ? data.flags & SENDABLE_MESSAGE_FLAGS : 0,
						embeds: data.embeds,
						attachments: attachmentsToProcess,
						attachmentUploadUserId: user.id,
						favoriteMemeAttachment,
						stickerIds: data.sticker_ids
							? data.sticker_ids.flatMap((stickerId) => createStickerID(stickerId))
							: undefined,
						messageReference,
						messageSnapshots,
						guildId: null,
						channel,
					});
					await recordNonce(messageId);
					await dispatchMessageCreateBroadcast({
						gatewayService: this.deps.gatewayService,
						channel,
						message,
						currentUserId: user.id,
						nonce: data.nonce,
						tts: data.tts,
					});
					void enqueueDeferredEmbeds().catch((error) => {
						Logger.warn({error, messageId: messageId.toString()}, 'Failed to enqueue deferred embed extraction');
					});
					if (channel.indexedAt != null) {
						this.deps.searchService.indexMessage(message, user.isBot);
					}
					return message;
				}),
		});
	}

	private async deleteForwardCopiesOnFailure<T>(
		send: (forwardCopyKeys: Array<string>, keepForwardCopies: () => void) => Promise<T>,
	): Promise<T> {
		const forwardCopyKeys: Array<string> = [];
		let kept = false;
		try {
			return await send(forwardCopyKeys, () => {
				kept = true;
			});
		} catch (error) {
			if (!kept) {
				const results = await Promise.allSettled(
					forwardCopyKeys.map((key) => this.deps.storageService.deleteObject(Config.s3.buckets.cdn, key)),
				);
				for (const result of results) {
					if (result.status === 'rejected') {
						Logger.warn({error: result.reason}, 'Failed to delete a forwarded copy after the forward failed');
					}
				}
			}
			throw error;
		}
	}
}
