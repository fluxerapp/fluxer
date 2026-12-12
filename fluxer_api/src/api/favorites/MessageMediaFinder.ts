// SPDX-License-Identifier: AGPL-3.0-or-later

import {isGuardedAttachmentUrl} from '@app/api/attachment/AttachmentPublicUrl';
import {makeSignedAttachmentCdnUrl} from '@app/api/attachment/AttachmentUrls';
import type {AttachmentID, ChannelID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {
	attachmentStorageChannelId,
	isOwnedEmbedAttachment,
	makeAttachmentCdnKey,
} from '@app/api/channel/services/message/MessageHelpers';
import {filenameFromUrl} from '@app/api/favorites/FavoritesKeys';
import {type ResolvedGifProviderSlug, tryExtractGifProviderSlug} from '@app/api/gif/GifProviderUtils';
import type {NatsGifProvider} from '@app/api/gif/NatsGifProvider';
import type {Message} from '@app/api/models/Message';
import {EmbedMediaFlags, MessageAttachmentFlags} from '@fluxer/constants/src/ChannelConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {normalizeFilename} from '@fluxer/schema/src/primitives/FileValidators';
import {attachmentStorageKeyFromUrl} from '@pkgs/media_proxy_utils/src/AttachmentUrlSignature';
import mime from 'mime';

type MessageAttachmentCandidate = Message['attachments'][number];
type MessageEmbedCandidate = Message['embeds'][number];
type EmbedMediaChoice = 'image' | 'video' | 'thumbnail';

export type MessageMedia = {
	attachmentId: AttachmentID | null;
	isExternal: boolean;
	url: string;
	sourceKey: string;
	filename: string;
	contentType: string;
	size: bigint;
	width: number | null;
	height: number | null;
	duration: number | null;
	altText: string | null;
	isGifv: boolean;
	contentHash: string | null;
	placeholder: string | null;
	gifSlug: string | null;
	gifProvider: string | null;
	nsfw: boolean;
};

function isAnimatedAttachment(contentType: string, flags: number | undefined): boolean {
	if (contentType === 'image/gif' || contentType === 'image/apng') return true;
	return ((flags ?? 0) & MessageAttachmentFlags.IS_ANIMATED) !== 0;
}

function isAnimatedEmbedMedia(contentType: string | null | undefined, flags: number | undefined): boolean {
	if (contentType === 'image/gif' || contentType === 'image/apng') return true;
	return ((flags ?? 0) & EmbedMediaFlags.IS_ANIMATED) !== 0;
}

function isAttachmentKeyInChannel(storageKey: string, channelId: ChannelID): boolean {
	const segments = storageKey.split('/');
	return segments.length === 4 && segments[0] === 'attachments' && segments[1] === channelId.toString();
}

function isFavoritableContentType(contentType: string): boolean {
	return contentType.startsWith('image/') || contentType.startsWith('video/') || contentType.startsWith('audio/');
}

export class MessageMediaFinder {
	constructor(private readonly gifService: NatsGifProvider) {}

	async detectGif(url: string): Promise<ResolvedGifProviderSlug | null> {
		const slug = await tryExtractGifProviderSlug(this.gifService, url);
		return slug ? {provider: this.gifService, slug} : null;
	}

	private async detectEmbedGif(pageUrl: string | null | undefined, mediaUrl: string) {
		return (pageUrl ? await this.detectGif(pageUrl) : null) ?? (await this.detectGif(mediaUrl));
	}

	async find(
		message: Message,
		preferredAttachmentId?: string,
		preferredEmbedIndex?: number,
		preferredEmbedMedia?: EmbedMediaChoice | null,
	): Promise<MessageMedia | null> {
		const attachments = this.getMessageAttachmentCandidates(message);
		const embeds = this.getMessageEmbedCandidates(message);
		if (preferredEmbedIndex !== undefined) {
			if (preferredEmbedIndex < 0 || preferredEmbedIndex >= embeds.length) {
				throw InputValidationError.fromCode('embed_index', ValidationErrorCodes.EMBED_INDEX_OUT_OF_BOUNDS, {
					embedIndex: preferredEmbedIndex,
					embedCount: embeds.length,
				});
			}
			return this.mediaFromEmbed(
				embeds[preferredEmbedIndex],
				`embed_${preferredEmbedIndex}`,
				attachmentStorageChannelId(message),
				preferredEmbedMedia,
			);
		}
		if (attachments.length > 0) {
			let attachment: MessageAttachmentCandidate | undefined;
			if (preferredAttachmentId) {
				attachment = attachments.find((a) => a.id.toString() === preferredAttachmentId);
				if (!attachment) {
					throw InputValidationError.fromCode(
						'attachment_id',
						ValidationErrorCodes.ATTACHMENT_ID_NOT_FOUND_IN_MESSAGE,
						{attachmentId: preferredAttachmentId},
					);
				}
			} else {
				attachment = attachments[0];
			}
			const media = attachment ? this.mediaFromAttachment(message, attachment) : null;
			if (media) {
				return media;
			}
		}
		for (const embed of embeds) {
			const media = await this.mediaFromEmbed(embed, 'media', attachmentStorageChannelId(message));
			if (media) return media;
		}
		return null;
	}

	private getMessageAttachmentCandidates(message: Message): Array<MessageAttachmentCandidate> {
		return [...message.attachments, ...message.messageSnapshots.flatMap((snapshot) => snapshot.attachments)];
	}

	private getMessageEmbedCandidates(message: Message): Array<MessageEmbedCandidate> {
		return [...message.embeds, ...message.messageSnapshots.flatMap((snapshot) => snapshot.embeds)];
	}

	private mediaFromAttachment(message: Message, attachment: MessageAttachmentCandidate): MessageMedia | null {
		if (!isFavoritableContentType(attachment.contentType)) {
			return null;
		}
		const isGifv = isAnimatedAttachment(attachment.contentType, attachment.flags);
		return {
			attachmentId: attachment.id,
			isExternal: false,
			url: makeSignedAttachmentCdnUrl(attachmentStorageChannelId(message), attachment.id, attachment.filename),
			sourceKey: makeAttachmentCdnKey(attachmentStorageChannelId(message), attachment.id, attachment.filename),
			filename: attachment.filename,
			contentType: attachment.contentType,
			size: attachment.size,
			width: attachment.width ?? null,
			height: attachment.height ?? null,
			duration: attachment.duration ?? null,
			altText: attachment.description ?? null,
			isGifv,
			contentHash: attachment.contentHash ?? null,
			placeholder: attachment.placeholder ?? null,
			gifSlug: null,
			gifProvider: null,
			nsfw: (attachment.flags & MessageAttachmentFlags.CONTAINS_EXPLICIT_MEDIA) !== 0 || attachment.nsfw === true,
		};
	}

	private async mediaFromEmbed(
		embed: MessageEmbedCandidate,
		fallbackFilename: string,
		channelId: ChannelID,
		choice?: EmbedMediaChoice | null,
	): Promise<MessageMedia | null> {
		const media = (choice ? embed[choice] : null) ?? embed.image ?? embed.video ?? embed.thumbnail;
		if (!media?.url || (isGuardedAttachmentUrl(media.url) && !isOwnedEmbedAttachment(media))) {
			return null;
		}
		const filename = normalizeFilename(filenameFromUrl(media.url) ?? '') || fallbackFilename;
		const contentType = media.contentType ?? mime.getType(filename) ?? 'application/octet-stream';
		if (!isFavoritableContentType(contentType)) {
			return null;
		}
		const candidateKey = attachmentStorageKeyFromUrl(media.url, Config.endpoints.media);
		const sourceKey = candidateKey !== null && isAttachmentKeyInChannel(candidateKey, channelId) ? candidateKey : null;
		const isGifv = embed.type === 'gifv' || isAnimatedEmbedMedia(media.contentType, media.flags);
		const detectedGif = embed.type === 'gifv' ? await this.detectEmbedGif(embed.url, media.url) : null;
		return {
			attachmentId: null,
			isExternal: sourceKey === null,
			url: media.url,
			sourceKey: sourceKey ?? '',
			filename,
			contentType,
			size: BigInt(0),
			width: media.width ?? null,
			height: media.height ?? null,
			duration: null,
			altText: null,
			isGifv,
			contentHash: media.contentHash ?? null,
			placeholder: media.placeholder ?? null,
			gifSlug: detectedGif?.slug ?? null,
			gifProvider: detectedGif?.provider.meta.name ?? null,
			nsfw: embed.nsfw === true || (media.flags & EmbedMediaFlags.CONTAINS_EXPLICIT_MEDIA) !== 0,
		};
	}
}
