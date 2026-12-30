// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createEmojiID, createUserID, type GuildID, type UserID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {GatewayVoiceStateEntry, IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import type {Channel} from '@app/api/models/Channel';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import type {ResolvedSoundboardSound, SoundboardSoundAccess} from '@app/api/voice/soundboard/SoundboardSoundAccess';
import {isSoundboardCall, isSoundboardGuildIdActive} from '@app/api/voice/soundboard/SoundboardSwitch';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {InvalidChannelTypeError} from '@fluxer/errors/src/domains/channel/InvalidChannelTypeError';
import {UnknownChannelError} from '@fluxer/errors/src/domains/channel/UnknownChannelError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {NotFoundError} from '@fluxer/errors/src/domains/core/NotFoundError';
import {UnknownGuildSoundboardSoundError} from '@fluxer/errors/src/domains/guild/UnknownGuildSoundboardSoundError';
import {UserNotInVoiceError} from '@fluxer/errors/src/domains/user/UserNotInVoiceError';

const SOUNDBOARD_CHANNEL_TYPES: ReadonlySet<number> = new Set([
	ChannelTypes.GUILD_VOICE,
	ChannelTypes.DM,
	ChannelTypes.GROUP_DM,
]);

interface VoiceChannelEffectEmoji {
	id: string | null;
	name: string | null;
	animated: boolean;
}

export interface VoiceChannelEffectSendEvent {
	channel_id: string;
	guild_id: string | null;
	user_id: string;
	animation_type: number | null;
	animation_id: number;
	emoji: VoiceChannelEffectEmoji | null;
	sound_id: string;
	sound_volume: number;
}

interface SendContext {
	channel: Channel;
	voiceStates: Array<GatewayVoiceStateEntry>;
}

export class SoundboardSendService {
	constructor(
		private readonly channelRepository: ChannelRepository,
		private readonly guildRepository: GuildRepository,
		private readonly userRepository: UserRepository,
		private readonly gatewayService: IGatewayService,
		private readonly access: SoundboardSoundAccess,
	) {}

	async sendSoundboardSound(params: {
		userId: UserID;
		channelId: ChannelID;
		soundId: bigint;
		sourceGuildId: bigint | null;
		chargeSend: () => Promise<void>;
	}): Promise<void> {
		const {userId, channelId, soundId, sourceGuildId, chargeSend} = params;
		const context = await this.loadSendContext(userId, channelId);
		const resolved = await this.access.resolvePlayable(soundId, sourceGuildId);
		if (!resolved) throw new UnknownGuildSoundboardSoundError();
		await this.assertSoundUsableHere(userId, context.channel, resolved);
		await chargeSend();
		await this.fanOut(context, await this.buildEvent(userId, context.channel, resolved, null, 0));
	}

	async sendCustomCallSound(params: {
		userId: UserID;
		channelId: ChannelID;
		animationType: number;
		animationId: number;
	}): Promise<void> {
		const {userId, channelId, animationType, animationId} = params;
		const channel = await this.loadChannel(channelId);
		if (channel.guildId === null) return;
		const context = await this.loadSendContext(userId, channelId, channel);
		const user = await this.userRepository.findUnique(userId);
		if (!this.access.hasPerk(user, 'feature_voice_entrance_sounds')) throw new MissingPermissionsError();
		const joinSound = await this.findJoinSound(userId, channel.guildId);
		if (!joinSound) return;
		const resolved = await this.access.resolveJoinSound(userId, joinSound);
		if (!resolved) return;
		await this.assertSoundUsableHere(userId, channel, resolved);
		await this.fanOut(context, await this.buildEvent(userId, channel, resolved, animationType, animationId));
	}

	private async findJoinSound(userId: UserID, guildId: GuildID) {
		for (const scope of [guildId, null]) {
			const settings = await this.userRepository.findGuildSettings(userId, scope);
			if (settings?.joinSoundId != null && settings.joinSoundGuildId != null) {
				return {sound_id: settings.joinSoundId.toString(), guild_id: settings.joinSoundGuildId.toString()};
			}
		}
		return null;
	}

	private async loadChannel(channelId: ChannelID): Promise<Channel> {
		const channel = await this.channelRepository.channelData.findUnique(channelId);
		if (!channel) throw new UnknownChannelError();
		if (!SOUNDBOARD_CHANNEL_TYPES.has(channel.type)) throw new InvalidChannelTypeError();
		return channel;
	}

	private async loadSendContext(userId: UserID, channelId: ChannelID, loaded?: Channel): Promise<SendContext> {
		const channel = loaded ?? (await this.loadChannel(channelId));
		const guildId = channel.guildId ?? undefined;
		const {voiceStates} = await this.gatewayService.getVoiceStatesForChannel({guildId, channelId});
		const own = voiceStates.filter(
			(state) => state.userId === userId.toString() && state.channelId === channelId.toString(),
		);
		if (own.length === 0) throw new UserNotInVoiceError();
		if (!isSoundboardCall(voiceStates)) throw new NotFoundError({code: APIErrorCodes.NOT_FOUND});
		if (
			!own.some(
				(state) => state.mute === false && state.deaf === false && state.selfDeaf === false && state.suppress === false,
			)
		) {
			throw new MissingPermissionsError();
		}
		if (channel.guildId !== null) {
			const allowed = await this.gatewayService.checkPermission({
				guildId: channel.guildId,
				userId,
				channelId,
				permission: Permissions.SPEAK | Permissions.USE_SOUNDBOARD,
			});
			if (!allowed) throw new MissingPermissionsError();
		}
		return {channel, voiceStates};
	}

	private async assertSoundUsableHere(
		userId: UserID,
		channel: Channel,
		resolved: ResolvedSoundboardSound,
	): Promise<void> {
		if (resolved.kind === 'guild' && !(await isSoundboardGuildIdActive(resolved.sound.guildId))) {
			throw new UnknownGuildSoundboardSoundError();
		}
		if (resolved.kind !== 'guild' || resolved.sound.guildId === channel.guildId) return;
		if (channel.guildId !== null) {
			const allowed = await this.gatewayService.checkPermission({
				guildId: channel.guildId,
				userId,
				channelId: channel.id,
				permission: Permissions.USE_EXTERNAL_SOUNDS,
			});
			if (!allowed) throw new MissingPermissionsError();
		}
		await this.access.assertGuildSoundUsable({
			user: await this.userRepository.findUnique(userId),
			userId,
			sound: resolved.sound,
			targetGuildId: channel.guildId,
		});
	}

	private async buildEvent(
		userId: UserID,
		channel: Channel,
		resolved: ResolvedSoundboardSound,
		animationType: number | null,
		animationId: number,
	): Promise<VoiceChannelEffectSendEvent> {
		const base = {
			channel_id: channel.id.toString(),
			guild_id: channel.guildId?.toString() ?? null,
			user_id: userId.toString(),
			animation_type: animationType,
			animation_id: animationId,
		};
		switch (resolved.kind) {
			case 'default':
				return {
					...base,
					emoji: resolved.sound.emoji_name ? {id: null, name: resolved.sound.emoji_name, animated: false} : null,
					sound_id: resolved.sound.sound_id,
					sound_volume: resolved.sound.volume,
				};
			case 'legacy':
				return {...base, emoji: null, sound_id: resolved.sound.soundId.toString(), sound_volume: 1};
			case 'guild':
				return {
					...base,
					emoji: await this.guildSoundEmoji(resolved.sound.emojiId, resolved.sound.emojiName),
					sound_id: resolved.sound.id.toString(),
					sound_volume: resolved.sound.volume,
				};
		}
	}

	private async guildSoundEmoji(
		emojiId: bigint | null,
		emojiName: string | null,
	): Promise<VoiceChannelEffectEmoji | null> {
		if (emojiId === null) return emojiName ? {id: null, name: emojiName, animated: false} : null;
		const emoji = await this.guildRepository.getEmojiById(createEmojiID(emojiId));
		return emoji ? {id: emoji.id.toString(), name: emoji.name, animated: emoji.isAnimated} : null;
	}

	private async fanOut(context: SendContext, event: VoiceChannelEffectSendEvent): Promise<void> {
		const recipients = new Set(context.voiceStates.map((state) => state.userId));
		await Promise.all(
			[...recipients].map(async (recipient) => {
				try {
					await this.gatewayService.dispatchPresence({
						userId: createUserID(BigInt(recipient)),
						event: 'VOICE_CHANNEL_EFFECT_SEND',
						data: event,
					});
				} catch (error) {
					Logger.warn({error, recipient, channelId: event.channel_id}, 'Failed to dispatch VOICE_CHANNEL_EFFECT_SEND');
				}
			}),
		);
	}
}
