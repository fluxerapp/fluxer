// SPDX-License-Identifier: AGPL-3.0-or-later

import GuildMembers from '@app/features/member/state/GuildMembers';
import {prewarmSounds, SoundType, warmCallSoundOutput} from '@app/features/notification/utils/SoundUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import Users from '@app/features/user/state/Users';
import * as AvatarUtils from '@app/features/user/utils/AvatarUtils';
import {TILE_AVATAR_MEDIA_SIZE} from '@app/features/voice/components/voice_participant_tile/shared';
import type {VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';
import {warmVoiceAudioDevices} from '@app/features/voice/engine/VoiceSharedAudioContext';
import {ME} from '@fluxer/constants/src/AppConstants';

const logger = new Logger('VoicePrewarm');

export const PREWARM_AVATAR_LIMIT = 12;
export const AVATAR_DECODES_IN_FLIGHT = 4;

const JOIN_SOUNDS: ReadonlyArray<SoundType> = [
	SoundType.UserJoin,
	SoundType.UserLeave,
	SoundType.UserMove,
	SoundType.VoiceDisconnect,
	SoundType.OutgoingRing,
];

export type VoicePrewarmTrigger =
	| 'channelRow'
	| 'dmCallButton'
	| 'watchControl'
	| 'streamHoverCard'
	| 'quickSwitcher'
	| 'incomingRing'
	| 'sessionRestore';

export interface VoicePrewarmHost {
	preloadViews(): void;
	warmAudioDevices(): void;
	prewarmSounds(): void;
	decodeImage(url: string): Promise<void>;
	avatarUrl(userId: string, guildId: string | null): string | null;
}

function decodeImageInBrowser(url: string): Promise<void> {
	if (typeof Image === 'undefined') return Promise.resolve();
	const image = new Image();
	image.decoding = 'async';
	image.src = url;
	return image.decode().catch(() => {});
}

function tileAvatarUrl(userId: string, guildId: string | null): string | null {
	const user = Users.getUser(userId);
	if (!user) return null;
	const member = guildId === null ? null : GuildMembers.getMember(guildId, userId);
	if (guildId !== null && member) {
		return AvatarUtils.getGuildMemberDisplayAvatarURL({
			guildId,
			user: {id: userId, avatar: user.avatar},
			memberAvatar: member.avatar ?? null,
			avatarUnset: member.isAvatarUnset(),
			animated: false,
			size: TILE_AVATAR_MEDIA_SIZE,
		});
	}
	return AvatarUtils.getUserAvatarURL({id: userId, avatar: user.avatar}, false, TILE_AVATAR_MEDIA_SIZE);
}

export const browserVoicePrewarmHost: VoicePrewarmHost = {
	preloadViews: () => {
		void import('@app/features/voice/components/LazyVoiceComponents').then(
			({LazyCompactVoiceCallViewInner, LazyVoiceCallView}) => {
				void LazyCompactVoiceCallViewInner.preload();
				void LazyVoiceCallView.preload();
			},
			(error: unknown) => logger.debug('Voice call views failed to preload', {error}),
		);
	},
	warmAudioDevices: warmVoiceAudioDevices,
	prewarmSounds: () => prewarmSounds(JOIN_SOUNDS),
	decodeImage: decodeImageInBrowser,
	avatarUrl: tileAvatarUrl,
};

export class VoicePrewarm {
	private viewsPreloaded = false;
	private soundsPrewarmed = false;
	private readonly decodedUsers = new Set<string>();
	private readonly avatarQueue: Array<string> = [];
	private readonly queuedUrls = new Map<string, string>();
	private inFlight = 0;
	private readonly warmTargets = new Set<string>();

	constructor(private readonly host: VoicePrewarmHost = browserVoicePrewarmHost) {}

	preloadViews(): void {
		if (this.viewsPreloaded) return;
		this.viewsPreloaded = true;
		this.host.preloadViews();
	}

	warmTarget(
		target: VoiceCallTarget,
		states: ReadonlyArray<Pick<NormalizedVoiceState, 'user_id'>>,
		selfUserId: string | null,
	): void {
		this.warmTargets.add(targetKey(target));
		this.preloadViews();
		if (!this.soundsPrewarmed) {
			this.soundsPrewarmed = true;
			this.host.prewarmSounds();
		}
		const guildId = target.guildId === ME ? null : target.guildId;
		const userIds: Array<string> = [];
		for (const voiceState of states) {
			if (userIds.length >= PREWARM_AVATAR_LIMIT) break;
			if (!userIds.includes(voiceState.user_id)) userIds.push(voiceState.user_id);
		}
		if (selfUserId !== null && !userIds.includes(selfUserId)) userIds.push(selfUserId);
		for (const userId of userIds) this.queueAvatar(userId, guildId);
		this.pumpAvatars();
	}

	wasWarmed(target: VoiceCallTarget): boolean {
		return this.warmTargets.has(targetKey(target));
	}

	warmOutputForActivation(): void {
		warmCallSoundOutput();
	}

	warmAudioDevices(): void {
		this.host.warmAudioDevices();
	}

	get avatarDecodesInFlight(): number {
		return this.inFlight;
	}

	private queueAvatar(userId: string, guildId: string | null): void {
		if (this.decodedUsers.has(userId)) return;
		const url = this.host.avatarUrl(userId, guildId);
		if (url === null) return;
		this.decodedUsers.add(userId);
		this.queuedUrls.set(userId, url);
		this.avatarQueue.push(userId);
	}

	private pumpAvatars(): void {
		while (this.inFlight < AVATAR_DECODES_IN_FLIGHT) {
			const userId = this.avatarQueue.shift();
			if (userId === undefined) return;
			const url = this.queuedUrls.get(userId);
			this.queuedUrls.delete(userId);
			if (url === undefined) continue;
			this.inFlight += 1;
			void this.host.decodeImage(url).finally(() => {
				this.inFlight -= 1;
				this.pumpAvatars();
			});
		}
	}
}

function targetKey(target: VoiceCallTarget): string {
	return `${target.guildId ?? ME}:${target.channelId}`;
}
