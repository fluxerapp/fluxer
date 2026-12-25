// SPDX-License-Identifier: AGPL-3.0-or-later

export const SELF_VOICE_MEMBER_KEY = 'self';

export interface PendingSelfVoiceState {
	readonly channelId: string;
	readonly guildId: string | null;
	readonly attemptId: number;
	readonly placeholderKey: typeof SELF_VOICE_MEMBER_KEY;
}
