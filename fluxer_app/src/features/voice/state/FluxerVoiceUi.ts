// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import Guilds from '@app/features/guild/state/Guilds';
import {confirmedCallRoomEngine} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import type {VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {ME} from '@fluxer/constants/src/AppConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {fluxerVoiceJoinGate, fluxerVoicePrewarmPolicy} from '@fluxer/voice_client/support';

interface CallUiKind {
	readonly channelId: string;
	readonly fluxerVoice: boolean;
}

let latchedCallKind: CallUiKind | null = null;

function expectsFluxerVoiceIn(guildId: string | null, channelId: string): boolean {
	const guildEnrolled = guildId !== null && Guilds.getGuild(guildId)?.features.has(GuildFeatures.FLUXER_VOICE) === true;
	const voiceStates = Object.values(VoiceRuntime.getAllVoiceStatesInChannel(guildId ?? ME, channelId));
	return fluxerVoicePrewarmPolicy.expectsFluxerVoice(channelId, {
		guildEnrolled,
		voiceStates,
		joinGateOpen: fluxerVoiceJoinGate().ok,
	});
}

function callTarget(): VoiceCallTarget | null {
	const target = VoiceRuntime.callSlot.target ?? VoiceRuntime.panelTarget;
	if (target !== null) return target;
	const channelId = VoiceRuntime.channelId;
	return channelId === null ? null : {guildId: VoiceRuntime.guildId, channelId};
}

function callUiKind(): CallUiKind | null {
	const target = callTarget();
	if (target === null) {
		latchedCallKind = null;
		return null;
	}
	const confirmed = confirmedCallRoomEngine();
	if (confirmed !== null && confirmed.channelId === target.channelId) {
		latchedCallKind = {channelId: target.channelId, fluxerVoice: confirmed.engine === 'fluxerVoice'};
	} else if (latchedCallKind?.channelId !== target.channelId) {
		latchedCallKind = {
			channelId: target.channelId,
			fluxerVoice: expectsFluxerVoiceIn(target.guildId, target.channelId),
		};
	}
	return latchedCallKind;
}

export function isFluxerVoiceUiActive(): boolean {
	if (!isFluxerVoiceSwitchOn()) return false;
	return callUiKind()?.fluxerVoice === true;
}

export function isFluxerVoiceUiIn(channelId: string): boolean {
	if (!isFluxerVoiceSwitchOn()) return false;
	const kind = callUiKind();
	if (kind !== null && kind.channelId === channelId) return kind.fluxerVoice;
	return expectsFluxerVoiceIn(Channels.getChannel(channelId)?.guildId ?? null, channelId);
}
