// SPDX-License-Identifier: AGPL-3.0-or-later

import i18n from '@app/app/I18n';
import Channels from '@app/features/channel/state/Channels';
import {showNotification} from '@app/features/notification/utils/NotificationUtils';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import StreamerMode from '@app/features/streamer_mode/state/StreamerMode';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import {closeStageInviteModal, openStageInviteModal} from '@app/features/voice/components/stage/StageInviteModal';
import {openStageWelcomeOnce} from '@app/features/voice/components/stage/StageWelcomeModal';
import {useVoiceParticipantAvatarEntries} from '@app/features/voice/components/VoiceParticipantAvatarList';
import {getEffectiveAudioState} from '@app/features/voice/engine/VoiceEffectiveAudioState';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageChannels from '@app/features/voice/state/StageChannels';
import {postRaiseHandLine, retireRaiseHandLines} from '@app/features/voice/state/StageRaiseHandLines';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import StageWaitingMusic, {type StageMusicBlock} from '@app/features/voice/state/StageWaitingMusic';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {
	INVITED_NOTIFICATION_DESCRIPTOR,
	INVITED_NOTIFICATION_NO_TOPIC_DESCRIPTOR,
	MOVED_TO_AUDIENCE_TOAST_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, resolveStageRole, type StageRole} from '@app/features/voice/utils/StageUtils';
import Window from '@app/features/window/state/Window';
import {observer} from 'mobx-react-lite';
import {useEffect, useRef, useState} from 'react';

function announce(previous: StageRole, next: StageRole, channelId: string, channelName: string): void {
	const self = StageCommands.consumeSelfStageTransition(next);
	if (next === 'invited') {
		SoundCommands.playSound(SoundType.Unmute);
		if (!Window.focused) {
			const topic = StageChannels.getInstance(channelId)?.topic;
			void showNotification({
				title: channelName,
				body: topic
					? i18n._(INVITED_NOTIFICATION_DESCRIPTOR, {channel: channelName, topic})
					: i18n._(INVITED_NOTIFICATION_NO_TOPIC_DESCRIPTOR, {channel: channelName}),
				playSound: false,
			});
		}
		return;
	}
	if (self || next !== 'audience' || previous !== 'speaker' || !StageChannels.isLive(channelId)) return;
	ToastCommands.createToast({type: 'info', children: i18n._(MOVED_TO_AUDIENCE_TOAST_DESCRIPTOR)});
}

const MUSIC_UNDER_VOICE = 0.35;
const MUSIC_FULL_AFTER_QUIET_MS = 3000;
const MUSIC_DEFAULT_SETTLE_MS = 4000;

function useRecentlySpeaking(speaking: boolean): boolean {
	const [recent, setRecent] = useState(speaking);
	useEffect(() => {
		if (speaking) {
			setRecent(true);
			return;
		}
		const timer = window.setTimeout(() => setRecent(false), MUSIC_FULL_AFTER_QUIET_MS);
		return () => window.clearTimeout(timer);
	}, [speaking]);
	return recent || speaking;
}

interface MusicDefault {
	key: string | null;
	on: boolean;
	settled: boolean;
}

function useMusicDefault(key: string | null, live: boolean, speaking: boolean): boolean {
	const initial = !live || !speaking;
	const [state, setState] = useState<MusicDefault>({key, on: initial, settled: false});
	const current = state.key === key ? state : {key, on: initial, settled: false};
	if (current !== state) setState(current);
	useEffect(() => {
		const timer = window.setTimeout(
			() => setState((previous) => (previous.key === key ? {...previous, settled: true} : previous)),
			MUSIC_DEFAULT_SETTLE_MS,
		);
		return () => window.clearTimeout(timer);
	}, [key]);
	const turnOff = live && speaking && current.on && !current.settled;
	useEffect(() => {
		if (turnOff) setState((previous) => (previous.key === key ? {...previous, on: false} : previous));
	}, [turnOff, key]);
	return current.on && !turnOff;
}

export const StageSessionManager = observer(function StageSessionManager() {
	useVoiceRuntimeVersion();
	const guildId = VoiceRuntime.guildId;
	const channelId = VoiceRuntime.channelId;
	const channel = channelId ? Channels.getChannel(channelId) : null;
	const stage = channel?.isStage() && guildId ? channel : null;
	const localState = stage ? VoiceRuntime.getCurrentUserVoiceState(guildId) : null;
	const role = stage && localState?.channel_id === stage.id ? resolveStageRole(localState) : null;
	const previous = useRef<{channelId: string; role: StageRole} | null>(null);
	const inviteShown = useRef<string | null>(null);
	const seenHands = useRef<{channelId: string; users: Set<string>} | null>(null);
	const moderating = stage !== null && canManageStageSpeakers(stage);
	const raisedUsers: Array<string> = [];
	if (stage && moderating && guildId) {
		for (const voiceState of Object.values(VoiceRuntime.getAllVoiceStatesInChannel(guildId, stage.id))) {
			if (voiceState.user_id && resolveStageRole(voiceState) === 'requesting') raisedUsers.push(voiceState.user_id);
		}
	}
	const raisedKey = raisedUsers.sort().join(',');
	const speakers = useVoiceParticipantAvatarEntries({guildId, channelId: stage?.id ?? null});
	const speaking = speakers.some((entry) => entry.speaking);
	const recentlySpeaking = useRecentlySpeaking(speaking);
	const live = stage !== null && StageChannels.isLive(stage.id);
	const musicConnection = stage?.id ?? null;
	const musicAutoOn = useMusicDefault(musicConnection ? `${musicConnection}:${live}` : null, live, speaking);
	const audio = getEffectiveAudioState();
	let musicBlock: StageMusicBlock | null = null;
	if (audio.effectiveDeaf) musicBlock = 'deafened';
	else if (StreamerMode.shouldDisableSounds) musicBlock = 'streamer';
	else if (role === 'speaker' && !audio.effectiveMute) musicBlock = 'mic';
	useEffect(() => {
		StageWaitingMusic.setConnection(musicConnection, musicAutoOn, musicBlock);
	}, [musicConnection, musicAutoOn, musicBlock]);
	const musicWanted = role !== null && StageWaitingMusic.audible;
	const outputVolume = VoiceSettings.getOutputVolume() * (recentlySpeaking ? MUSIC_UNDER_VOICE : 1);
	useEffect(() => {
		StageWaitingMusic.sync(musicWanted, outputVolume);
	}, [musicWanted, outputVolume]);
	useEffect(() => () => StageWaitingMusic.sync(false, 0), []);
	useEffect(() => {
		if (!stage || !moderating) {
			seenHands.current = null;
			retireRaiseHandLines(null, new Set());
			return;
		}
		const now = new Set(raisedKey ? raisedKey.split(',') : []);
		const last = seenHands.current;
		seenHands.current = {channelId: stage.id, users: now};
		retireRaiseHandLines(stage.id, now);
		if (!last || last.channelId !== stage.id) return;
		for (const userId of now) {
			if (!last.users.has(userId)) postRaiseHandLine(stage.id, userId);
		}
	}, [moderating, raisedKey, stage]);
	useEffect(() => {
		StageChannels.setJoinedStage(stage ? guildId : null, stage?.id ?? null);
	}, [guildId, stage]);
	useEffect(() => () => StageChannels.setJoinedStage(null, null), []);
	const inviteKey = stage && role === 'invited' ? `${stage.id}:${localState?.request_to_speak_timestamp ?? ''}` : null;
	useEffect(() => {
		if (inviteKey === null) {
			if (role !== null) inviteShown.current = null;
			closeStageInviteModal();
			return;
		}
		if (inviteShown.current === inviteKey) return;
		inviteShown.current = inviteKey;
		openStageInviteModal();
	}, [inviteKey, role]);
	useEffect(() => {
		const last = previous.current;
		if (!stage || role === null) {
			previous.current = null;
			return;
		}
		previous.current = {channelId: stage.id, role};
		if (last?.channelId !== stage.id && role === 'audience' && !moderating && !StageStartDraft.isDrafting(stage.id)) {
			openStageWelcomeOnce();
		}
		if (last?.channelId === stage.id && last.role !== role) {
			announce(last.role, role, stage.id, stage.name ?? '');
		}
	}, [moderating, role, stage]);
	return null;
});
