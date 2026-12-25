// SPDX-License-Identifier: AGPL-3.0-or-later

import {GroupedVoiceParticipant} from '@app/features/app/components/layout/GroupedVoiceParticipant';
import {LiveKitVoiceParticipantsList} from '@app/features/app/components/layout/LiveKitVoiceParticipantsList';
import {VoiceParticipantItem} from '@app/features/app/components/layout/VoiceParticipantItem';
import styles from '@app/features/app/components/layout/VoiceParticipantsList.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import type {Guild} from '@app/features/guild/models/Guild';
import Users from '@app/features/user/state/Users';
import {resolveVoiceParticipantDisplayState} from '@app/features/voice/components/VoiceParticipantDisplayState';
import {
	createVoiceParticipantSortSnapshot,
	sortVoiceParticipantItemsWithSnapshot,
} from '@app/features/voice/components/VoiceParticipantSortUtils';
import {isVoiceSpeakingShown, selectChannelVoiceMembers} from '@app/features/voice/engine/ChannelVoiceMembers';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {useVoiceSpeakingVersion} from '@app/features/voice/engine/VoiceSpeakingStore';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import ParticipantVolume from '@app/features/voice/state/ParticipantVolume';
import {voiceParticipantRowKey} from '@app/features/voice/utils/VoiceParticipantRows';
import {isParticipantVoicePermissionMuted} from '@app/features/voice/utils/VoicePermissionUtils';
import {observer} from 'mobx-react-lite';
import {useMemo, useRef} from 'react';

interface VoiceParticipantRow {
	key: string;
	userId: string;
	states: Array<VoiceState>;
	isCurrentUser: boolean;
	isSelf: boolean;
	anySpeaking: boolean;
}

function hasUserWithSeveralConnections(voiceStates: Readonly<Record<string, {user_id: string}>>): boolean {
	const userIds = new Set<string>();
	for (const state of Object.values(voiceStates)) {
		if (userIds.has(state.user_id)) return true;
		userIds.add(state.user_id);
	}
	return false;
}

export const VoiceParticipantsList = observer(({guild, channel}: {guild: Guild; channel: Channel}) =>
	isFluxerVoiceSwitchOn() ? (
		<FluxerVoiceParticipantsList
			guild={guild}
			channel={channel}
			data-flx="app.voice-participants-list.fluxer-voice-participants-list"
		/>
	) : (
		<LiveKitVoiceParticipantsList
			guild={guild}
			channel={channel}
			data-flx="app.voice-participants-list.live-kit-voice-participants-list"
		/>
	),
);

const FluxerVoiceParticipantsList = observer(({guild, channel}: {guild: Guild; channel: Channel}) => {
	const mediaEngineVersion = useVoiceRuntimeVersion();
	const voiceStates = VoiceRuntime.getAllVoiceStatesInChannel(guild.id, channel.id);
	const speakingVersion = useVoiceSpeakingVersion(hasUserWithSeveralConnections(voiceStates));
	const pendingSelf = VoiceRuntime.pendingSelfVoiceState;
	const currentUser = Users.currentUser;
	const localSelfMute = LocalVoiceState.getSelfMute();
	const localSelfDeaf = LocalVoiceState.getSelfDeaf();
	const localSelfStream = LocalVoiceState.getSelfStream();
	const localMutes = ParticipantVolume.localMutes;
	const localConnectionId = VoiceRuntime.connectionId;
	const speakingShown = isVoiceSpeakingShown(channel.id);
	const groupedSortSnapshotRef = useRef(createVoiceParticipantSortSnapshot());
	const grouped = useMemo(() => {
		const rows = new Map<string, VoiceParticipantRow>();
		for (const member of selectChannelVoiceMembers(channel.id, guild.id)) {
			const rowKey = voiceParticipantRowKey(member);
			let row = rows.get(rowKey);
			if (!row) {
				row = {
					key: rowKey,
					userId: member.userId,
					states: [],
					isCurrentUser: currentUser?.id === member.userId,
					isSelf: member.isSelf,
					anySpeaking: false,
				};
				rows.set(rowKey, row);
			}
			row.states.push(member.voiceState);
			const participant = VoiceRuntime.getParticipantByUserIdAndConnectionId(member.userId, member.connectionId ?? '');
			const displayState = resolveVoiceParticipantDisplayState({
				participant,
				voiceState: member.voiceState,
				isLocalConnection: member.isSelf,
				localSelfMute,
				localSelfDeaf,
				localSelfStream,
				locallyMuted: ParticipantVolume.isLocalMuted(member.userId),
				permissionMuted: isParticipantVoicePermissionMuted({
					voiceState: member.voiceState,
					guildId: guild.id,
					channelId: channel.id,
					isCurrentUser: row.isCurrentUser,
				}),
			});
			row.anySpeaking = row.anySpeaking || (speakingShown && displayState.speaking);
		}
		return sortVoiceParticipantItemsWithSnapshot(Array.from(rows.values()), {
			snapshot: groupedSortSnapshotRef.current,
			getParticipantKey: (row) => row.key,
			getUserId: (row) => row.userId,
			guildId: guild.id,
			channelId: channel.id,
		});
	}, [
		channel.id,
		currentUser,
		guild.id,
		localConnectionId,
		localSelfDeaf,
		localSelfMute,
		localSelfStream,
		localMutes,
		mediaEngineVersion,
		speakingVersion,
		pendingSelf,
		speakingShown,
		voiceStates,
	]);
	const rows = grouped.flatMap((entry) => {
		const user = Users.getUser(entry.userId);
		return user ? [{...entry, user}] : [];
	});
	if (rows.length === 0) return null;
	return (
		<div className={styles.container} data-flx="app.voice-participants-list.container">
			{rows.map(({key, user, states, isCurrentUser, isSelf, anySpeaking}) => {
				if (isSelf || states.length === 1) {
					return (
						<VoiceParticipantItem
							key={key}
							user={user}
							voiceState={states[0]}
							guildId={guild.id}
							isCurrentUser={isCurrentUser}
							isCurrentUserConnection={isSelf}
							data-flx="app.voice-participants-list.voice-participant-item"
						/>
					);
				}
				return (
					<GroupedVoiceParticipant
						key={key}
						user={user}
						voiceStates={states}
						guildId={guild.id}
						anySpeaking={anySpeaking}
						data-flx="app.voice-participants-list.grouped-voice-participant"
					/>
				);
			})}
		</div>
	);
});
