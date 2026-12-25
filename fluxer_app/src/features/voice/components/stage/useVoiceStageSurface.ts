// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import * as ChannelUtils from '@app/features/channel/utils/ChannelUtils';
import {leaveVoiceChannelAsUser} from '@app/features/voice/commands/VoiceLeaveCommands';
import {STAGE_CALL_DESCRIPTOR} from '@app/features/voice/components/compact_voice_call_view/shared';
import {useConnectionLabel} from '@app/features/voice/components/compact_voice_call_view/useConnectionLabel';
import {
	STAGE_LABEL_DESCRIPTOR,
	VOICE_STAGE_LABEL_DESCRIPTOR,
} from '@app/features/voice/components/stage/VoiceStageViewModel';
import {useVoiceEngineConnectionState} from '@app/features/voice/components/useVoiceEngineConnectionState';
import {
	asVoiceEngineConnectionState,
	VoiceEngineConnectionState,
} from '@app/features/voice/engine/VoiceConnectionStateMachine';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {presentVoiceStageEntries, type VoiceStage} from '@app/features/voice/engine/VoiceStageModel';
import {selectVoiceStagePhaseFor, useVoiceStage} from '@app/features/voice/engine/VoiceStageSelectors';
import type {VoiceStagePhase} from '@app/features/voice/presentation/VoiceStagePhase';
import {getCompactCallHeightKey} from '@app/features/voice/state/CompactVoiceCallHeight';
import FluxerVoiceRollout from '@app/features/voice/state/FluxerVoiceRollout';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {useStageCounts} from '@app/features/voice/state/StageChannels';
import {DISCONNECTED_DESCRIPTOR} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {useCallback, useMemo} from 'react';

export interface VoiceStageSurface {
	readonly guildId: string | null;
	readonly phase: VoiceStagePhase;
	readonly stage: VoiceStage;
	readonly presentCount: number;
	readonly heightKey: string;
	readonly ariaLabel: string;
	readonly handleDisconnect: () => void;
}

export function useVoiceStageSurface(channel: Channel): VoiceStageSurface {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? null;
	const phase = selectVoiceStagePhaseFor(guildId, channel.id);
	const stage = useVoiceStage(guildId, channel.id);
	const presentCount = useMemo(() => presentVoiceStageEntries(stage.entries).length, [stage.entries]);
	const heightKey = getCompactCallHeightKey(channel.id, null);
	const channelName = channel.isPrivate() ? ChannelUtils.getDMDisplayName(channel) : (channel.name ?? '');
	const isStage = channel.isStage();
	const connectionState = useVoiceEngineConnectionState();
	const stageCounts = useStageCounts(isStage ? guildId : null, isStage ? channel.id : null);
	const statusText = useConnectionLabel(connectionState, stageCounts.speakers + stageCounts.listeners);
	let ariaLabel = i18n._(isStage ? STAGE_LABEL_DESCRIPTOR : VOICE_STAGE_LABEL_DESCRIPTOR, {channelName});
	if (isStage && !(isFluxerVoiceSwitchOn() && FluxerVoiceRollout.enabled)) {
		if (!phase.isCallTarget) {
			ariaLabel = i18n._(STAGE_CALL_DESCRIPTOR, {statusText: i18n._(DISCONNECTED_DESCRIPTOR)});
		} else if (asVoiceEngineConnectionState(connectionState) !== VoiceEngineConnectionState.Connected) {
			ariaLabel = statusText;
		} else {
			ariaLabel = i18n._(STAGE_CALL_DESCRIPTOR, {statusText});
		}
	}
	const mode = phase.mode;
	const handleDisconnect = useCallback(() => {
		if (mode === 'frozen') {
			VoiceRuntime.engine?.dismissFailedVoiceConnection();
			return;
		}
		leaveVoiceChannelAsUser();
	}, [mode]);
	return {guildId, phase, stage, presentCount, heightKey, ariaLabel, handleDisconnect};
}
