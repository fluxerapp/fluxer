// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type CompactVoiceCallPresentationModel,
	resolveCompactVoiceCallPresentationModel,
} from '@app/features/voice/components/compact_voice_call_view/CompactVoiceCallPresentationStateMachine';
import type {VoiceStageMode} from '@app/features/voice/presentation/VoiceStagePhase';
import {msg} from '@lingui/core/macro';

export const VOICE_STAGE_LABEL_DESCRIPTOR = msg({
	message: 'Voice call, {channelName}',
	comment:
		'Accessible name of the call area on a voice channel or call page. {channelName} is the channel or conversation name. It never changes while connecting.',
});
export const STAGE_LABEL_DESCRIPTOR = msg({
	message: 'Stage, {channelName}',
	comment:
		'Accessible name of the call area on a stage channel page. {channelName} is the stage channel name. It never changes while connecting.',
});

export interface VoiceStageViewInput {
	readonly stageEnabled: boolean;
	readonly stageChannel: boolean;
	readonly mode: VoiceStageMode;
	readonly presentCount: number;
	readonly hasAvatarFallback: boolean;
	readonly audioOnly: boolean;
	readonly fillHeight: boolean;
	readonly showAvatarFallback: boolean;
	readonly hasRenderableCallMedia: boolean;
	readonly contentHeight?: number | null;
}

export interface VoiceStageViewModel extends CompactVoiceCallPresentationModel {
	readonly showEmptyState: boolean;
	readonly selfReserved: boolean;
}

export function resolveVoiceStageView(input: VoiceStageViewInput): VoiceStageViewModel {
	const live = !input.stageEnabled || input.mode === 'live';
	const emptyLobby = input.stageEnabled && input.presentCount === 0;
	const showEmptyState = input.mode === 'lobby' && input.hasAvatarFallback && (input.stageChannel || emptyLobby);
	const model = resolveCompactVoiceCallPresentationModel({
		audioOnly: input.audioOnly || showEmptyState,
		fillHeight: input.fillHeight,
		showAvatarFallback: input.showAvatarFallback,
		hasRenderableCallMedia: live && input.hasRenderableCallMedia,
		contentHeight: input.contentHeight,
	});
	return {...model, showEmptyState, selfReserved: input.stageEnabled && !live};
}
