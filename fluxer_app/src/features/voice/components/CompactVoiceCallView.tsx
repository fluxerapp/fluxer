// SPDX-License-Identifier: AGPL-3.0-or-later

import type {CompactVoiceCallViewProps} from '@app/features/voice/components/compact_voice_call_view/shared';
import {LazyCompactVoiceCallViewInner} from '@app/features/voice/components/LazyVoiceComponents';
import {LiveKitCompactVoiceCallPlaceholderView} from '@app/features/voice/components/livekit_compact_call_view/LiveKitCompactVoiceCallPlaceholderView';
import {useVoiceCallViewPresence} from '@app/features/voice/components/useVoiceCallViewPresence';
import {selectVoiceStagePhaseFor} from '@app/features/voice/engine/VoiceStageSelectors';
import {isFluxerVoiceUiIn} from '@app/features/voice/state/FluxerVoiceUi';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const LiveKitCompactVoiceCallView: React.FC<CompactVoiceCallViewProps> = observer(
	function LiveKitCompactVoiceCallView(props) {
		if (props.mediaMode === 'placeholder') {
			return (
				<LiveKitCompactVoiceCallPlaceholderView
					data-flx="voice.compact-voice-call-view.compact-voice-call-placeholder-view"
					{...props}
				/>
			);
		}
		return (
			<LazyCompactVoiceCallViewInner
				data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner"
				{...props}
			/>
		);
	},
);

const FluxerCompactVoiceCallView: React.FC<CompactVoiceCallViewProps> = observer(
	function FluxerCompactVoiceCallView(props) {
		const lobby =
			props.stageSlot !== undefined &&
			selectVoiceStagePhaseFor(props.channel.guildId ?? null, props.channel.id).mode === 'lobby';
		useVoiceCallViewPresence(props.channel.id, props.audioOnly !== true && !lobby);
		return (
			<LazyCompactVoiceCallViewInner
				data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner"
				{...props}
			/>
		);
	},
);

export const CompactVoiceCallView: React.FC<CompactVoiceCallViewProps> = observer(function CompactVoiceCallView(props) {
	return isFluxerVoiceUiIn(props.channel.id) ? (
		<FluxerCompactVoiceCallView {...props} data-flx="voice.compact-voice-call-view.fluxer-compact-voice-call-view" />
	) : (
		<LiveKitCompactVoiceCallView {...props} data-flx="voice.compact-voice-call-view.live-kit-compact-voice-call-view" />
	);
});
