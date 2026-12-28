// SPDX-License-Identifier: AGPL-3.0-or-later

import {ParticipantContext, TrackRefContext} from '@app/features/voice/call/CallHooks';
import {voiceStageGridCell} from '@app/features/voice/components/stage/VoiceStageCells';
import {
	type VoiceGridCapacityInfo,
	VoiceStageGrid,
	type VoiceStageGridCell,
} from '@app/features/voice/components/stage/VoiceStageGrid';
import type {VoiceGridEntry} from '@app/features/voice/components/VoiceParticipantConsolidation';
import {VoiceTileGroupContext} from '@app/features/voice/components/VoiceTileGroupContext';
import type React from 'react';
import {useMemo} from 'react';

interface VoiceGridLayoutProps {
	entries: ReadonlyArray<VoiceGridEntry>;
	children: React.ReactElement;
	guildId?: string | null;
	channelId?: string;
	edgeToEdge?: boolean;
	compact?: boolean;
	onCapacityChange?: (info: VoiceGridCapacityInfo) => void;
	onExpandUser: (userId: string) => void;
}

export function VoiceGridLayout({
	entries,
	children,
	guildId = null,
	channelId = '',
	edgeToEdge = false,
	compact = false,
	onCapacityChange,
	onExpandUser,
}: VoiceGridLayoutProps) {
	const cells = useMemo<Array<VoiceStageGridCell>>(
		() =>
			entries.map((entry) => {
				if (entry.kind === 'stage') return voiceStageGridCell(entry, guildId, channelId);
				const groupValue = {
					hiddenConnectionCount: entry.hiddenConnectionCount,
					deviceConnectionCount: entry.deviceConnectionCount,
					isExpanded: entry.isDeviceGroupExpanded,
					isPrimary: Boolean(entry.isDeviceGroupPrimary),
					userId: entry.userId,
					onExpand: () => {
						if (entry.userId) onExpandUser(entry.userId);
					},
				};
				return {
					key: entry.key,
					leaving: entry.leaving === true,
					reserved: false,
					render: () => (
						<TrackRefContext.Provider value={entry.trackRef}>
							<ParticipantContext.Provider value={entry.trackRef.participant}>
								<VoiceTileGroupContext.Provider value={groupValue}>{children}</VoiceTileGroupContext.Provider>
							</ParticipantContext.Provider>
						</TrackRefContext.Provider>
					),
				};
			}),
		[channelId, children, entries, guildId, onExpandUser],
	);
	return (
		<VoiceStageGrid
			cells={cells}
			edgeToEdge={edgeToEdge}
			compact={compact}
			onCapacityChange={onCapacityChange}
			data-flx="voice.voice-grid-layout.voice-stage-grid"
		/>
	);
}
