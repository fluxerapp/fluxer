// SPDX-License-Identifier: AGPL-3.0-or-later

import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useFrozenRender} from '@app/features/ui/hooks/useFrozenRender';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import tokens from '@app/features/voice/components/stage/StageTokens.module.css';
import StageWaitingMusic, {type StageMusicBlock} from '@app/features/voice/state/StageWaitingMusic';
import {
	MUTE_STAGE_MUSIC_DESCRIPTOR,
	STAGE_MUSIC_DEAFENED_DESCRIPTOR,
	STAGE_MUSIC_LIVE_DESCRIPTOR,
	STAGE_MUSIC_MIC_ON_DESCRIPTOR,
	STAGE_MUSIC_STREAMER_DESCRIPTOR,
	UNMUTE_STAGE_MUSIC_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import type {MessageDescriptor} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useId} from 'react';

const BLOCKED_LABELS: Record<StageMusicBlock, MessageDescriptor> = {
	live: STAGE_MUSIC_LIVE_DESCRIPTOR,
	deafened: STAGE_MUSIC_DEAFENED_DESCRIPTOR,
	streamer: STAGE_MUSIC_STREAMER_DESCRIPTOR,
	mic: STAGE_MUSIC_MIC_ON_DESCRIPTOR,
};

const NOTE_PATH =
	'M210.3,56.34l-80-24A8,8,0,0,0,120,40V148.26A48,48,0,1,0,136,184V98.75l69.7,20.91A8,8,0,0,0,216,112V64A8,8,0,0,0,210.3,56.34Z';

function MusicIcon({muted, className}: {muted: boolean; className?: string}) {
	const maskId = `stage-music-${useId().replace(/[^a-zA-Z0-9_-]/g, '')}`;
	return (
		<svg
			viewBox="0 0 256 256"
			fill="currentColor"
			className={className}
			aria-hidden={true}
			data-flx="voice.stage.stage-music-toggle.music-icon.svg"
		>
			{muted && (
				<mask id={maskId} data-flx="voice.stage.stage-music-toggle.music-icon.mask">
					<rect width="256" height="256" fill="#fff" data-flx="voice.stage.stage-music-toggle.music-icon.rect" />
					<line
						x1="40"
						y1="32"
						x2="216"
						y2="224"
						stroke="#000"
						strokeWidth="48"
						strokeLinecap="round"
						data-flx="voice.stage.stage-music-toggle.music-icon.gap"
					/>
				</mask>
			)}
			<path
				d={NOTE_PATH}
				mask={muted ? `url(#${maskId})` : undefined}
				data-flx="voice.stage.stage-music-toggle.music-icon.note"
			/>
			{muted && (
				<line
					x1="40"
					y1="32"
					x2="216"
					y2="224"
					stroke="currentColor"
					strokeWidth="20"
					strokeLinecap="round"
					data-flx="voice.stage.stage-music-toggle.music-icon.slash"
				/>
			)}
		</svg>
	);
}

export const StageMusicToggle = observer(function StageMusicToggle({
	className,
	activeClassName,
	iconClassName,
}: {
	className: string;
	activeClassName?: string;
	iconClassName: string;
}) {
	const {i18n} = useLingui();
	const blocked = StageWaitingMusic.blocked;
	const muted = blocked !== null || !StageWaitingMusic.on;
	let label = i18n._(muted ? UNMUTE_STAGE_MUSIC_DESCRIPTOR : MUTE_STAGE_MUSIC_DESCRIPTOR);
	if (blocked !== null) label = i18n._(BLOCKED_LABELS[blocked]);
	return useFrozenRender(
		<Tooltip text={label} nudge={6} maxWidth="xl" data-flx="voice.stage.stage-music-toggle.tooltip">
			<FocusRing offset={-2} data-flx="voice.stage.stage-music-toggle.focus-ring">
				<button
					type="button"
					className={clsx(className, !muted && activeClassName, blocked !== null && tokens.musicBlocked)}
					onClick={StageWaitingMusic.toggle}
					aria-label={label}
					aria-disabled={blocked !== null ? true : undefined}
					data-stage-music-toggle=""
					data-flx="voice.stage.stage-music-toggle.button.toggle"
				>
					<MusicIcon muted={muted} className={iconClassName} data-flx="voice.stage.stage-music-toggle.music-icon" />
				</button>
			</FocusRing>
		</Tooltip>,
	);
});
