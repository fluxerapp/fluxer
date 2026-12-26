// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/UserArea.module.css';
import Mods from '@app/features/mods/state/Mods';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {MusicNoteIcon, PauseIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

export const UserAreaMusicButton: React.FC = observer(() => {
	const track = Mods.currentTrack;
	if (!track || !Mods.settings.showMusicButton) return null;
	const playing = Mods.settings.musicPlaying;
	const label = playing ? `Pause ${track.title}` : `Play ${track.title}`;
	const Icon = playing ? PauseIcon : MusicNoteIcon;
	return (
		<Tooltip text={label} data-flx="mods.user-area-music-button.tooltip">
			<FocusRing offset={-2} data-flx="mods.user-area-music-button.focus-ring">
				<button
					type="button"
					aria-label={label}
					className={styles.controlButton}
					onClick={Mods.togglePlaying}
					data-flx="mods.user-area-music-button.control-button.toggle"
				>
					<Icon weight="fill" className={styles.controlIcon} data-flx="mods.user-area-music-button.control-icon" />
				</button>
			</FocusRing>
		</Tooltip>
	);
});
