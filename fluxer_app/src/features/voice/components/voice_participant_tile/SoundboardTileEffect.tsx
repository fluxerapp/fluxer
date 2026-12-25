// SPDX-License-Identifier: AGPL-3.0-or-later

import * as AvatarUtils from '@app/features/user/utils/AvatarUtils';
import styles from '@app/features/voice/components/voice_participant_tile/SoundboardTileEffect.module.css';
import SoundboardEffects from '@app/features/voice/state/SoundboardEffects';
import {SpeakerHighIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

interface SoundboardTileEffectProps {
	userId: string;
}

export const SoundboardTileEffect = observer(({userId}: SoundboardTileEffectProps) => {
	const effect = SoundboardEffects.getEffect(userId);
	if (effect === null) return null;
	const emoji = effect.emoji;
	let glyph: React.ReactNode;
	if (emoji?.id) {
		glyph = (
			<img
				key={effect.token}
				src={AvatarUtils.getEmojiURL({id: emoji.id, animated: emoji.animated})}
				alt={emoji.name ?? ''}
				className={styles.emojiImage}
				data-flx="voice.soundboard-tile-effect.emoji-image"
			/>
		);
	} else if (emoji?.name) {
		glyph = (
			<span key={effect.token} className={styles.emojiText} data-flx="voice.soundboard-tile-effect.emoji-text">
				{emoji.name}
			</span>
		);
	} else {
		glyph = (
			<SpeakerHighIcon
				key={effect.token}
				weight="fill"
				className={styles.soundGlyph}
				data-flx="voice.soundboard-tile-effect.sound-glyph"
			/>
		);
	}
	return (
		<div className={styles.effect} aria-hidden="true" data-flx="voice.soundboard-tile-effect.effect">
			{glyph}
		</div>
	);
});
