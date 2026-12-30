// SPDX-License-Identifier: AGPL-3.0-or-later

import {FocusRingWrapper} from '@app/features/ui/components/FocusRingWrapper';
import {usePopout} from '@app/features/ui/hooks/usePopout';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import {
	SOUNDBOARD_TITLE_DESCRIPTOR,
	SoundboardPicker,
} from '@app/features/voice/components/soundboard/SoundboardPicker';
import {isSoundboardCallActive} from '@app/features/voice/state/SoundboardSwitch';
import {useLingui} from '@lingui/react/macro';
import {WaveformIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';

interface SoundboardControlButtonProps {
	className: string;
	activeClassName: string;
	iconClassName: string;
	icon?: React.ReactNode;
}

const SoundboardPopoutButton = observer(function SoundboardPopoutButton({
	className,
	activeClassName,
	iconClassName,
	icon,
}: SoundboardControlButtonProps) {
	const {i18n} = useLingui();
	const {isOpen, openProps} = usePopout('voice-soundboard-picker');
	const label = i18n._(SOUNDBOARD_TITLE_DESCRIPTOR);
	return (
		<Popout
			{...openProps}
			position="top"
			offsetMainAxis={12}
			tooltip={label}
			render={() => <SoundboardPicker data-flx="voice.soundboard-control-button.picker" />}
			data-flx="voice.soundboard-control-button.popout"
		>
			<FocusRingWrapper focusRingOffset={-2} data-flx="voice.soundboard-control-button.focus-ring">
				<button
					type="button"
					className={clsx(className, isOpen && activeClassName)}
					aria-label={label}
					aria-haspopup="dialog"
					aria-expanded={isOpen}
					data-flx="voice.soundboard-control-button.button"
				>
					{icon ?? (
						<WaveformIcon weight="bold" className={iconClassName} data-flx="voice.soundboard-control-button.icon" />
					)}
				</button>
			</FocusRingWrapper>
		</Popout>
	);
});

export const SoundboardControlButton = observer(function SoundboardControlButton({
	className,
	activeClassName,
	iconClassName,
	icon,
}: SoundboardControlButtonProps) {
	if (!isSoundboardCallActive()) return null;
	return (
		<SoundboardPopoutButton
			className={className}
			activeClassName={activeClassName}
			iconClassName={iconClassName}
			icon={icon}
			data-flx="voice.soundboard.soundboard-control-button.soundboard-popout-button"
		/>
	);
});
