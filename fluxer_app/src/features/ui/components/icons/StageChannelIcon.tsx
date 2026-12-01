// SPDX-License-Identifier: AGPL-3.0-or-later

import {type IconProps, MicrophoneStageIcon} from '@phosphor-icons/react';
import React from 'react';

export const StageChannelIcon = React.forwardRef<SVGSVGElement, IconProps>(({size = 256, ...props}, ref) => (
	<MicrophoneStageIcon
		ref={ref}
		size={size}
		weight="fill"
		aria-hidden={true}
		data-flx="ui.icons.stage-channel-icon.svg"
		{...props}
	/>
));
