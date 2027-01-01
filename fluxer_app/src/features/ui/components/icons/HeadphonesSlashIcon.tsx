// SPDX-License-Identifier: AGPL-3.0-or-later

import {type Icon, IconBase, type IconWeight} from '@phosphor-icons/react';
import React from 'react';

const WEIGHTS = new Map<IconWeight, React.ReactElement>([
	[
		'fill',
		<path
			d="M53.92,42.62l160,176a8,8,0,0,1-11.84,10.76L59.59,72.64A88,88,0,0,0,40.36,120H64a24,24,0,0,1,24,24v40a24,24,0,0,1-24,24H48a24,24,0,0,1-24-24V128A104,104,0,0,1,48.72,60.69L42.08,53.38A8,8,0,0,1,53.92,42.62ZM82.12,34.67A104,104,0,0,1,232,128v56A24,24,0,0,1,228.96,195.7A8,8,0,0,1,216.05,197.18L170.28,146.83A8,8,0,0,1,168.31,140.18A24,24,0,0,1,192,120h23.64A88,88,0,0,0,89.18,49.02A8,8,0,0,1,82.12,34.67Z"
			data-flx="ui.icons.headphones-slash-icon.path"
		/>,
	],
]);

export const HeadphonesSlashIcon: Icon = React.forwardRef((props, ref) => (
	<IconBase ref={ref} data-flx="ui.icons.headphones-slash-icon.svg" {...props} weight="fill" weights={WEIGHTS} />
));
