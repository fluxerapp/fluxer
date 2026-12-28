// SPDX-License-Identifier: AGPL-3.0-or-later

import {GLASS_THEME_CSS} from '@app/features/mods/builtin/GlassTheme';
import {ORBITAL_RUNNER_THEME_CSS} from '@app/features/mods/builtin/OrbitalRunnerTheme';
import {UPLINK_THEME_CSS} from '@app/features/mods/builtin/UplinkTheme';
import type {Mod} from '@app/features/mods/ModTypes';
import signalDirectMessage from '@app/media/mods/signal-direct-message.mp3';
import signalMessage from '@app/media/mods/signal-message.mp3';
import signalRingtone from '@app/media/mods/signal-ringtone.mp3';
import starChartDirectMessage from '@app/media/mods/star-chart-direct-message.mp3';
import starChartMessage from '@app/media/mods/star-chart-message.mp3';
import starChartRingtone from '@app/media/mods/star-chart-ringtone.mp3';

export const BUILT_IN_MODS: ReadonlyArray<Mod> = [
	{
		id: 'builtin-glass',
		name: 'Glass',
		author: '',
		version: '1.1',
		description: 'Hard-edged blue glass over a star chart that shifts with your mouse, lit by the cursor. No music.',
		themeCss: GLASS_THEME_CSS,
		tracks: [],
		sounds: {},
		typing: {kind: 'preset', preset: 'glass'},
		clicks: {kind: 'preset', preset: 'glass'},
		hasScene: true,
		builtIn: true,
	},
	{
		id: 'builtin-uplink',
		name: 'Uplink',
		author: '',
		version: '1.0',
		description: 'Acid lime, hard edges and glitches, with a dark synth pulse underneath.',
		themeCss: UPLINK_THEME_CSS,
		tracks: [{id: 'builtin-uplink-ambient', title: 'Uplink ambient', source: {kind: 'generated', preset: 'uplink'}}],
		sounds: {
			message: {url: signalMessage},
			'direct-message': {url: signalDirectMessage},
			'incoming-ring': {url: signalRingtone},
		},
		typing: {kind: 'preset', preset: 'terminal'},
		clicks: {kind: 'preset', preset: 'terminal'},
		builtIn: true,
	},
	{
		id: 'builtin-orbital-runner',
		name: 'Orbital Runner',
		author: '',
		version: '1.2',
		description: 'Deep blue glass, a turning star chart and white hover outlines, with quiet pads and distant bells.',
		themeCss: ORBITAL_RUNNER_THEME_CSS,
		tracks: [{id: 'builtin-orbit-ambient', title: 'Orbit ambient', source: {kind: 'generated', preset: 'orbit'}}],
		sounds: {
			message: {url: starChartMessage},
			'direct-message': {url: starChartDirectMessage},
			'incoming-ring': {url: starChartRingtone},
		},
		typing: {kind: 'preset', preset: 'glass'},
		clicks: {kind: 'preset', preset: 'glass'},
		builtIn: true,
	},
];
