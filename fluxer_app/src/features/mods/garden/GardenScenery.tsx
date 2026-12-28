// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Reward, SkyPhase} from '@app/features/mods/garden/GardenModel';
import styles from '@app/features/mods/garden/GardenPanel.module.css';
import {clsx} from 'clsx';

const STARS = [
	[24, 18],
	[70, 40],
	[118, 14],
	[160, 34],
	[214, 20],
	[262, 46],
	[352, 22],
	[372, 54],
];
const RAIN_DROPS = Array.from({length: 26}, (_, index) => index);
const RAINBOW = ['#ff6b6b', '#ffa94d', '#ffe066', '#69db7c', '#4dabf7', '#b197fc'];
const BUTTERFLIES = [
	{x: 96, y: 58, color: '#ff922b'},
	{x: 236, y: 40, color: '#74c0fc'},
	{x: 320, y: 72, color: '#e599f7'},
];

function Butterfly({x, y, color}: {x: number; y: number; color: string}) {
	return (
		<g transform={`translate(${x} ${y})`} data-flx="mods.garden.garden-scenery.butterfly">
			<g className={styles.flutter} data-flx="mods.garden.garden-scenery.flutter">
				<ellipse cx={-4} cy={-2} rx={4.5} ry={6} fill={color} data-flx="mods.garden.garden-scenery.wing-left" />
				<ellipse cx={4} cy={-2} rx={4.5} ry={6} fill={color} data-flx="mods.garden.garden-scenery.wing-right" />
				<path d="M0 -7 V6" stroke="#3b2b2b" strokeWidth={1.6} data-flx="mods.garden.garden-scenery.butterfly-body" />
			</g>
		</g>
	);
}

/** The sky, the weather and what the call has unlocked, drawn behind the plants. */
export function GardenScenery({
	phase,
	raining,
	rewards,
}: {
	phase: SkyPhase;
	raining: boolean;
	rewards: ReadonlyArray<Reward>;
}) {
	return (
		<div className={styles.scenery} aria-hidden="true" data-flx="mods.garden.garden-scenery.scenery">
			<div
				className={clsx(styles.sky, styles.skyLow, (phase === 'sunset' || phase === 'dawn') && styles.skyShown)}
				data-flx="mods.garden.garden-scenery.sky-low"
			/>
			<div
				className={clsx(styles.sky, styles.skyNight, phase === 'night' && styles.skyShown)}
				data-flx="mods.garden.garden-scenery.sky-night"
			/>
			<svg
				viewBox="0 0 384 176"
				preserveAspectRatio="none"
				className={styles.sceneryArt}
				data-flx="mods.garden.garden-scenery.art"
			>
				{phase === 'night' ? (
					<>
						{STARS.map(([x, y]) => (
							<circle key={x} cx={x} cy={y} r={1.4} fill="#ffffff" data-flx="mods.garden.garden-scenery.star" />
						))}
						<path
							d="M316 17 A13 13 0 1 0 325 38 A12 12 0 0 1 316 17 Z"
							fill="#f4f1d0"
							data-flx="mods.garden.garden-scenery.moon"
						/>
					</>
				) : (
					<circle
						cx={344}
						cy={phase === 'day' ? 28 : 92}
						r={15}
						fill={phase === 'day' ? '#ffe066' : '#ff9f5a'}
						data-flx="mods.garden.garden-scenery.sun"
					/>
				)}
				{rewards.includes('rainbow') &&
					RAINBOW.map((color, band) => (
						<path
							key={color}
							d={`M${40 + band * 4} 118 A${152 - band * 4} ${100 - band * 4} 0 0 1 ${344 - band * 4} 118`}
							stroke={color}
							strokeWidth={4}
							fill="none"
							opacity={0.55}
							data-flx="mods.garden.garden-scenery.rainbow-band"
						/>
					))}
				<rect y={118} width={384} height={58} fill="#6aa84f" data-flx="mods.garden.garden-scenery.ground" />
				{rewards.includes('gnome') && (
					<g transform="translate(192 132)" data-flx="mods.garden.garden-scenery.gnome">
						<path d="M-7 14 V2 H7 V14 Z" fill="#3b6fd4" data-flx="mods.garden.garden-scenery.gnome-coat" />
						<circle cy={-3} r={5.5} fill="#f3c6a5" data-flx="mods.garden.garden-scenery.gnome-face" />
						<path d="M-6 -2 L0 11 L6 -2 Z" fill="#ffffff" data-flx="mods.garden.garden-scenery.gnome-beard" />
						<path d="M-7 -5 L0 -24 L7 -5 Z" fill="#d93636" data-flx="mods.garden.garden-scenery.gnome-hat" />
					</g>
				)}
				{phase === 'night' && (
					<rect
						y={118}
						width={384}
						height={58}
						fill="#0b1430"
						opacity={0.45}
						data-flx="mods.garden.garden-scenery.ground-shade"
					/>
				)}
				{rewards.includes('butterflies') &&
					BUTTERFLIES.map((butterfly) => (
						<Butterfly key={butterfly.x} {...butterfly} data-flx="mods.garden.garden-scenery.butterfly-visitor" />
					))}
				{raining && (
					<g className={styles.rain} data-flx="mods.garden.garden-scenery.rain">
						{RAIN_DROPS.map((drop) => (
							<path
								key={drop}
								d={`M${8 + drop * 15} ${((drop * 53) % 150) - 10} l-3 11`}
								stroke="#dcefff"
								strokeWidth={1.5}
								opacity={0.75}
								data-flx="mods.garden.garden-scenery.rain-drop"
							/>
						))}
					</g>
				)}
			</svg>
		</div>
	);
}
