// SPDX-License-Identifier: AGPL-3.0-or-later

import type {PlotView, Species} from '@app/features/mods/garden/GardenModel';
import styles from '@app/features/mods/garden/GardenPanel.module.css';
import type React from 'react';

const CENTER_X = 32;
const GROUND_Y = 150;

type Flower = Exclude<Species, 'carrot' | 'tomato' | 'pumpkin' | 'cherry'>;

function portion(growth: number, from: number, to: number): number {
	return Math.min(1, Math.max(0, (growth - from) / (to - from)));
}

function Petals({count, rx, ry, color}: {count: number; rx: number; ry: number; color: string}) {
	return Array.from({length: count}, (_, index) => {
		const angle = (index * 360) / count;
		return (
			<ellipse
				key={angle}
				cy={-ry}
				rx={rx}
				ry={ry}
				fill={color}
				transform={`rotate(${angle})`}
				data-flx="mods.garden.garden-plant.petal"
			/>
		);
	});
}

const FLOWER_HEADS: Record<Flower, React.ReactNode> = {
	sunflower: (
		<>
			<Petals count={14} rx={3.4} ry={9} color="#f7b733" data-flx="mods.garden.garden-plant.sunflower-petals" />
			<circle r={7.5} fill="#5b3716" data-flx="mods.garden.garden-plant.sunflower-center" />
		</>
	),
	tulip: (
		<path
			d="M-10 4 C-13 -8 -10 -16 -9 -20 L-4 -13 L0 -22 L4 -13 L9 -20 C10 -16 13 -8 10 4 C6 9 -6 9 -10 4 Z"
			fill="#ef5da8"
			data-flx="mods.garden.garden-plant.tulip"
		/>
	),
	daisy: (
		<>
			<Petals count={11} rx={3} ry={7.5} color="#ffffff" data-flx="mods.garden.garden-plant.daisy-petals" />
			<circle r={5} fill="#ffd23f" data-flx="mods.garden.garden-plant.daisy-center" />
		</>
	),
	lavender: Array.from({length: 7}, (_, row) => (
		<ellipse
			key={row}
			cx={row % 2 === 0 ? -3 : 3}
			cy={12 - row * 5.5}
			rx={5.5 - row * 0.45}
			ry={4}
			fill={row % 2 === 0 ? '#8d6be8' : '#a98bf5'}
			data-flx="mods.garden.garden-plant.lavender"
		/>
	)),
	poppy: (
		<>
			<Petals count={5} rx={7.5} ry={7} color="#e8432e" data-flx="mods.garden.garden-plant.poppy-petals" />
			<circle r={4} fill="#2a1420" data-flx="mods.garden.garden-plant.poppy-center" />
		</>
	),
	moonflower: (
		<>
			<circle r={21} fill="#a8d8ff" opacity={0.4} data-flx="mods.garden.garden-plant.moonflower-glow" />
			<Petals count={6} rx={6} ry={9} color="#dcefff" data-flx="mods.garden.garden-plant.moonflower-petals" />
			<circle r={4.5} fill="#7cb8ff" data-flx="mods.garden.garden-plant.moonflower-center" />
		</>
	),
	goldenrose: (
		<>
			<circle r={20} fill="#ffe27a" opacity={0.4} data-flx="mods.garden.garden-plant.goldenrose-glow" />
			<Petals count={7} rx={6.5} ry={7} color="#e0a100" data-flx="mods.garden.garden-plant.goldenrose-outer" />
			<Petals count={5} rx={5} ry={5} color="#f6c42c" data-flx="mods.garden.garden-plant.goldenrose-middle" />
			<circle r={4} fill="#ffe58a" data-flx="mods.garden.garden-plant.goldenrose-center" />
		</>
	),
};

function Leaf({y, side, size}: {y: number; side: 1 | -1; size: number}) {
	return (
		<path
			d="M0 0 C6 -9 16 -9 21 -4 C15 3 6 4 0 0 Z"
			fill="#4caf50"
			transform={`translate(${CENTER_X} ${y}) scale(${side * size} ${size})`}
			data-flx="mods.garden.garden-plant.leaf"
		/>
	);
}

function Stem({growth, height, children}: {growth: number; height: number; children: React.ReactNode}) {
	const topY = GROUND_Y - height;
	const leafSize = portion(growth, 0.12, 0.6);
	return (
		<>
			<path
				d={`M${CENTER_X} ${GROUND_Y} Q${CENTER_X - 4} ${GROUND_Y - height / 2} ${CENTER_X} ${topY}`}
				stroke="#3d9142"
				strokeWidth={2 + growth * 1.5}
				strokeLinecap="round"
				fill="none"
				data-flx="mods.garden.garden-plant.stem"
			/>
			<Leaf y={GROUND_Y - height * 0.3} side={1} size={leafSize} data-flx="mods.garden.garden-plant.leaf-low" />
			<Leaf y={GROUND_Y - height * 0.5} side={-1} size={leafSize} data-flx="mods.garden.garden-plant.leaf-high" />
			<g transform={`translate(${CENTER_X} ${topY})`} data-flx="mods.garden.garden-plant.head">
				{children}
			</g>
		</>
	);
}

/** Everything that is not a flower is drawn around its spot on the ground, at full size. */
const GROUND_PLANTS: Record<Exclude<Species, Flower>, (ripeness: number) => React.ReactNode> = {
	carrot: (ripeness) => (
		<>
			<ellipse
				cy={1 - ripeness * 4}
				rx={4 + ripeness * 4}
				ry={3 + ripeness * 6}
				fill="#f58220"
				data-flx="mods.garden.garden-plant.carrot-root"
			/>
			{[-34, -17, 0, 17, 34].map((angle) => (
				<path
					key={angle}
					d="M0 -4 C-5 -18 -4 -30 0 -42 C4 -30 5 -18 0 -4 Z"
					fill={angle % 34 === 0 ? '#4caf50' : '#3d9142'}
					transform={`rotate(${angle} 0 -4)`}
					data-flx="mods.garden.garden-plant.carrot-top"
				/>
			))}
		</>
	),
	tomato: (ripeness) => (
		<>
			<path d="M0 0 V-88" stroke="#a9794a" strokeWidth={3} data-flx="mods.garden.garden-plant.tomato-stake" />
			{[-20, -42, -64, -82].map((y, row) => (
				<ellipse
					key={y}
					cx={row % 2 === 0 ? -5 : 5}
					cy={y}
					rx={19 - row * 2}
					ry={14}
					fill={row % 2 === 0 ? '#3d9142' : '#4caf50'}
					data-flx="mods.garden.garden-plant.tomato-leaves"
				/>
			))}
			{[
				[-12, -24],
				[10, -38],
				[-7, -56],
				[9, -72],
			].map(([x, y]) => (
				<circle
					key={y}
					cx={x}
					cy={y}
					r={2 + ripeness * 5}
					fill={ripeness >= 1 ? '#e53935' : '#c0ca33'}
					data-flx="mods.garden.garden-plant.tomato-fruit"
				/>
			))}
		</>
	),
	pumpkin: (ripeness) => (
		<>
			<path
				d="M-24 -2 C-16 -22 14 -26 24 -4"
				stroke="#3d9142"
				strokeWidth={3}
				fill="none"
				data-flx="mods.garden.garden-plant.pumpkin-vine"
			/>
			<ellipse cx={-20} cy={-8} rx={10} ry={8} fill="#4caf50" data-flx="mods.garden.garden-plant.pumpkin-leaf" />
			<ellipse cx={20} cy={-10} rx={10} ry={8} fill="#3d9142" data-flx="mods.garden.garden-plant.pumpkin-leaf" />
			<g transform={`scale(${0.25 + ripeness * 0.75})`} data-flx="mods.garden.garden-plant.pumpkin-fruit">
				{[-12, 12, 0].map((x) => (
					<ellipse
						key={x}
						cx={x}
						cy={-15}
						rx={11}
						ry={16}
						fill={x === 0 ? '#ff9a2e' : '#ec7a12'}
						data-flx="mods.garden.garden-plant.pumpkin-rib"
					/>
				))}
				<path d="M-2 -30 L0 -39 L5 -38 L3 -30 Z" fill="#4e7d2c" data-flx="mods.garden.garden-plant.pumpkin-stalk" />
			</g>
		</>
	),
	cherry: (ripeness) => (
		<>
			<path
				d="M-5 0 C-3 -25 -3 -40 -4 -62 L4 -62 C3 -40 3 -25 6 0 Z"
				fill="#7a4b2a"
				data-flx="mods.garden.garden-plant.cherry-trunk"
			/>
			{[
				[-14, -72, 15],
				[14, -74, 15],
				[0, -90, 18],
				[0, -70, 14],
			].map(([x, y, r]) => (
				<circle
					key={`${x}:${y}`}
					cx={x}
					cy={y}
					r={r}
					fill={ripeness > 0 ? '#f8a9c8' : '#5dae61'}
					data-flx="mods.garden.garden-plant.cherry-canopy"
				/>
			))}
			{[
				[-16, -76],
				[-4, -96],
				[12, -84],
				[16, -68],
				[-3, -72],
			].map(([x, y]) => (
				<circle
					key={`${x}:${y}`}
					cx={x}
					cy={y}
					r={ripeness * 3.5}
					fill="#ffe3ee"
					data-flx="mods.garden.garden-plant.cherry-blossom"
				/>
			))}
		</>
	),
};

function isFlower(species: Species): species is Flower {
	return !(species in GROUND_PLANTS);
}

function PlantBody({view}: {view: PlotView}) {
	const {species, growth, revealed} = view;
	const ripeness = portion(growth, 0.7, 1);
	if (!isFlower(species) && revealed) {
		const size = 0.35 + 0.65 * portion(growth, 0.35, 0.9);
		return (
			<g
				transform={`translate(${CENTER_X} ${GROUND_Y}) scale(${size})`}
				data-flx="mods.garden.garden-plant.ground-plant"
			>
				{GROUND_PLANTS[species](ripeness)}
			</g>
		);
	}
	const bud = portion(growth, 0.5, 0.7);
	return (
		<Stem growth={growth} height={6 + 90 * growth ** 0.75} data-flx="mods.garden.garden-plant.flower-stem">
			{isFlower(species) && revealed ? (
				<g transform={`scale(${0.35 + ripeness * 0.65})`} data-flx="mods.garden.garden-plant.flower">
					{FLOWER_HEADS[species]}
				</g>
			) : (
				<ellipse cy={-2} rx={3 + bud * 2} ry={4 + bud * 3} fill="#6cc070" data-flx="mods.garden.garden-plant.bud" />
			)}
		</Stem>
	);
}

function Bug() {
	return (
		<g transform="translate(46 132)" className={styles.bug} data-flx="mods.garden.garden-plant.bug">
			<ellipse rx={7} ry={5.5} fill="#e53935" data-flx="mods.garden.garden-plant.bug-shell" />
			<circle cx={-6.5} r={3.2} fill="#22181c" data-flx="mods.garden.garden-plant.bug-head" />
			<path d="M-3 0 H7" stroke="#22181c" strokeWidth={1} data-flx="mods.garden.garden-plant.bug-line" />
			<circle cx={1} cy={-2.8} r={1.3} fill="#22181c" data-flx="mods.garden.garden-plant.bug-spot-top" />
			<circle cx={2} cy={2.8} r={1.3} fill="#22181c" data-flx="mods.garden.garden-plant.bug-spot-bottom" />
		</g>
	);
}

export function GardenPlant({view}: {view: PlotView}) {
	const {stage} = view;
	return (
		<svg viewBox="0 0 64 170" className={styles.plant} aria-hidden="true" data-flx="mods.garden.garden-plant.svg">
			<ellipse cx={CENTER_X} cy={153} rx={25} ry={8} fill="#6b4423" data-flx="mods.garden.garden-plant.soil" />
			<ellipse cx={CENTER_X} cy={151} rx={20} ry={4.5} fill="#835630" data-flx="mods.garden.garden-plant.soil-top" />
			{stage === 'seed' && (
				<ellipse cx={CENTER_X} cy={149} rx={3.5} ry={2.5} fill="#e4c590" data-flx="mods.garden.garden-plant.seed" />
			)}
			{stage !== 'waiting' && stage !== 'seed' && (
				<g className={styles.sway} data-flx="mods.garden.garden-plant.sway">
					<PlantBody view={view} data-flx="mods.garden.garden-plant.body" />
				</g>
			)}
			{view.hasBug && <Bug data-flx="mods.garden.garden-plant.bug-visitor" />}
		</svg>
	);
}
