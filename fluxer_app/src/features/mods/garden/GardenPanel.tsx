// SPDX-License-Identifier: AGPL-3.0-or-later

import CallGarden from '@app/features/mods/garden/CallGarden';
import {
	ALL_SPECIES,
	countPicks,
	type Garden,
	type GrowthStage,
	getSky,
	type PlotView,
	REWARDS,
	type Reward,
	type SkyPhase,
	type Species,
	viewPlot,
} from '@app/features/mods/garden/GardenModel';
import styles from '@app/features/mods/garden/GardenPanel.module.css';
import {GardenPlant} from '@app/features/mods/garden/GardenPlant';
import {GardenScenery} from '@app/features/mods/garden/GardenScenery';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {usePrefersReducedMotion} from '@app/features/ui/hooks/usePrefersReducedMotion';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useEffect, useReducer, useState} from 'react';

export const CALL_GARDEN_TITLE = 'Call garden';

const SPECIES_NAMES: Record<Species, string> = {
	carrot: 'Carrot',
	daisy: 'Daisy',
	poppy: 'Poppy',
	tulip: 'Tulip',
	tomato: 'Tomato plant',
	lavender: 'Lavender',
	sunflower: 'Sunflower',
	pumpkin: 'Pumpkin',
	cherry: 'Cherry tree',
	moonflower: 'Moonflower',
	goldenrose: 'Golden rose',
};

const STAGE_NAMES: Record<GrowthStage, string> = {
	waiting: 'not planted yet',
	seed: 'a seed',
	sprout: 'sprouting',
	leafy: 'growing leaves',
	budding: 'nearly there',
	ready: 'ready',
};

const SKY_NAMES: Record<SkyPhase, string> = {day: 'Day', sunset: 'Sunset', night: 'Night', dawn: 'Dawn'};

const REWARD_NAMES: Record<Reward, string> = {
	butterflies: 'butterflies',
	rainbow: 'a rainbow',
	gnome: 'a garden gnome',
};

function formatMinutes(ms: number): string {
	const minutes = Math.floor(ms / 60_000);
	if (minutes < 1) return 'Just planted';
	if (minutes < 60) return `Growing for ${minutes} min`;
	return `Growing for ${Math.floor(minutes / 60)} h ${minutes % 60} min`;
}

function describePlot(view: PlotView): string {
	const minutes = Math.max(1, Math.ceil(view.remainingMs / 60_000));
	if (view.stage === 'waiting') return `Gets planted in ${minutes} min`;
	if (view.stage === 'ready') return `${SPECIES_NAMES[view.species]}, ready. Click to pick it`;
	const name = view.revealed ? SPECIES_NAMES[view.species] : 'Mystery plant';
	const progress = `${name}, ${STAGE_NAMES[view.stage]}, ${minutes} min left`;
	if (view.hasBug) return `${progress}. A bug is on it! Click to shoo it away`;
	return view.canWater ? `${progress}. Click to water it` : `${progress}. Watered just now`;
}

function describeReward(picks: number): string {
	const next = REWARDS.find((entry) => picks < entry.picks);
	if (!next) return `${picks} picked together. Everything is unlocked!`;
	return `${picks} of ${next.picks} picked together to unlock ${REWARD_NAMES[next.reward]}`;
}

const PlotButton = observer(function PlotButton({
	garden,
	index,
	now,
	onPick,
}: {
	garden: Garden;
	index: number;
	now: number;
	onPick: (species: Species) => void;
}) {
	const [effect, setEffect] = useState({count: 0, symbol: ''});
	const view = viewPlot(garden, index, now);
	if (!view) return null;
	const ready = view.stage === 'ready';
	const usable = ready || view.hasBug || view.canWater;
	const label = describePlot(view);
	const showEffect = (symbol: string) => setEffect(({count}) => ({count: count + 1, symbol}));
	const handleClick = () => {
		if (ready) {
			const picked = CallGarden.pick(index);
			if (picked) onPick(picked);
		} else if (view.hasBug) {
			CallGarden.shoo(index);
			showEffect('💨');
		} else if (view.canWater) {
			CallGarden.water(index);
			showEffect('💧');
		}
	};
	return (
		<Tooltip text={label} data-flx="mods.garden.garden-panel.plot-tooltip">
			<FocusRing offset={-2} data-flx="mods.garden.garden-panel.plot-focus-ring">
				<button
					type="button"
					className={clsx(styles.plot, usable && styles.plotUsable, ready && styles.plotReady)}
					aria-label={`Plot ${index + 1}. ${label}`}
					aria-disabled={!usable}
					onClick={handleClick}
					data-flx="mods.garden.garden-panel.plot-button"
				>
					<GardenPlant view={view} data-flx="mods.garden.garden-panel.plant" />
					{effect.count > 0 && (
						<span
							key={effect.count}
							className={styles.effect}
							aria-hidden="true"
							data-flx="mods.garden.garden-panel.effect"
						>
							{effect.symbol}
						</span>
					)}
				</button>
			</FocusRing>
		</Tooltip>
	);
});

export const GardenPanel = observer(function GardenPanel({embedded = false}: {embedded?: boolean}) {
	const [, tick] = useReducer((count: number) => count + 1, 0);
	const [picked, setPicked] = useState<Species | null>(null);
	const reducedMotion = usePrefersReducedMotion();
	const {garden, collection, shared} = CallGarden;
	useEffect(() => {
		const timer = setInterval(tick, 1000);
		return () => clearInterval(timer);
	}, []);
	// Read on every render, since clicks and messages from the call change the garden between ticks.
	const now = Date.now();
	const sharingHint = shared
		? 'Everyone in this call tends the same garden. Water plants to help them along.'
		: 'Only you can see this garden. Water plants to help them along.';
	const sky = garden && getSky(garden, now);
	const picks = garden ? countPicks(garden) : 0;
	const rewards = REWARDS.filter((entry) => picks >= entry.picks).map((entry) => entry.reward);
	const found = ALL_SPECIES.filter((species) => collection[species]);
	return (
		<section
			className={clsx(styles.panel, embedded && styles.embedded, reducedMotion && styles.still)}
			aria-label={CALL_GARDEN_TITLE}
			data-flx="mods.garden.garden-panel.panel"
		>
			<div className={styles.header} data-flx="mods.garden.garden-panel.header">
				{!embedded && <span data-flx="mods.garden.garden-panel.title">{CALL_GARDEN_TITLE}</span>}
				{garden && sky && (
					<span className={styles.elapsed} data-flx="mods.garden.garden-panel.elapsed">
						{`${SKY_NAMES[sky.phase]}${sky.raining ? ', raining' : ''} · ${formatMinutes(now - garden.startedAt)}`}
					</span>
				)}
			</div>
			{garden && sky ? (
				<div className={styles.scene} data-flx="mods.garden.garden-panel.scene">
					<GardenScenery
						phase={sky.phase}
						raining={sky.raining}
						rewards={rewards}
						data-flx="mods.garden.garden-panel.scenery"
					/>
					{garden.plots.map((_, index) => (
						<PlotButton
							key={index}
							garden={garden}
							index={index}
							now={now}
							onPick={setPicked}
							data-flx="mods.garden.garden-panel.plot"
						/>
					))}
				</div>
			) : (
				<p className={styles.hint} data-flx="mods.garden.garden-panel.empty">
					Join a call to start a garden.
				</p>
			)}
			<p className={styles.hint} aria-live="polite" data-flx="mods.garden.garden-panel.hint">
				{picked ? `You picked a ${SPECIES_NAMES[picked].toLowerCase()}! A new seed is in its place.` : sharingHint}
			</p>
			{garden && (
				<p className={styles.goal} data-flx="mods.garden.garden-panel.goal">
					{describeReward(picks)}
				</p>
			)}
			{found.length > 0 && (
				<ul
					className={styles.collection}
					aria-label={`Your collection, ${found.length} of ${ALL_SPECIES.length} kinds`}
					data-flx="mods.garden.garden-panel.collection"
				>
					{found.map((species) => (
						<li key={species} className={styles.collected} data-flx="mods.garden.garden-panel.collected">
							{`${SPECIES_NAMES[species]} × ${collection[species]}`}
						</li>
					))}
				</ul>
			)}
		</section>
	);
});
