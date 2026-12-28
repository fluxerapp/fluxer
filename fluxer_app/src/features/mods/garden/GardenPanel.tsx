// SPDX-License-Identifier: AGPL-3.0-or-later

import CallGarden from '@app/features/mods/garden/CallGarden';
import {
	drawDecor,
	drawGardener,
	drawPlant,
	drawTrowel,
	drawWateringCan,
	SKY_NAMES,
} from '@app/features/mods/garden/GardenArt';
import {onGardenChat} from '@app/features/mods/garden/GardenChat';
import {getGenes, KIND_INFO, PLANT_KINDS, type PlantKind} from '@app/features/mods/garden/GardenGenes';
import {GardenPainter} from '@app/features/mods/garden/GardenPainter';
import styles from '@app/features/mods/garden/GardenPanel.module.css';
import {GardenWorld, type Member, type Tool} from '@app/features/mods/garden/GardenWorld';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {usePrefersReducedMotion} from '@app/features/ui/hooks/usePrefersReducedMotion';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {Fragment, useCallback, useEffect, useRef, useState} from 'react';

export const CALL_GARDEN_TITLE = 'Call garden';

const MUTED_KEY = 'fluxer:mods:garden-muted';
const MY_COLOR = '#f4f8f7';
const ICON_PIXELS = 88;
const LONGEST_FRAME_SECONDS = 0.05;
const HINT_MS = 5000;
const FIRST_HINT_MS = 12_000;
const NEWS_MS = 6500;
const CONFIRM_MS = 4000;
const FIRST_HINT =
	'Walk with WASD or the arrow keys, jump with Space, or click where you want to go. Hold Alt for grow times.';

interface ToolInfo {
	tool: Tool;
	name: string;
	hint: string;
}

const TOOL_GROUPS: ReadonlyArray<ReadonlyArray<ToolInfo>> = [
	[
		{tool: 'hand', name: 'Hand', hint: 'click to walk, drag a plant to move it, brush past things'},
		{tool: 'water', name: 'Watering can', hint: 'hold to pour. Wet plants grow faster'},
	],
	PLANT_KINDS.map((kind) => ({tool: kind, name: KIND_INFO[kind].name, hint: KIND_INFO[kind].hint})),
	[
		{tool: 'lamp', name: 'Lantern', hint: 'warm light for the evening'},
		{tool: 'bench', name: 'Bench', hint: 'somewhere for everyone to sit'},
		{tool: 'dig', name: 'Trowel', hint: 'click something to dig it up'},
	],
];
const TOOLS = TOOL_GROUPS.flat();

const ICON_PLANTS: Record<PlantKind, {seed: number; fill: number}> = {
	daisy: {seed: 12, fill: 1.25},
	bell: {seed: 5, fill: 1.05},
	spike: {seed: 8, fill: 1.1},
	fern: {seed: 4, fill: 1.05},
	cap: {seed: 9, fill: 1.4},
	tree: {seed: 21, fill: 1.08},
};

function drawToolIcon(canvas: HTMLCanvasElement | null, tool: Tool): void {
	const c = canvas?.getContext('2d');
	if (!c) return;
	c.setTransform(2, 0, 0, 2, 44, 80);
	c.clearRect(-44, -80, ICON_PIXELS, ICON_PIXELS);
	switch (tool) {
		case 'hand':
			c.scale(0.62, 0.62);
			c.translate(-1, -2);
			drawGardener(
				c,
				{
					color: MY_COLOR,
					facing: 1,
					speed: 0,
					step: 1.2,
					rising: 0,
					sitting: false,
					watering: false,
					waving: false,
				},
				0,
			);
			return;
		case 'water':
			c.translate(-1, -18);
			c.scale(1.45, 1.45);
			drawWateringCan(c, 0, 0, 0);
			return;
		case 'lamp':
			c.scale(0.6, 0.6);
			c.translate(-6, 0);
			drawDecor(c, tool);
			return;
		case 'bench':
			c.scale(0.46, 0.46);
			c.translate(0, -16);
			drawDecor(c, tool);
			return;
		case 'dig':
			c.translate(1, -17);
			c.rotate(0.7);
			drawTrowel(c);
			return;
		default: {
			const {seed, fill} = ICON_PLANTS[tool];
			const genes = getGenes(tool, seed, null);
			const size = 36 / (fill * genes.height);
			c.scale(size, size);
			if (tool === 'bell') c.translate(genes.bow < 0 ? 24 : -24, 0);
			drawPlant(c, genes, 1, 0, 0);
		}
	}
}

/** The same colour for the same person in every garden. */
function colorOf(userId: string): string {
	let hash = 0;
	for (const character of userId) hash = (Math.imul(hash, 31) + character.charCodeAt(0)) >>> 0;
	return `hsl(${hash % 360} 62% 74%)`;
}

function readMembers(): ReadonlyArray<Member> {
	const members = new Map<string, Member>();
	const {guildId, channelId} = MediaEngine;
	for (const participant of Object.values(MediaEngine.participants)) {
		const {userId, isLocal, isSpeaking} = participant;
		if (!userId) continue;
		const user = Users.getUser(userId);
		const known = members.get(userId);
		members.set(userId, {
			id: userId,
			name: user ? NicknameUtils.getNickname(user, guildId, channelId ?? undefined) : 'Someone',
			color: isLocal ? MY_COLOR : colorOf(userId),
			talking: isSpeaking || known?.talking === true,
			isMe: isLocal || known?.isMe === true,
		});
	}
	const me = Users.getCurrentUser();
	if (me && ![...members.values()].some((member) => member.isMe)) {
		const name = NicknameUtils.getNickname(me, guildId, channelId ?? undefined);
		members.set(me.id, {id: me.id, name, color: MY_COLOR, talking: members.get(me.id)?.talking === true, isMe: true});
	}
	return [...members.values()];
}

interface Notice {
	text: string;
	ms: number;
}

/** Shows a line of text for a while. A new line starts the wait again. */
function useNotice(first: Notice | null): [string | null, (text: string, ms: number) => void] {
	const [notice, setNotice] = useState(first);
	useEffect(() => {
		if (!notice) return;
		const timer = setTimeout(() => setNotice(null), notice.ms);
		return () => clearTimeout(timer);
	}, [notice]);
	const show = useCallback((text: string, ms: number) => setNotice({text, ms}), []);
	return [notice?.text ?? null, show];
}

function ToolButton({info, active, onChoose}: {info: ToolInfo; active: boolean; onChoose: (info: ToolInfo) => void}) {
	const {tool, name} = info;
	const drawIcon = useCallback((canvas: HTMLCanvasElement | null) => drawToolIcon(canvas, tool), [tool]);
	return (
		<Tooltip text={name} data-flx="mods.garden.garden-panel.tool-button.tooltip">
			<button
				type="button"
				className={styles.tool}
				aria-label={name}
				aria-pressed={active}
				onClick={() => onChoose(info)}
				data-flx="mods.garden.garden-panel.tool-button.button"
			>
				<canvas
					ref={drawIcon}
					className={styles.toolIcon}
					width={ICON_PIXELS}
					height={ICON_PIXELS}
					data-flx="mods.garden.garden-panel.tool-button.icon"
				/>
			</button>
		</Tooltip>
	);
}

function GardenMenu({world, onClose}: {world: GardenWorld; onClose: () => void}) {
	const [hour, setHour] = useState(world.fixedHour);
	const [times, setTimes] = useState(world.alwaysShowTimes);
	const [muted, setMuted] = useState(world.audio.muted);
	const [confirming, setConfirming] = useState(false);
	useEffect(() => {
		if (!confirming) return;
		const timer = setTimeout(() => setConfirming(false), CONFIRM_MS);
		return () => clearTimeout(timer);
	}, [confirming]);
	const chooseHour = (next: number | null): void => {
		world.fixedHour = next;
		setHour(next);
	};
	const toggleTimes = (): void => {
		world.alwaysShowTimes = !times;
		setTimes(!times);
	};
	const toggleSound = (): void => {
		world.audio.wake();
		world.audio.muted = !muted;
		AppStorage.setItem(MUTED_KEY, muted ? 'false' : 'true');
		setMuted(!muted);
	};
	const startOver = (): void => {
		if (!confirming) {
			setConfirming(true);
			return;
		}
		CallGarden.startOver();
		onClose();
	};
	return (
		<div className={styles.menu} data-flx="mods.garden.garden-panel.garden-menu.menu">
			<p className={styles.menuTitle} data-flx="mods.garden.garden-panel.garden-menu.sky-title">
				Time of day, just for you
			</p>
			<div className={styles.menuRow} data-flx="mods.garden.garden-panel.garden-menu.sky">
				{SKY_NAMES.map((name, index) => (
					<button
						key={name}
						type="button"
						className={styles.menuButton}
						aria-pressed={hour === index + 0.2}
						onClick={() => chooseHour(index + 0.2)}
						data-flx="mods.garden.garden-panel.garden-menu.sky-button"
					>
						{name}
					</button>
				))}
			</div>
			<button
				type="button"
				className={styles.menuButton}
				aria-pressed={hour === null}
				onClick={() => chooseHour(null)}
				data-flx="mods.garden.garden-panel.garden-menu.sky-auto-button"
			>
				Let the days go by
			</button>
			<div className={styles.menuRow} data-flx="mods.garden.garden-panel.garden-menu.row">
				<button
					type="button"
					className={styles.menuButton}
					onClick={() => {
						world.audio.wake();
						CallGarden.makeRain();
					}}
					data-flx="mods.garden.garden-panel.garden-menu.rain-button"
				>
					Make it rain
				</button>
				<button
					type="button"
					className={styles.menuButton}
					aria-pressed={!muted}
					onClick={toggleSound}
					data-flx="mods.garden.garden-panel.garden-menu.sound-button"
				>
					{muted ? 'Sound off' : 'Sound on'}
				</button>
			</div>
			<button
				type="button"
				className={styles.menuButton}
				aria-pressed={times}
				onClick={toggleTimes}
				data-flx="mods.garden.garden-panel.garden-menu.times-button"
			>
				Show grow times (Alt)
			</button>
			<button
				type="button"
				className={styles.menuButton}
				onClick={startOver}
				data-flx="mods.garden.garden-panel.garden-menu.start-over-button"
			>
				{confirming ? 'Sure? This clears it for everyone' : 'Start the garden over'}
			</button>
		</div>
	);
}

const GardenStage = observer(function GardenStage() {
	const calm = usePrefersReducedMotion();
	const stageRef = useRef<HTMLDivElement>(null);
	const backRef = useRef<HTMLCanvasElement>(null);
	const frontRef = useRef<HTMLCanvasElement>(null);
	const [world, setWorld] = useState<GardenWorld | null>(null);
	const [tool, setTool] = useState<Tool>('hand');
	const [menuOpen, setMenuOpen] = useState(false);
	const [hint, showHint] = useNotice({text: FIRST_HINT, ms: FIRST_HINT_MS});
	const [news, showNews] = useNotice(null);
	const {shared} = CallGarden;
	useEffect(() => {
		const stage = stageRef.current;
		const backCanvas = backRef.current;
		const frontCanvas = frontRef.current;
		const back = backCanvas?.getContext('2d');
		const front = frontCanvas?.getContext('2d');
		if (!stage || !backCanvas || !frontCanvas || !back || !front) return;
		const created = new GardenWorld({
			getMembers: readMembers,
			showHint: (text) => showHint(text, HINT_MS),
			showNews: (text) => showNews(text, NEWS_MS),
			calm,
		});
		created.audio.muted = AppStorage.getItem(MUTED_KEY) === 'true';
		const painter = new GardenPainter(created, back, front, calm);
		let pixelRatio = 1;
		const resize = (): void => {
			pixelRatio = Math.min(2, window.devicePixelRatio || 1);
			created.resize(stage.clientWidth, stage.clientHeight);
			for (const canvas of [backCanvas, frontCanvas]) {
				canvas.width = Math.round(created.width * pixelRatio);
				canvas.height = Math.round(created.height * pixelRatio);
			}
		};
		resize();
		const observer = new ResizeObserver(resize);
		observer.observe(stage);
		// React listens for the wheel passively, which would let the page behind scroll along.
		const onWheel = (event: WheelEvent): void => {
			event.preventDefault();
			created.scroll(Math.abs(event.deltaX) > Math.abs(event.deltaY) ? event.deltaX : event.deltaY);
		};
		frontCanvas.addEventListener('wheel', onWheel, {passive: false});
		const stopListening = onGardenChat((userId, text) => created.say(userId, text));
		let last = performance.now();
		let frame = 0;
		const run = (at: number): void => {
			const seconds = Math.min(LONGEST_FRAME_SECONDS, (at - last) / 1000);
			last = at;
			if (seconds > 0 && created.width > 0) {
				created.update(seconds);
				painter.paint(pixelRatio);
			}
			frame = requestAnimationFrame(run);
		};
		frame = requestAnimationFrame(run);
		setWorld(created);
		frontCanvas.focus({preventScroll: true});
		return () => {
			cancelAnimationFrame(frame);
			observer.disconnect();
			frontCanvas.removeEventListener('wheel', onWheel);
			stopListening();
			created.dispose();
		};
	}, [calm, showHint, showNews]);
	const chooseTool = (info: ToolInfo): void => {
		world?.chooseTool(info.tool);
		setTool(info.tool);
		showHint(`${info.name}: ${info.hint}`, HINT_MS);
	};
	const pointAt = (event: React.PointerEvent<HTMLCanvasElement>): [number, number] => {
		const bounds = event.currentTarget.getBoundingClientRect();
		// The app can be zoomed, so what is on screen may be larger than the canvas thinks it is.
		const zoom = bounds.width / (event.currentTarget.clientWidth || 1) || 1;
		return [(event.clientX - bounds.left) / zoom, (event.clientY - bounds.top) / zoom];
	};
	const onKeyDown = (event: React.KeyboardEvent): void => {
		if (event.ctrlKey || event.metaKey) return;
		const chosen = TOOLS[Number(event.key) - 1];
		if (chosen) chooseTool(chosen);
		else if (!world?.keyDown(event.key)) return;
		event.preventDefault();
		event.stopPropagation();
	};
	return (
		<div ref={stageRef} className={styles.stage} data-flx="mods.garden.garden-panel.garden-stage.stage">
			<canvas ref={backRef} className={styles.canvas} data-flx="mods.garden.garden-panel.garden-stage.sky" />
			<canvas
				ref={frontRef}
				tabIndex={0}
				className={clsx(styles.canvas, styles.front, tool !== 'hand' && styles.aiming)}
				aria-label="The garden. Walk with the arrow keys and jump with Space."
				onPointerDown={(event) => {
					if (event.button !== 0) return;
					event.currentTarget.focus({preventScroll: true});
					event.currentTarget.setPointerCapture(event.pointerId);
					world?.pointerDown(...pointAt(event));
				}}
				onPointerMove={(event) => world?.pointerMove(...pointAt(event))}
				onPointerUp={() => world?.pointerUp()}
				onPointerCancel={() => world?.pointerUp()}
				onPointerLeave={() => world?.pointerLeave()}
				onKeyDown={onKeyDown}
				onKeyUp={(event) => world?.keyUp(event.key)}
				onBlur={() => world?.releaseKeys()}
				data-flx="mods.garden.garden-panel.garden-stage.garden"
			/>
			<div className={styles.corner} data-flx="mods.garden.garden-panel.garden-stage.corner">
				<button
					type="button"
					className={styles.menuButton}
					aria-expanded={menuOpen}
					onClick={() => setMenuOpen(!menuOpen)}
					data-flx="mods.garden.garden-panel.garden-stage.menu-button"
				>
					Options
				</button>
				{menuOpen && world ? (
					<GardenMenu
						world={world}
						onClose={() => setMenuOpen(false)}
						data-flx="mods.garden.garden-panel.garden-stage.menu"
					/>
				) : null}
			</div>
			<div role="status" className={styles.newsSlot} data-flx="mods.garden.garden-panel.garden-stage.news-slot">
				{news ? (
					<p className={styles.news} data-flx="mods.garden.garden-panel.garden-stage.news">
						{news}
					</p>
				) : null}
			</div>
			<div className={styles.bar} data-flx="mods.garden.garden-panel.garden-stage.bar">
				{shared ? null : (
					<p className={styles.hint} data-flx="mods.garden.garden-panel.garden-stage.private-note">
						This kind of call can't share a garden, so this one is just yours.
					</p>
				)}
				{hint ? (
					<p className={styles.hint} data-flx="mods.garden.garden-panel.garden-stage.hint">
						{hint}
					</p>
				) : null}
				<div
					role="toolbar"
					aria-label="Garden tools"
					className={styles.tools}
					data-flx="mods.garden.garden-panel.garden-stage.tools"
				>
					{TOOL_GROUPS.map((group, index) => (
						<Fragment key={group[0]?.tool}>
							{index > 0 ? (
								<span className={styles.divider} data-flx="mods.garden.garden-panel.garden-stage.divider" />
							) : null}
							{group.map((info) => (
								<ToolButton
									key={info.tool}
									info={info}
									active={info.tool === tool}
									onChoose={chooseTool}
									data-flx="mods.garden.garden-panel.garden-stage.tool-button"
								/>
							))}
						</Fragment>
					))}
				</div>
			</div>
		</div>
	);
});

export const GardenPanel = observer(function GardenPanel() {
	const channelId = CallGarden.garden?.channelId;
	if (!channelId) {
		return (
			<p className={styles.empty} data-flx="mods.garden.garden-panel.empty">
				The garden opens once you're in a call.
			</p>
		);
	}
	return <GardenStage key={channelId} data-flx="mods.garden.garden-panel.garden-stage" />;
});
