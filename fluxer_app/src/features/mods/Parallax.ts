// SPDX-License-Identifier: AGPL-3.0-or-later

/** Panels that drift slightly over the scene. They move with the pointer, the scene layers move against it. */
const PANEL_SELECTOR = [
	'[data-flx="app.guild-sidebar.guild-navbar"]',
	'[data-flx="channel.direct-message.dm-layout.dm-list-column--2"]',
	'[data-flx*="-layout.guild-main-content"]',
	'[data-flx="channel.direct-message.dm-layout.content-column--2"]',
].join(',');
const PANEL_TRAVEL_PX = 3;
const SMOOTHING_MS = 140;
const SETTLED = 0.002;

export const LAYER_TRAVEL_PX = {far: 14, middle: 30, near: 52} as const;

/** Moves `current` toward `target` by the same amount per second at any frame rate. */
export function ease(current: number, target: number, elapsedMs: number): number {
	const next = current + (target - current) * (1 - Math.exp(-elapsedMs / SMOOTHING_MS));
	return Math.abs(target - next) < SETTLED ? target : next;
}

/** Where the pointer sits in the window, from -1 to 1 on each axis. */
export function pointerOffset(position: number, size: number): number {
	return size > 0 ? Math.min(1, Math.max(-1, (position / size) * 2 - 1)) : 0;
}

export function startParallax(scene: HTMLElement): () => void {
	const layers = Array.from(scene.children, (element) => ({
		element: element as HTMLElement,
		travel: Number((element as HTMLElement).dataset.travel) || 0,
	}));
	let panels: Array<HTMLElement> = [];
	let frame = 0;
	let lastTime = 0;
	let x = 0;
	let y = 0;
	let targetX = 0;
	let targetY = 0;

	const releasePanels = () => {
		for (const panel of panels) {
			panel.style.removeProperty('translate');
			panel.style.removeProperty('will-change');
		}
		panels = [];
	};
	const findPanels = () => {
		const found = Array.from(document.querySelectorAll<HTMLElement>(PANEL_SELECTOR)).filter(
			(panel) => !panel.querySelector('[data-voice-call-root]'),
		);
		if (found.length === panels.length && found.every((panel, index) => panel === panels[index])) return;
		releasePanels();
		panels = found;
		for (const panel of panels) panel.style.setProperty('will-change', 'translate');
	};
	const step = (time: number) => {
		const elapsed = Math.min(50, time - lastTime);
		lastTime = time;
		x = ease(x, targetX, elapsed);
		y = ease(y, targetY, elapsed);
		for (const {element, travel} of layers) {
			element.style.translate = `${(-x * travel).toFixed(2)}px ${(-y * travel).toFixed(2)}px`;
		}
		const settled = x === targetX && y === targetY;
		// Whole pixels at rest keep the text in the panels sharp.
		const place = (offset: number) => (settled ? Math.round(offset * PANEL_TRAVEL_PX) : offset * PANEL_TRAVEL_PX);
		for (const panel of panels) panel.style.translate = `${place(x)}px ${place(y)}px`;
		frame = settled ? 0 : requestAnimationFrame(step);
	};
	const moveTo = (nextX: number, nextY: number) => {
		targetX = nextX;
		targetY = nextY;
		if (frame !== 0) return;
		findPanels();
		lastTime = performance.now();
		frame = requestAnimationFrame(step);
	};
	const onPointerMove = (event: PointerEvent) => {
		// Holding a button means dragging or selecting, which should not have things shifting underneath it.
		if (event.pointerType !== 'mouse' || event.buttons !== 0) return;
		moveTo(pointerOffset(event.clientX, window.innerWidth), pointerOffset(event.clientY, window.innerHeight));
	};
	const recenter = () => moveTo(0, 0);

	window.addEventListener('pointermove', onPointerMove, {passive: true});
	window.addEventListener('blur', recenter);
	document.documentElement.addEventListener('pointerleave', recenter);
	return () => {
		window.removeEventListener('pointermove', onPointerMove);
		window.removeEventListener('blur', recenter);
		document.documentElement.removeEventListener('pointerleave', recenter);
		cancelAnimationFrame(frame);
		releasePanels();
		for (const {element} of layers) element.style.removeProperty('translate');
	};
}
