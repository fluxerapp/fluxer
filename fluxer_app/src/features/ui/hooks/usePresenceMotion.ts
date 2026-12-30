// SPDX-License-Identifier: AGPL-3.0-or-later

import {usePrefersReducedMotion} from '@app/features/ui/hooks/usePrefersReducedMotion';
import {type RefObject, useEffect, useLayoutEffect, useRef, useState} from 'react';

export type PresenceCurve = readonly [number, number, number, number];

export interface PresenceTiming {
	readonly duration: number;
	readonly curve: PresenceCurve;
}

export interface PresenceTrack {
	readonly property: 'height' | 'opacity' | 'transform';
	readonly hidden: string;
	readonly shown: string;
	readonly enter: PresenceTiming;
	readonly leave: PresenceTiming;
	readonly settleMs?: number;
}

type Sample = readonly [position: number, velocity: number];

interface Flight {
	readonly animation: Animation;
	readonly duration: number;
	readonly scale: number;
	readonly target: number;
	readonly sample: (elapsed: number) => Sample;
}

const FRAME_MS = 1000 / 60;
const LEAVE_SETTLE_MS = 34;
const TURN_MIN_MS = 160;
const TURN_MAX_FACTOR = 1.3;
const TURN_BRAKE = 0.25;
const TURN_STEP_MS = 8;
const TURN_FIT_ATTEMPTS = 16;
const TURN_FIT_SHRINK = 0.85;
const TURN_FLOOR_MS = 100;
const BEZIER_NEWTON_STEPS = 8;
const BEZIER_BISECT_STEPS = 32;
const REDUCED_FADE_MS = 120;
const RETARGET_THRESHOLD_PX = 0.5;

function cubicBezier([x1, y1, x2, y2]: PresenceCurve): (x: number) => Sample {
	const cx = 3 * x1;
	const bx = 3 * (x2 - x1) - cx;
	const ax = 1 - cx - bx;
	const cy = 3 * y1;
	const by = 3 * (y2 - y1) - cy;
	const ay = 1 - cy - by;
	const xAt = (u: number) => ((ax * u + bx) * u + cx) * u;
	const yAt = (u: number) => ((ay * u + by) * u + cy) * u;
	const dxAt = (u: number) => (3 * ax * u + 2 * bx) * u + cx;
	const dyAt = (u: number) => (3 * ay * u + 2 * by) * u + cy;
	const slope = (u: number) => {
		const dx = dxAt(u);
		return Math.abs(dx) < 1e-6 ? 0 : dyAt(u) / dx;
	};
	return (x) => {
		if (x <= 0) return [0, slope(0)];
		if (x >= 1) return [1, slope(1)];
		let u = x;
		for (let step = 0; step < BEZIER_NEWTON_STEPS; step++) {
			const error = xAt(u) - x;
			const dx = dxAt(u);
			if (Math.abs(error) < 1e-7 || Math.abs(dx) < 1e-6) break;
			u -= error / dx;
		}
		if (!(u >= 0 && u <= 1) || Math.abs(xAt(u) - x) > 1e-5) {
			let low = 0;
			let high = 1;
			for (let step = 0; step < BEZIER_BISECT_STEPS; step++) {
				u = (low + high) / 2;
				if (xAt(u) < x) low = u;
				else high = u;
			}
		}
		return [yAt(u), slope(u)];
	};
}

function freshSample(shown: boolean, timing: PresenceTiming): (elapsed: number) => Sample {
	const curve = cubicBezier(timing.curve);
	return (elapsed) => {
		const [progress, slope] = curve(Math.min(1, Math.max(0, elapsed / timing.duration)));
		const velocity = elapsed >= timing.duration ? 0 : slope / timing.duration;
		return shown ? [progress, velocity] : [1 - progress, -velocity];
	};
}

function turnSample(from: number, velocity: number, to: number, duration: number): (elapsed: number) => Sample {
	const distance = to - from;
	const a = (3 * distance - 2 * velocity * duration) / (duration * duration);
	const b = (velocity * duration - 2 * distance) / (duration * duration * duration);
	return (elapsed) => {
		const t = Math.min(duration, Math.max(0, elapsed));
		const position = from + velocity * t + a * t * t + b * t * t * t;
		return [Math.min(1, Math.max(0, position)), velocity + 2 * a * t + 3 * b * t * t];
	};
}

function staysInside(from: number, velocity: number, to: number, duration: number): boolean {
	const distance = to - from;
	const a = (3 * distance - 2 * velocity * duration) / (duration * duration);
	const b = (velocity * duration - 2 * distance) / (duration * duration * duration);
	const steps = Math.ceil(duration / TURN_STEP_MS);
	for (let step = 0; step <= steps; step++) {
		const t = (duration * step) / steps;
		const position = from + velocity * t + a * t * t + b * t * t * t;
		if (position < -1e-3 || position > 1 + 1e-3) return false;
	}
	return true;
}

function turnDuration(from: number, velocity: number, to: number, fullMs: number, settleMs: number): number {
	const direction = Math.sign(to - from);
	const opposing = Math.max(0, -velocity * direction);
	let duration = Math.max(
		settleMs,
		Math.min(
			fullMs * TURN_MAX_FACTOR,
			Math.max(TURN_MIN_MS, fullMs * Math.abs(to - from) + TURN_BRAKE * opposing * fullMs * fullMs),
		),
	);
	for (let attempt = 0; attempt < TURN_FIT_ATTEMPTS && !staysInside(from, velocity, to, duration); attempt++) {
		duration = Math.max(TURN_FLOOR_MS, duration * TURN_FIT_SHRINK);
	}
	return duration;
}

function linearEasing(sample: (elapsed: number) => Sample, duration: number): string {
	const steps = Math.max(2, Math.ceil(duration / TURN_STEP_MS));
	const points: Array<string> = [];
	for (let step = 0; step <= steps; step++) points.push(sample((duration * step) / steps)[0].toFixed(4));
	return `linear(${points.join(', ')})`;
}

function bezierEasing(curve: PresenceCurve): string {
	return `cubic-bezier(${curve.join(', ')})`;
}

function isMidFlight(flight: Flight, element: HTMLElement): boolean {
	const effect = flight.animation.effect;
	if (!(effect instanceof KeyframeEffect) || effect.target !== element) return false;
	if (flight.animation.playState === 'idle') return false;
	return Number(flight.animation.currentTime ?? Number.POSITIVE_INFINITY) < flight.duration;
}

function measureLength(element: HTMLElement, value: string): number {
	const probe = document.createElement('div');
	probe.style.position = 'absolute';
	probe.style.visibility = 'hidden';
	probe.style.height = value;
	element.append(probe);
	const length = Number.parseFloat(getComputedStyle(probe).height);
	probe.remove();
	return Number.isFinite(length) ? length : 0;
}

function shownTarget(element: HTMLElement, track: PresenceTrack): number {
	return track.property === 'height' ? measureLength(element, track.shown) : 1;
}

function keyframes(track: PresenceTrack, scale: number): Array<Keyframe> {
	const shown = track.property === 'height' ? `${scale}px` : track.shown;
	return [{[track.property]: track.hidden}, {[track.property]: shown}];
}

function launch(element: HTMLElement, track: PresenceTrack, shown: boolean, previous: Flight | undefined): Flight {
	const timing = shown ? track.enter : track.leave;
	if (previous === undefined) {
		let scale = shownTarget(element, track);
		if (!shown && track.property === 'height') scale = element.getBoundingClientRect().height || scale;
		const frames = keyframes(track, scale);
		const animation = element.animate(shown ? frames : [...frames].reverse(), {
			duration: timing.duration,
			easing: bezierEasing(timing.curve),
		});
		return {animation, duration: timing.duration, scale, target: shown ? scale : 0, sample: freshSample(shown, timing)};
	}
	const [position, velocity] = previous.sample(Number(previous.animation.currentTime ?? 0) + FRAME_MS);
	const fromValue = position * previous.scale;
	const target = shown ? shownTarget(element, track) : 0;
	const scale = Math.max(fromValue, target) || 1;
	const from = fromValue / scale;
	const to = target / scale;
	const rate = (velocity * previous.scale) / scale;
	const duration = turnDuration(from, rate, to, timing.duration, track.settleMs ?? 0);
	const sample = turnSample(from, rate, to, duration);
	const animation = element.animate(keyframes(track, scale), {duration, easing: linearEasing(sample, duration)});
	return {animation, duration, scale, target, sample};
}

function launchReduced(element: HTMLElement, track: PresenceTrack, shown: boolean, turning: boolean): Flight | null {
	const sample = (): Sample => [shown ? 1 : 0, 0];
	const target = shown ? 1 : 0;
	if (track.property === 'opacity') {
		let from = shown ? track.hidden : track.shown;
		if (turning) from = getComputedStyle(element).opacity;
		const animation = element.animate([{opacity: from}, {opacity: shown ? track.shown : track.hidden}], {
			duration: REDUCED_FADE_MS,
			easing: 'linear',
		});
		return {animation, duration: REDUCED_FADE_MS, scale: 1, target, sample};
	}
	if (shown) return null;
	const animation = element.animate([{[track.property]: track.shown}, {[track.property]: track.shown}], {
		duration: REDUCED_FADE_MS,
	});
	return {animation, duration: REDUCED_FADE_MS, scale: 1, target, sample};
}

export function usePresenceMotion(
	ref: RefObject<HTMLElement | null>,
	shown: boolean,
	tracks: ReadonlyArray<PresenceTrack>,
	targetKey: unknown = null,
): boolean {
	const reducedMotion = usePrefersReducedMotion();
	const [present, setPresent] = useState(shown);
	const [leftAt, setLeftAt] = useState<number | null>(null);
	if (shown && !present) setPresent(true);
	if (shown && leftAt !== null) setLeftAt(null);
	const flightsRef = useRef(new Map<PresenceTrack['property'], Flight>());
	const lastShownRef = useRef(false);
	const lastTargetKeyRef = useRef(targetKey);
	const leaveMsRef = useRef(0);
	useLayoutEffect(() => {
		const element = ref.current;
		const flights = flightsRef.current;
		const targetMoved = lastTargetKeyRef.current !== targetKey;
		lastTargetKeyRef.current = targetKey;
		if (lastShownRef.current === shown) {
			if (!targetMoved || !shown || reducedMotion || element === null) return;
			for (const track of tracks) {
				const previous = flights.get(track.property);
				if (track.property !== 'height' || previous === undefined || !isMidFlight(previous, element)) continue;
				if (Math.abs(shownTarget(element, track) - previous.target) < RETARGET_THRESHOLD_PX) continue;
				const flight = launch(element, track, true, previous);
				previous.animation.cancel();
				flights.set(track.property, flight);
			}
			return;
		}
		lastShownRef.current = shown;
		const next = new Map<PresenceTrack['property'], Flight>();
		flightsRef.current = next;
		let longest = 0;
		for (const track of tracks) {
			const previous = flights.get(track.property);
			const turning = element !== null && previous !== undefined && isMidFlight(previous, element);
			if (element === null) {
				previous?.animation.cancel();
				continue;
			}
			if (reducedMotion) {
				const reduced = launchReduced(element, track, shown, turning);
				previous?.animation.cancel();
				if (reduced === null) continue;
				next.set(track.property, reduced);
				longest = Math.max(longest, reduced.duration);
				continue;
			}
			const flight = launch(element, track, shown, turning ? previous : undefined);
			previous?.animation.cancel();
			next.set(track.property, flight);
			longest = Math.max(longest, flight.duration);
		}
		if (shown) return;
		leaveMsRef.current = longest;
		if (longest === 0) setPresent(false);
		else setLeftAt(performance.now());
	}, [ref, shown, tracks, reducedMotion, targetKey]);
	useEffect(() => {
		if (leftAt === null) return;
		const timer = window.setTimeout(() => {
			setLeftAt(null);
			setPresent(false);
		}, leaveMsRef.current + LEAVE_SETTLE_MS);
		return () => window.clearTimeout(timer);
	}, [leftAt]);
	return shown || present;
}
