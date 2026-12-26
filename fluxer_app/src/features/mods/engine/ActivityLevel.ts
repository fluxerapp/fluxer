// SPDX-License-Identifier: AGPL-3.0-or-later

const BUMP = 0.14;
const HALF_LIFE_MS = 3500;

let level = 0;
let updatedAt = 0;

function decayed(now: number): number {
	return level * 0.5 ** ((now - updatedAt) / HALF_LIFE_MS);
}

/** Raises how busy the app feels. Typing and selecting call this, and reactive music reads it. */
export function bumpActivity(): void {
	const now = performance.now();
	level = Math.min(1, decayed(now) + BUMP);
	updatedAt = now;
}

export function getActivityLevel(): number {
	return decayed(performance.now());
}
