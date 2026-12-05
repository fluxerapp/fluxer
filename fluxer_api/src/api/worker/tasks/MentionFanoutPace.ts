// SPDX-License-Identifier: AGPL-3.0-or-later

import {setTimeout as sleep} from 'node:timers/promises';

const MEMBERS_PER_SECOND = 2000;
const BURST_MEMBERS = 500;

let available = BURST_MEMBERS;
let refilledAt = performance.now();
let tail: Promise<void> = Promise.resolve();

async function take(members: number): Promise<void> {
	const now = performance.now();
	available = Math.min(BURST_MEMBERS, available + ((now - refilledAt) * MEMBERS_PER_SECOND) / 1000);
	refilledAt = now;
	available -= members;
	if (available < 0) await sleep((-available * 1000) / MEMBERS_PER_SECOND);
}

export function paceMentionFanout(members: number): Promise<void> {
	const turn = tail.then(() => take(members));
	tail = turn.catch(() => {});
	return turn;
}
