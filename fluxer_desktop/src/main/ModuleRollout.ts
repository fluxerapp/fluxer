// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomBytes} from 'node:crypto';
import fs from 'node:fs/promises';
import path from 'node:path';
import {writeFileAtomically} from '@electron/main/AtomicFile';
import type {DesktopModuleUpdateManifest} from '@electron/main/ModuleManifest';

const ROLLOUT_SEED_FILE_NAME = 'rollout-seed';
const ROLLOUT_SEED_FILE_MODE = 0o600;
const ROLLOUT_SEED_PATTERN = /^[0-9a-f]{64}$/u;
const ROLLOUT_SLOT_BYTES = 6;

async function readRolloutSeed(root: string): Promise<string> {
	const seedPath = path.join(root, ROLLOUT_SEED_FILE_NAME);
	const existing = await fs.readFile(seedPath, 'utf8').then(
		(contents) => contents.trim(),
		() => null,
	);
	if (existing != null && ROLLOUT_SEED_PATTERN.test(existing)) {
		return existing;
	}
	const seed = randomBytes(32).toString('hex');
	await writeFileAtomically(seedPath, seed, ROLLOUT_SEED_FILE_MODE).catch(() => undefined);
	return seed;
}

function rolloutSlot(seed: string, release: string): number {
	const digest = createHash('sha256').update(`${seed}:${release}`).digest();
	return digest.readUIntBE(0, ROLLOUT_SLOT_BYTES) / 2 ** (ROLLOUT_SLOT_BYTES * 8);
}

export class ModuleRolloutGate {
	private readonly root: string;
	private readonly now: () => number;
	private seed: Promise<string> | null = null;
	private readonly firstSeen = new Map<string, number>();

	public constructor(root: string, now: () => number) {
		this.root = root;
		this.now = now;
	}

	public async admits(manifest: DesktopModuleUpdateManifest): Promise<boolean> {
		const rollout = manifest.rollout;
		if (rollout == null || rollout.windowMs === 0) {
			return true;
		}
		const release = `${manifest.buildVersion.source}@${rollout.startMs}`;
		const now = this.now();
		const firstSeen = this.firstSeen.get(release) ?? now;
		this.firstSeen.set(release, firstSeen);
		this.seed ??= readRolloutSeed(this.root);
		const wait = rolloutSlot(await this.seed, release) * rollout.windowMs;
		return now >= rollout.startMs + wait || now - firstSeen >= wait;
	}
}
