// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {isSafeBuildPath, parseModBuildManifest, planPackRanges} from '@electron/main/ModBuildManifest';
import {type InstalledModBuild, ModBuildStore} from '@electron/main/ModBuildStore';
import {compareModBuildVersions, parseModBuildsRepo} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {afterEach, beforeEach, describe, expect, it} from 'vitest';

const SHA = 'a'.repeat(64);
const file = (name: string, offset = 0, length = 10) => ({
	path: name,
	size: 10,
	sha256: SHA,
	offset,
	length,
	encoding: 'raw' as const,
});
const manifest = (files: Array<unknown>) => ({format: 1, version: '2026.1226.900', shellLevel: 1, files});

describe('build file lists', () => {
	it.each([
		'../evil.js',
		'/etc/passwd',
		'a/../../b.js',
		'C:/x.js',
		'a\\b.js',
		'assets//x.js',
		'.hidden',
		'con.js',
		'x.',
		'a/nul',
		'a:b',
	])('refuses %s', (name) => {
		expect(isSafeBuildPath(name)).toBe(false);
		expect(() => parseModBuildManifest(manifest([file('index.html'), file(name)]))).toThrow();
	});

	it('accepts normal names and refuses broken lists', () => {
		expect(isSafeBuildPath('assets/fluxer_x/00a8c5a88b98a0eb.woff2')).toBe(true);
		expect(parseModBuildManifest(manifest([file('index.html')])).files).toHaveLength(1);
		expect(() => parseModBuildManifest(manifest([file('a.js')]))).toThrow();
		expect(() => parseModBuildManifest(manifest([file('index.html'), file('INDEX.html')]))).toThrow();
		expect(() => parseModBuildManifest(manifest([{...file('index.html'), size: -1}]))).toThrow();
	});

	it('joins neighbors and splits at large gaps', () => {
		const ranges = planPackRanges([file('c', 1000), file('a', 0), file('b', 15)], 10, 100);
		expect(ranges.map(({start, end, files}) => [start, end, files.length])).toEqual([
			[0, 25, 2],
			[1000, 1010, 1],
		]);
	});
});

describe('repository names and versions', () => {
	it('reads links and refuses anything else', () => {
		expect(parseModBuildsRepo('https://github.com/Some-One/fluxer/releases?x=1')).toBe('Some-One/fluxer');
		expect(parseModBuildsRepo(' a/b.git ')).toBe('a/b');
		for (const bad of ['fluxer', 'a/..', 'https://evil.test/a/b', 'a b/c', '']) {
			expect(parseModBuildsRepo(bad)).toBeNull();
		}
	});

	it('orders versions by number', () => {
		expect(compareModBuildVersions('2026.1226.1005', '2026.1226.905')).toBeGreaterThan(0);
		expect(compareModBuildVersions('2027.103.5', '2026.1231.2359')).toBeGreaterThan(0);
	});
});

describe('switching and going back', () => {
	let root: string;
	const open = (version = '1.0.0') => new ModBuildStore(root, version);
	const install = async (store: ModBuildStore, id: string): Promise<InstalledModBuild> => {
		const build = {id, repo: 'a/b', version: '1.0.0', title: id, builtInVersion: '1.0.0', files: {'index.html': SHA}};
		const staging = store.createStaging();
		fs.writeFileSync(store.stagedFilePath(staging, 'index.html'), 'x');
		await store.commitStaging(staging, build);
		return build;
	};

	beforeEach(() => {
		root = fs.mkdtempSync(path.join(os.tmpdir(), 'mod-builds-'));
	});
	afterEach(() => fs.rmSync(root, {recursive: true, force: true}));

	it('starts the built-in version until a build is chosen, then keeps a confirmed one', async () => {
		const store = open();
		expect(store.selectForLaunch()).toBeNull();
		await install(store, 'one');
		store.setActive('one');
		expect(open().selectForLaunch()?.id).toBe('one');
		const confirmed = open();
		confirmed.confirm();
		for (let i = 0; i < 5; i++) expect(open().selectForLaunch()?.id).toBe('one');
	});

	it('goes back to the last working build after two launches without a working screen', async () => {
		const store = open();
		await install(store, 'good');
		await install(store, 'bad');
		store.setActive('good');
		store.confirm();
		store.setActive('bad');
		expect(open().selectForLaunch()?.id).toBe('bad');
		expect(open().selectForLaunch()?.id).toBe('bad');
		const reverted = open();
		expect(reverted.selectForLaunch()?.id).toBe('good');
		expect(reverted.failed?.id).toBe('bad');
	});

	it('uses the built-in version when files are gone or a new full download was installed', async () => {
		const store = open();
		const build = await install(store, 'one');
		store.setActive('one');
		store.confirm();
		expect(open('2.0.0').selectForLaunch()).toBeNull();
		await install(store, 'two');
		const again = open();
		again.setActive('two');
		fs.rmSync(again.filePath({...build, id: 'two'}, 'index.html'));
		expect(open().selectForLaunch()).toBeNull();
	});

	it('survives a damaged state file', () => {
		fs.writeFileSync(path.join(root, 'state.json'), '{"activeId":');
		expect(open().selectForLaunch()).toBeNull();
	});
});
