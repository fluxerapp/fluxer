// SPDX-License-Identifier: AGPL-3.0-or-later

import {execFileSync} from 'node:child_process';
import * as fs from 'node:fs';
import * as path from 'node:path';
import {parseArgs} from 'node:util';

const REMOTE = 'origin';
const MAIN_BRANCH = 'main';
const MAIN_REF = `${REMOTE}/${MAIN_BRANCH}`;
const HISTORY_DAYS_BEFORE_BASE = 45;
const CATALOG_PATH = /\/(locales\/[^/]+\/messages\.po|weblate\/locales\/[^/]+\.json)$/;
const ZERO_OID = /^0+$/;

interface Entry {
	value: string;
	empty: boolean;
}

interface CatalogFormat<E extends Entry> {
	parse(text: string): Map<string, E>;
	adopt(text: string, donors: Map<string, E>): string;
}

interface PoEntry extends Entry {
	translatorLines: Array<string>;
	flagLines: Array<string>;
	msgstrLines: Array<string>;
}

interface PoBlock {
	lines: Array<string>;
	key: string;
	entry: PoEntry;
	commentLines: Array<string>;
	idLines: Array<string>;
}

interface JsonEntry extends Entry {
	keyPath: Array<string>;
}

interface Decision {
	key: string;
	reportable: boolean;
}

function git(args: Array<string>, options: {input?: string; env?: NodeJS.ProcessEnv} = {}): string {
	return execFileSync('git', args, {
		encoding: 'utf8',
		maxBuffer: 1 << 30,
		input: options.input,
		env: options.env ?? process.env,
		stdio: ['pipe', 'pipe', 'pipe'],
	});
}

function readBlob(spec: string): string | null {
	try {
		return git(['cat-file', 'blob', spec]);
	} catch {
		return null;
	}
}

function parsePoBlock(text: string): PoBlock {
	const lines = text.split('\n');
	const translatorLines: Array<string> = [];
	const flagLines: Array<string> = [];
	const commentLines: Array<string> = [];
	const idLines: Array<string> = [];
	const msgstrLines: Array<string> = [];
	const ids: Record<string, string> = {};
	const msgstrs: Array<[string, string]> = [];
	let current: {target: 'id' | 'str'; name: string} | null = null;
	let obsolete = false;
	for (const line of lines) {
		const body = line.startsWith('#~ ') ? line.slice(3) : line;
		if (body === line && line.startsWith('#')) {
			if (line.startsWith('#,')) flagLines.push(line);
			else if (line === '#' || line.startsWith('# ')) translatorLines.push(line);
			else commentLines.push(line);
			continue;
		}
		obsolete ||= body !== line;
		const keyword = /^(msgctxt|msgid|msgid_plural|msgstr(?:\[\d+\])?) "(.*)"$/.exec(body);
		const continuation = /^"(.*)"$/.exec(body);
		if (keyword) {
			current = {target: keyword[1].startsWith('msgstr') ? 'str' : 'id', name: keyword[1]};
			if (current.target === 'id') ids[current.name] = keyword[2];
			else msgstrs.push([current.name, keyword[2]]);
		} else if (continuation && current) {
			if (current.target === 'id') ids[current.name] += continuation[1];
			else msgstrs[msgstrs.length - 1][1] += continuation[1];
		} else {
			throw new Error(`unexpected PO line: ${line}`);
		}
		(current.target === 'id' ? idLines : msgstrLines).push(line);
	}
	if (ids.msgid === undefined) {
		throw new Error(`PO entry without msgid: ${lines[0]}`);
	}
	const flags = flagLines
		.flatMap((line) =>
			line
				.slice(2)
				.split(',')
				.map((flag) => flag.trim()),
		)
		.sort();
	return {
		lines,
		key: JSON.stringify([obsolete, ids.msgctxt ?? null, ids.msgid, ids.msgid_plural ?? null]),
		commentLines,
		idLines,
		entry: {
			value: JSON.stringify([translatorLines, flags, msgstrs]),
			empty: msgstrs.every(([, raw]) => raw === ''),
			translatorLines,
			flagLines,
			msgstrLines: renderMsgstrLines(msgstrLines, msgstrs, obsolete),
		},
	};
}

function renderMsgstrLines(lines: Array<string>, msgstrs: Array<[string, string]>, obsolete: boolean): Array<string> {
	if (lines.length === msgstrs.length || msgstrs.some(([, raw]) => raw.includes('\\n'))) {
		return lines;
	}
	const prefix = obsolete ? '#~ ' : '';
	return msgstrs.map(([name, raw]) => `${prefix}${name} "${raw}"`);
}

function parsePoBlocks(text: string): Array<PoBlock> {
	if (!text.endsWith('\n') || text.includes('\n\n\n')) {
		throw new Error('PO file is not in the lingui layout');
	}
	const blocks = text.slice(0, -1).split('\n\n').map(parsePoBlock);
	if (`${blocks.map((block) => block.lines.join('\n')).join('\n\n')}\n` !== text) {
		throw new Error('PO file does not round trip');
	}
	return blocks;
}

const poFormat: CatalogFormat<PoEntry> = {
	parse(text) {
		const entries = new Map<string, PoEntry>();
		for (const block of parsePoBlocks(text)) {
			if (entries.has(block.key)) {
				throw new Error(`duplicate PO entry ${block.key}`);
			}
			entries.set(block.key, block.entry);
		}
		return entries;
	},
	adopt(text, donors) {
		const blocks = parsePoBlocks(text).map((block) => {
			const donor = donors.get(block.key);
			if (!donor) return block.lines.join('\n');
			return [
				...donor.translatorLines,
				...block.commentLines,
				...donor.flagLines,
				...block.idLines,
				...donor.msgstrLines,
			].join('\n');
		});
		return `${blocks.join('\n\n')}\n`;
	},
};

function serializeJson(value: unknown): string {
	return `${JSON.stringify(value, null, '\t')}\n`;
}

function parseJsonCatalog(text: string): Record<string, unknown> {
	const catalog = JSON.parse(text) as Record<string, unknown>;
	if (serializeJson(catalog) !== text) {
		throw new Error('JSON catalog does not round trip');
	}
	return catalog;
}

const jsonFormat: CatalogFormat<JsonEntry> = {
	parse(text) {
		const entries = new Map<string, JsonEntry>();
		const visit = (node: unknown, keyPath: Array<string>) => {
			if (typeof node === 'string') {
				entries.set(JSON.stringify(keyPath), {value: node, empty: node === '', keyPath});
			} else if (node !== null && typeof node === 'object') {
				for (const [key, child] of Object.entries(node)) visit(child, [...keyPath, key]);
			}
		};
		visit(parseJsonCatalog(text), []);
		return entries;
	},
	adopt(text, donors) {
		const catalog = parseJsonCatalog(text);
		for (const donor of donors.values()) {
			let node = catalog;
			for (const key of donor.keyPath.slice(0, -1)) node = node[key] as Record<string, unknown>;
			node[donor.keyPath[donor.keyPath.length - 1]] = donor.value;
		}
		return serializeJson(catalog);
	},
};

function historyBlobs(file: string, sinceEpoch: number): Array<string> {
	const raw = git([
		'log',
		'--first-parent',
		'--reverse',
		'--no-renames',
		'--format=',
		'--raw',
		'--no-abbrev',
		`--since=@${sinceEpoch}`,
		MAIN_REF,
		'--',
		file,
	]);
	const blobs: Array<string> = [];
	for (const line of raw.split('\n')) {
		if (!line.startsWith(':')) continue;
		const [, , before, after] = line.split(/\s+/);
		if (blobs.length === 0 && !ZERO_OID.test(before)) blobs.push(before);
		if (!ZERO_OID.test(after)) blobs.push(after);
	}
	return blobs;
}

function prefetchBlobs(blobs: Array<string>): void {
	const status = git(['cat-file', '--batch-check'], {
		input: `${blobs.join('\n')}\n`,
		env: {...process.env, GIT_NO_LAZY_FETCH: '1'},
	});
	const missing = status
		.split('\n')
		.filter((line) => line.endsWith(' missing'))
		.map((line) => line.split(' ')[0]);
	if (missing.length === 0) return;
	git(
		[
			'-c',
			'fetch.negotiationAlgorithm=noop',
			'fetch',
			'--quiet',
			'--no-tags',
			'--no-write-fetch-head',
			'--recurse-submodules=no',
			'--filter=blob:none',
			'--stdin',
			REMOTE,
		],
		{input: `${missing.join('\n')}\n`},
	);
}

function parseOrSkip<E extends Entry>(format: CatalogFormat<E>, text: string): Map<string, E> {
	try {
		return format.parse(text);
	} catch {
		return new Map();
	}
}

function staleKeys<E extends Entry>(
	format: CatalogFormat<E>,
	file: string,
	ours: Map<string, E>,
	main: Map<string, E>,
	base: Map<string, E>,
	sinceEpoch: number,
): Array<Decision> {
	const decisions: Array<Decision> = [];
	const pending = new Map<string, {ours: string; main: string}>();
	for (const [key, ourEntry] of ours) {
		const mainEntry = main.get(key);
		if (!mainEntry || mainEntry.value === ourEntry.value || mainEntry.empty) continue;
		const baseValue = base.get(key)?.value;
		if (ourEntry.empty || baseValue === undefined || baseValue === ourEntry.value) {
			decisions.push({key, reportable: baseValue !== ourEntry.value});
		} else {
			pending.set(key, {ours: ourEntry.value, main: mainEntry.value});
		}
	}
	if (pending.size === 0) return decisions;
	const blobs = historyBlobs(file, sinceEpoch);
	prefetchBlobs(blobs);
	for (const blob of blobs) {
		const version = parseOrSkip(format, git(['cat-file', 'blob', blob]));
		for (const [key, values] of pending) {
			const seen = version.get(key)?.value;
			if (seen === values.ours) {
				decisions.push({key, reportable: true});
				pending.delete(key);
			} else if (seen === values.main) {
				pending.delete(key);
			}
		}
		if (pending.size === 0) break;
	}
	return decisions;
}

function reconcile<E extends Entry>(
	format: CatalogFormat<E>,
	file: string,
	mergeBase: string,
	sinceEpoch: number,
	check: boolean,
): Array<string> {
	const mainText = readBlob(`${MAIN_REF}:${file}`);
	if (mainText === null || !fs.existsSync(file)) return [];
	const oursText = fs.readFileSync(file, 'utf8');
	if (oursText === mainText) return [];
	const ours = format.parse(oursText);
	const main = format.parse(mainText);
	const baseText = readBlob(`${mergeBase}:${file}`);
	const base = baseText === null ? new Map<string, E>() : format.parse(baseText);
	const decisions = staleKeys(format, file, ours, main, base, sinceEpoch);
	if (check) {
		return decisions.filter((decision) => decision.reportable).map((decision) => decision.key);
	}
	if (decisions.length > 0) {
		const donors = new Map(decisions.map(({key}) => [key, main.get(key) as E]));
		fs.writeFileSync(file, format.adopt(oursText, donors), 'utf8');
	}
	return decisions.map((decision) => decision.key);
}

function main(): void {
	const {values} = parseArgs({
		args: process.argv.slice(2),
		options: {check: {type: 'boolean', default: false}},
		strict: true,
		allowPositionals: false,
	});
	process.chdir(git(['rev-parse', '--show-toplevel']).trim());
	try {
		git(['fetch', '--quiet', '--no-prune', REMOTE, `${MAIN_BRANCH}:refs/remotes/${MAIN_REF}`]);
	} catch {
		console.warn(`could not fetch ${MAIN_REF}, using the local copy`);
	}
	const mergeBase = git(['merge-base', 'HEAD', MAIN_REF]).trim();
	const baseEpoch = Number(git(['show', '-s', '--format=%ct', mergeBase]).trim());
	const sinceEpoch = baseEpoch - HISTORY_DAYS_BEFORE_BASE * 86400;
	const files = git(['ls-tree', '-r', '--name-only', MAIN_REF])
		.split('\n')
		.filter((file) => CATALOG_PATH.test(file));
	let total = 0;
	for (const file of files) {
		const keys =
			path.extname(file) === '.po'
				? reconcile(poFormat, file, mergeBase, sinceEpoch, values.check)
				: reconcile(jsonFormat, file, mergeBase, sinceEpoch, values.check);
		total += keys.length;
		for (const key of keys) {
			console.log(`${file}: ${values.check ? 'reverts' : 'kept'} ${MAIN_REF} translation for ${key}`);
		}
	}
	if (values.check && total > 0) {
		console.error(
			`${total} translations on ${MAIN_REF} would be reverted. Run pnpm --filter @fluxer/i18n keep-main-translations and commit the result.`,
		);
		process.exit(1);
	}
	console.log(`${values.check ? 'checked' : 'kept'} translations from ${MAIN_REF} (${total} entries)`);
}

main();
