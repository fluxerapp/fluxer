// SPDX-License-Identifier: AGPL-3.0-or-later

// Turns a built interface into the two files the Builds page downloads: one file with everything in it, and a list of
// where each piece sits. The app reads the list, then fetches only the pieces it doesn't have yet.
// Usage: node pack-mod-build.mjs <interface folder> <output folder>

import {createHash} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {promisify} from 'node:util';
import {brotliCompress, constants} from 'node:zlib';

const SKIPPED = [/\.map$/u, /^module-map\.json$/u];
const ALREADY_COMPRESSED = /\.(?:woff2|png|jpe?g|webp|avif|mp3|ogg|gz|br|zst)$/u;
const PARALLEL = 4;
const compress = promisify(brotliCompress);
const contract = fs.readFileSync(
	path.join(
		path.dirname(fileURLToPath(import.meta.url)),
		'../../fluxer_common/js/fluxer-desktop-ipc/src/ModBuildsContract.ts',
	),
	'utf8',
);

function readConstant(name) {
	const match = new RegExp(`export const ${name} = '?([^';]+)'?;`, 'u').exec(contract);
	if (!match) throw new Error(`ModBuildsContract.ts has no ${name}`);
	return match[1];
}

const [source, output] = process.argv.slice(2);
if (!source || !output) throw new Error('Usage: node pack-mod-build.mjs <interface folder> <output folder>');
const names = fs
	.readdirSync(source, {recursive: true, withFileTypes: true})
	.filter((entry) => entry.isFile())
	.map((entry) => path.relative(source, path.join(entry.parentPath, entry.name)).split(path.sep).join('/'))
	.filter((name) => !SKIPPED.some((pattern) => pattern.test(name)));
// Files with the same extension sit together, so an update that touches scripts is a few neighboring reads.
names.sort((a, b) => path.extname(a).localeCompare(path.extname(b)) || (a < b ? -1 : 1));

async function packFile(name) {
	const bytes = await fs.promises.readFile(path.join(source, name));
	const file = {path: name, size: bytes.length, sha256: createHash('sha256').update(bytes).digest('hex')};
	if (!ALREADY_COMPRESSED.test(name) && bytes.length > 0) {
		const packed = await compress(bytes, {
			params: {[constants.BROTLI_PARAM_QUALITY]: 8, [constants.BROTLI_PARAM_SIZE_HINT]: bytes.length},
		});
		if (packed.length < bytes.length) return {file: {...file, encoding: 'br'}, packed};
	}
	return {file: {...file, encoding: 'raw'}, packed: bytes};
}

fs.mkdirSync(output, {recursive: true});
const pack = fs.openSync(path.join(output, readConstant('MOD_BUILD_PACK_ASSET')), 'w');
const files = [];
let offset = 0;
for (let i = 0; i < names.length; i += PARALLEL) {
	for (const {file, packed} of await Promise.all(names.slice(i, i + PARALLEL).map(packFile))) {
		fs.writeSync(pack, packed);
		files.push({...file, offset, length: packed.length});
		offset += packed.length;
	}
}
fs.closeSync(pack);
const {version} = JSON.parse(fs.readFileSync(path.join(source, 'version.json'), 'utf8'));
const manifest = {
	format: Number(readConstant('MOD_BUILD_MANIFEST_FORMAT')),
	version,
	shellLevel: Number(readConstant('MOD_BUILDS_SHELL_LEVEL')),
	files,
};
fs.writeFileSync(path.join(output, readConstant('MOD_BUILD_MANIFEST_ASSET')), JSON.stringify(manifest));
console.log(`Packed ${files.length} files of version ${version} into ${(offset / 1024 / 1024).toFixed(1)} MB`);
