// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {readFileSync, writeFileSync} from 'node:fs';
import {join} from 'node:path';
import {parseArgs} from 'node:util';

const SOURCES = {
	emojiTest: {
		url: 'https://www.unicode.org/Public/17.0.0/emoji/emoji-test.txt',
		sha256: '1d8a944f88d7952f7ef7c5167fef3c67995bcae24543949710231b03a201acda',
	},
	annotations: {
		url: 'https://raw.githubusercontent.com/unicode-org/cldr/release-48/common/annotations/en.xml',
		sha256: '8511aadd046fdba2f0ffe590266ced8bbf48175ad139b2675d85d7141057b235',
	},
	annotationsDerived: {
		url: 'https://raw.githubusercontent.com/unicode-org/cldr/release-48/common/annotationsDerived/en.xml',
		sha256: 'd76bd041c8c9e7b00b716aff8b7d9dbf509877010e191d5efd068be2553e066e',
	},
} as const;

type SourceKey = keyof typeof SOURCES;

const CATEGORY_BY_GROUP: Record<string, string | null> = {
	'Smileys & Emotion': 'people',
	'People & Body': 'people',
	Component: null,
	'Animals & Nature': 'nature',
	'Food & Drink': 'food',
	Activities: 'activity',
	'Travel & Places': 'travel',
	Objects: 'objects',
	Symbols: 'symbols',
	Flags: 'flags',
};

const CATEGORY_ORDER = ['people', 'nature', 'food', 'activity', 'travel', 'objects', 'symbols', 'flags'];

const SKIN_TONE_RE = /[\u{1F3FB}-\u{1F3FF}]/gu;
const HAS_SKIN_TONE_RE = /[\u{1F3FB}-\u{1F3FF}]/u;
const VARIATION_SELECTOR_RE = /\u{FE0F}/gu;
const GROUP_LINE_RE = /^# group: (.+)$/;
const EMOJI_LINE_RE = /^([0-9A-F ]+?)\s*;\s*fully-qualified\s*#\s*\S+\s+E\d+\.\d+\s+(.+)$/;
const KEYWORD_ANNOTATION_RE = /<annotation cp="([^"]+)">([^<]*)<\/annotation>/g;
const SHORT_NAME_ANNOTATION_RE = /<annotation cp="([^"]+)" type="tts">([^<]*)<\/annotation>/g;

interface SkinOutput {
	names: Array<string>;
	displayName: string;
	surrogates: string;
}

interface EmojiOutput {
	names: Array<string>;
	displayName: string;
	surrogates: string;
	keywords?: Array<string>;
	skins?: Array<SkinOutput>;
}

interface UnicodeEmoji {
	surrogates: string;
	unicodeName: string;
}

interface TestEntry extends UnicodeEmoji {
	category: string;
	skins: Array<UnicodeEmoji>;
}

interface Annotations {
	keywords: Map<string, Array<string>>;
	shortNames: Map<string, string>;
}

interface EmojiNamesFile {
	names: Record<string, Array<string>>;
	shortcuts: Record<string, string>;
}

async function downloadSource(key: SourceKey): Promise<string> {
	const {url, sha256} = SOURCES[key];
	const response = await fetch(url);
	if (!response.ok) {
		throw new Error(`Download failed for ${url}: ${response.status}`);
	}
	const bytes = Buffer.from(await response.arrayBuffer());
	const actual = createHash('sha256').update(bytes).digest('hex');
	if (actual !== sha256) {
		throw new Error(`sha256 mismatch for ${url}: expected ${sha256}, got ${actual}`);
	}
	return bytes.toString('utf-8');
}

function lookupKey(surrogates: string): string {
	return surrogates.replace(VARIATION_SELECTOR_RE, '');
}

function decodeXml(text: string): string {
	return text
		.replace(/&quot;/g, '"')
		.replace(/&apos;/g, "'")
		.replace(/&lt;/g, '<')
		.replace(/&gt;/g, '>')
		.replace(/&amp;/g, '&');
}

function readAnnotationTexts(xmls: Array<string>, pattern: RegExp): Map<string, string> {
	const texts = new Map<string, string>();
	for (const xml of xmls) {
		for (const match of xml.matchAll(pattern)) {
			const key = lookupKey(decodeXml(match[1]));
			if (!texts.has(key)) {
				texts.set(key, decodeXml(match[2]).trim());
			}
		}
	}
	return texts;
}

function splitKeywordList(text: string): Array<string> {
	return text.split('|').map((keyword) => keyword.trim());
}

function readAnnotations(xmls: Array<string>): Annotations {
	const keywords = new Map<string, Array<string>>();
	for (const [key, text] of readAnnotationTexts(xmls, KEYWORD_ANNOTATION_RE)) {
		keywords.set(key, splitKeywordList(text));
	}
	const shortNames = readAnnotationTexts(xmls, SHORT_NAME_ANNOTATION_RE);
	return {keywords, shortNames};
}

function nameWithoutSkinTones(unicodeName: string): string {
	const [head, rest = ''] = unicodeName.split(': ');
	const parts = rest.split(', ').filter((part) => part && !part.endsWith('skin tone'));
	return parts.length > 0 ? `${head}: ${parts.join(', ')}` : head;
}

function surrogatesFromHex(hexCodePoints: string): string {
	return String.fromCodePoint(...hexCodePoints.split(' ').map((hex) => Number.parseInt(hex, 16)));
}

function categoryForGroup(group: string): string | null {
	if (!(group in CATEGORY_BY_GROUP)) {
		throw new Error(`Unknown emoji group: ${group}`);
	}
	return CATEGORY_BY_GROUP[group];
}

function parseEmojiTest(text: string): Array<TestEntry> {
	const entries: Array<TestEntry> = [];
	const entriesByName = new Map<string, TestEntry>();
	let category: string | null = null;
	for (const line of text.split('\n')) {
		const group = line.match(GROUP_LINE_RE);
		if (group) {
			category = categoryForGroup(group[1]);
			continue;
		}
		const emojiLine = line.match(EMOJI_LINE_RE);
		if (!emojiLine || category == null) continue;
		const emoji = {surrogates: surrogatesFromHex(emojiLine[1]), unicodeName: emojiLine[2]};
		if (!HAS_SKIN_TONE_RE.test(emoji.surrogates)) {
			const entry = {...emoji, category, skins: []};
			entries.push(entry);
			entriesByName.set(emoji.unicodeName, entry);
			continue;
		}
		const base =
			entriesByName.get(nameWithoutSkinTones(emoji.unicodeName)) ?? entriesByName.get(emoji.unicodeName.split(': ')[0]);
		if (!base) {
			throw new Error(`Skin tone variant without base: ${emoji.unicodeName}`);
		}
		base.skins.push(emoji);
	}
	return entries;
}

function regionalIndicators(): Array<TestEntry> {
	const entries: Array<TestEntry> = [];
	for (let offset = 25; offset >= 0; offset--) {
		const letter = String.fromCharCode(0x61 + offset);
		entries.push({
			surrogates: String.fromCodePoint(0x1f1e6 + offset),
			unicodeName: `regional indicator symbol letter ${letter}`,
			category: 'symbols',
			skins: [],
		});
	}
	return entries;
}

function distinctSkinToneCount(surrogates: string): number {
	return new Set(surrogates.match(SKIN_TONE_RE)).size;
}

function sortSkins(base: string, skins: Array<UnicodeEmoji>): Array<UnicodeEmoji> {
	const baseKey = lookupKey(base);
	const singleTone = skins.filter((skin) => distinctSkinToneCount(skin.surrogates) === 1);
	const mixedTones = skins.filter((skin) => distinctSkinToneCount(skin.surrogates) > 1);
	for (const skin of singleTone) {
		if (lookupKey(skin.surrogates.replace(SKIN_TONE_RE, '')) !== baseKey) {
			throw new Error(`Single-tone variant ${skin.unicodeName} does not match its base`);
		}
	}
	if (singleTone.length !== 5 || (mixedTones.length !== 0 && mixedTones.length !== 20)) {
		throw new Error(`Unexpected skin tone layout for ${base}: ${singleTone.length} single, ${mixedTones.length} mixed`);
	}
	return [...singleTone, ...mixedTones];
}

function loadNameMap(): EmojiNamesFile {
	return JSON.parse(readFileSync(join(import.meta.dirname, 'EmojiNames.json'), 'utf-8')) as EmojiNamesFile;
}

class ShortcodeRegistry {
	private readonly ownerByName = new Map<string, string>();
	private readonly missing: Array<string> = [];

	constructor(private readonly nameMap: EmojiNamesFile) {}

	claim(emoji: UnicodeEmoji): Array<string> {
		const names = this.nameMap.names[lookupKey(emoji.surrogates)];
		if (!names || names.length === 0) {
			this.missing.push(`${emoji.surrogates} (${emoji.unicodeName})`);
			return [];
		}
		for (const name of names) {
			const owner = this.ownerByName.get(name);
			if (owner !== undefined && owner !== emoji.surrogates) {
				throw new Error(`Duplicate name ${name} for ${emoji.surrogates} and ${owner}`);
			}
			this.ownerByName.set(name, emoji.surrogates);
		}
		return names;
	}

	assertComplete(): void {
		if (this.missing.length > 0) {
			throw new Error(`Add names to EmojiNames.json for: ${this.missing.join(', ')}`);
		}
	}

	assertShortcutsResolve(): void {
		for (const [shortcut, name] of Object.entries(this.nameMap.shortcuts)) {
			if (!this.ownerByName.has(name)) {
				throw new Error(`Shortcut ${shortcut} points at unknown name ${name}`);
			}
		}
	}
}

function displayNameFor(emoji: UnicodeEmoji, annotations: Annotations): string {
	return annotations.shortNames.get(lookupKey(emoji.surrogates)) ?? emoji.unicodeName;
}

function compareKeywords(a: string, b: string): number {
	const caseInsensitive = a.toLowerCase().localeCompare(b.toLowerCase(), 'en');
	if (caseInsensitive !== 0) return caseInsensitive;
	return a.localeCompare(b, 'en');
}

function keywordsFor(emoji: UnicodeEmoji, names: Array<string>, annotations: Annotations): Array<string> | undefined {
	const phrases = annotations.keywords.get(lookupKey(emoji.surrogates));
	if (!phrases) return undefined;
	const shortcodes = new Set(names);
	const words = new Set<string>();
	for (const phrase of phrases) {
		for (const word of phrase.split(/\s+/)) {
			if (word && !shortcodes.has(word)) {
				words.add(word);
			}
		}
	}
	if (words.size === 0) return undefined;
	return [...words].sort(compareKeywords);
}

function buildSkin(skin: UnicodeEmoji, registry: ShortcodeRegistry, annotations: Annotations): SkinOutput {
	return {
		names: registry.claim(skin),
		displayName: displayNameFor(skin, annotations),
		surrogates: skin.surrogates,
	};
}

function buildEmoji(entry: TestEntry, registry: ShortcodeRegistry, annotations: Annotations): EmojiOutput {
	const names = registry.claim(entry);
	const output: EmojiOutput = {
		names,
		displayName: displayNameFor(entry, annotations),
		surrogates: entry.surrogates,
	};
	const keywords = keywordsFor(entry, names, annotations);
	if (keywords) {
		output.keywords = keywords;
	}
	if (entry.skins.length > 0) {
		output.skins = sortSkins(entry.surrogates, entry.skins).map((skin) => buildSkin(skin, registry, annotations));
	}
	return output;
}

function buildCategories(
	entries: Array<TestEntry>,
	registry: ShortcodeRegistry,
	annotations: Annotations,
): Record<string, Array<EmojiOutput>> {
	const categories: Record<string, Array<EmojiOutput>> = {};
	for (const category of CATEGORY_ORDER) {
		categories[category] = [];
	}
	for (const entry of entries) {
		categories[entry.category].push(buildEmoji(entry, registry, annotations));
	}
	return categories;
}

function countEmojis(categories: Record<string, Array<EmojiOutput>>): number {
	return Object.values(categories).reduce((sum, list) => sum + list.length, 0);
}

async function main(): Promise<void> {
	const {values} = parseArgs({
		options: {
			out: {type: 'string', default: join(import.meta.dirname, '..', 'src', 'media', 'data', 'emojis.json')},
		},
	});
	const [emojiTest, annotationsXml, annotationsDerivedXml] = await Promise.all([
		downloadSource('emojiTest'),
		downloadSource('annotations'),
		downloadSource('annotationsDerived'),
	]);
	const annotations = readAnnotations([annotationsXml, annotationsDerivedXml]);
	const entries = [...parseEmojiTest(emojiTest), ...regionalIndicators()];
	const nameMap = loadNameMap();
	const registry = new ShortcodeRegistry(nameMap);

	const categories = buildCategories(entries, registry, annotations);
	registry.assertComplete();
	registry.assertShortcutsResolve();

	writeFileSync(values.out, JSON.stringify({shortcuts: nameMap.shortcuts, categories}));
	console.log(`Wrote ${countEmojis(categories)} emoji to ${values.out}`);
}

await main();
