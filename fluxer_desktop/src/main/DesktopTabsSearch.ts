// SPDX-License-Identifier: AGPL-3.0-or-later

import {singleLineText} from '@electron/common/BidiIsolation';
import {createChildLogger} from '@electron/common/Logger';
import type {DesktopAppStorage} from '@electron/main/DesktopAppStorage';
import type {AccountEngineMention, AccountEngineUser} from '@fluxer/desktop_ipc/src/AccountEngineContract';
import {
	DESKTOP_TABS_CHANNELS,
	DESKTOP_TABS_SEARCH_LIMITS,
	type DesktopTabsAnswerRequest,
	type DesktopTabsChannelAck,
	type DesktopTabsChannelMatch,
	type DesktopTabsGuildMatch,
	type DesktopTabsMentionTypes,
	type DesktopTabsSearchAccount,
	type DesktopTabsSearchAnswer,
	type DesktopTabsSearchRequest,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {ipcMain} from 'electron';

const log = createChildLogger('DesktopTabsSearch');

const SNOWFLAKE_PATTERN = /^\d{1,20}$/u;
const ACCOUNT_ROUTE_PATTERN = /^\/channels\/(?:\d{1,20}|(?:@me|\d{1,20})\/\d{1,20}(?:\/\d{1,20})?)$/u;
const COMBINING_MARK_PATTERN = /\p{M}/gu;
const TIMESTAMP_MAX_LENGTH = 40;
const EXACT_MATCH_SCORE = 10;
const PREFIX_MATCH_SCORE = 7;
const SUBSTRING_MATCH_SCORE = 5;
const FUZZY_MATCH_SCORE = 1;
const FUZZY_TERM_MIN_LENGTH = 3;
const SHOWN_CHANNELS_MAX = 2000;
const DIRECTORY_STORAGE_SCOPE = 'shell:tabs-directory';
const DIRECTORY_REQUEST: DesktopTabsAnswerRequest = Object.freeze({
	query: '',
	channelLimit: DESKTOP_TABS_SEARCH_LIMITS.directoryChannelMax,
	mentionLimit: 0,
	mentionTypes: Object.freeze({includeEveryone: true, includeRoles: true}),
	directory: true,
});

interface SearchDirectory {
	readonly channels: ReadonlyArray<DesktopTabsChannelMatch>;
	readonly guilds: ReadonlyArray<DesktopTabsGuildMatch>;
}

interface PendingAnswer {
	readonly contentsId: number;
	readonly answerChannel: string;
	readonly resolve: (value: unknown) => void;
}

export interface DesktopTabsSearchTarget {
	readonly accountKey: string;
	readonly account: DesktopTabsSearchAccount;
	readonly contents: Electron.WebContents | null;
}

const pending = new Map<number, PendingAnswer>();
const shownChannels = new Map<number, Set<string>>();
let nextRequestId = 0;

function record(value: unknown): Record<string, unknown> | null {
	return typeof value === 'object' && value !== null && !Array.isArray(value)
		? (value as Record<string, unknown>)
		: null;
}

function snowflake(value: unknown): string | null {
	return typeof value === 'string' && SNOWFLAKE_PATTERN.test(value) ? value : null;
}

function text(value: unknown): string | null {
	if (typeof value !== 'string') return null;
	return singleLineText(value).slice(0, DESKTOP_TABS_SEARCH_LIMITS.textMaxLength);
}

function count(value: unknown): number {
	return typeof value === 'number' && Number.isSafeInteger(value) && value > 0 ? value : 0;
}

function score(value: unknown): number {
	return typeof value === 'number' && Number.isFinite(value) && value > 0
		? Math.min(value, DESKTOP_TABS_SEARCH_LIMITS.scoreMax)
		: 0;
}

function readUser(value: unknown): AccountEngineUser | null {
	const user = record(value);
	const id = snowflake(user?.id);
	const username = text(user?.username);
	if (user === null || id === null || username === null) return null;
	return {
		id,
		username,
		globalName: text(user.globalName),
		avatar: text(user.avatar),
		discriminator: text(user.discriminator),
	};
}

function readChannel(value: unknown): DesktopTabsChannelMatch | null {
	const channel = record(value);
	const channelId = snowflake(channel?.channelId);
	if (
		channel === null ||
		channelId === null ||
		typeof channel.type !== 'number' ||
		!Number.isSafeInteger(channel.type)
	) {
		return null;
	}
	const recipients = Array.isArray(channel.recipients)
		? channel.recipients
				.slice(0, DESKTOP_TABS_SEARCH_LIMITS.recipientsMax)
				.map(readUser)
				.filter((user): user is AccountEngineUser => user !== null)
		: [];
	return {
		channelId,
		guildId: snowflake(channel.guildId),
		parentId: snowflake(channel.parentId),
		type: channel.type,
		name: text(channel.name),
		guildName: text(channel.guildName),
		guildIcon: null,
		recipients,
		mentionCount: count(channel.mentionCount),
		unread: channel.unread === true,
		lastMessageId: snowflake(channel.lastMessageId),
		ackMessageId: snowflake(channel.ackMessageId),
		score: score(channel.score),
	};
}

function readChannels(value: unknown, limit: number): Array<DesktopTabsChannelMatch> {
	if (!Array.isArray(value)) return [];
	return value
		.slice(0, limit)
		.map(readChannel)
		.filter((channel): channel is DesktopTabsChannelMatch => channel !== null);
}

function readGuild(value: unknown): DesktopTabsGuildMatch | null {
	const guild = record(value);
	const guildId = snowflake(guild?.guildId);
	const name = text(guild?.name);
	if (guild === null || guildId === null || name === null || name.length === 0) return null;
	return {guildId, name, score: score(guild.score)};
}

function readGuilds(value: unknown, limit: number): Array<DesktopTabsGuildMatch> {
	if (!Array.isArray(value)) return [];
	return value
		.slice(0, limit)
		.map(readGuild)
		.filter((guild): guild is DesktopTabsGuildMatch => guild !== null);
}

function readMentionedNames(value: unknown): Record<string, string> {
	const names: Record<string, string> = {};
	const entries = record(value);
	if (entries === null) return names;
	for (const [id, name] of Object.entries(entries).slice(0, DESKTOP_TABS_SEARCH_LIMITS.mentionedNamesMax)) {
		const userName = text(name);
		if (snowflake(id) !== null && userName !== null) names[id] = userName;
	}
	return names;
}

function readMention(value: unknown): AccountEngineMention | null {
	const mention = record(value);
	const messageId = snowflake(mention?.messageId);
	const channelId = snowflake(mention?.channelId);
	const author = readUser(mention?.author);
	if (
		mention === null ||
		messageId === null ||
		channelId === null ||
		author === null ||
		typeof mention.content !== 'string' ||
		mention.content.length > DESKTOP_TABS_SEARCH_LIMITS.snippetMaxLength ||
		typeof mention.timestamp !== 'string' ||
		mention.timestamp.length > TIMESTAMP_MAX_LENGTH ||
		Number.isNaN(Date.parse(mention.timestamp))
	) {
		return null;
	}
	const gated = mention.gated === true;
	return {
		messageId,
		channelId,
		guildId: snowflake(mention.guildId),
		channelType:
			typeof mention.channelType === 'number' && Number.isSafeInteger(mention.channelType) ? mention.channelType : null,
		channelName: text(mention.channelName),
		guildName: text(mention.guildName),
		author,
		content: gated ? '' : mention.content,
		mentionedUserNames: gated ? {} : readMentionedNames(mention.mentionedUserNames),
		gated,
		timestamp: mention.timestamp,
	};
}

function readAnswer(value: unknown, request: DesktopTabsAnswerRequest): DesktopTabsSearchAnswer | null {
	const answer = record(value);
	if (answer === null || !Array.isArray(answer.channels)) return null;
	const channels = readChannels(answer.channels, request.channelLimit);
	const mentions = Array.isArray(answer.mentions)
		? answer.mentions
				.slice(0, request.mentionLimit)
				.map(readMention)
				.filter((mention): mention is AccountEngineMention => mention !== null)
		: [];
	const wantsMentions = request.mentionLimit > 0;
	return {
		ready: answer.ready === true,
		channels,
		totalChannelCount: Math.max(count(answer.totalChannelCount), channels.length),
		guilds: readGuilds(
			answer.guilds,
			request.directory ? DESKTOP_TABS_SEARCH_LIMITS.directoryGuildMax : DESKTOP_TABS_SEARCH_LIMITS.guildLimitMax,
		),
		mentions,
		mentionsPending: wantsMentions && answer.mentionsPending === true,
		mentionsFailed: wantsMentions && answer.mentionsFailed === true,
		mentionsPartial: wantsMentions && answer.mentionsPartial === true,
	};
}

function readLimit(value: unknown, max: number): number | null {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= 0 ? Math.min(value, max) : null;
}

function readMentionTypes(value: unknown): DesktopTabsMentionTypes {
	const types = record(value);
	return {includeEveryone: types?.includeEveryone !== false, includeRoles: types?.includeRoles !== false};
}

function readRequest(value: unknown): DesktopTabsSearchRequest | null {
	const request = record(value);
	if (request === null || typeof request.query !== 'string') return null;
	const channelLimit = readLimit(request.channelLimit, DESKTOP_TABS_SEARCH_LIMITS.channelLimitMax);
	const mentionLimit = readLimit(request.mentionLimit, DESKTOP_TABS_SEARCH_LIMITS.mentionLimitMax);
	if (channelLimit === null || mentionLimit === null) return null;
	return {
		query: request.query.slice(0, DESKTOP_TABS_SEARCH_LIMITS.queryMaxLength),
		channelLimit,
		mentionLimit,
		mentionTypes: readMentionTypes(request.mentionTypes),
	};
}

function ask(
	contents: Electron.WebContents,
	requestChannel: string,
	answerChannel: string,
	payload: unknown,
): Promise<unknown> {
	return new Promise((resolve) => {
		nextRequestId += 1;
		const requestId = nextRequestId;
		const finish = (value: unknown): void => {
			if (!pending.delete(requestId)) return;
			clearTimeout(timer);
			contents.removeListener('destroyed', onDestroyed);
			resolve(value);
		};
		const onDestroyed = (): void => finish(null);
		const timer = setTimeout(() => finish(null), DESKTOP_TABS_SEARCH_LIMITS.answerTimeoutMs);
		pending.set(requestId, {contentsId: contents.id, answerChannel, resolve: finish});
		contents.once('destroyed', onDestroyed);
		try {
			contents.send(requestChannel, requestId, payload);
		} catch {
			finish(null);
		}
	});
}

async function askView(
	contents: Electron.WebContents,
	request: DesktopTabsAnswerRequest,
): Promise<DesktopTabsSearchAnswer | null> {
	const answer = await ask(contents, DESKTOP_TABS_CHANNELS.searchRequest, DESKTOP_TABS_CHANNELS.searchAnswer, request);
	return readAnswer(answer, request);
}

export async function askViewToAck(contents: Electron.WebContents, ack: DesktopTabsChannelAck): Promise<boolean> {
	const acked = await ask(contents, DESKTOP_TABS_CHANNELS.ackChannel, DESKTOP_TABS_CHANNELS.ackChannelAnswer, ack);
	return acked === true;
}

function fold(value: string): string {
	return value.normalize('NFKD').replace(COMBINING_MARK_PATTERN, '').toLocaleLowerCase();
}

function isSubsequence(term: string, value: string): boolean {
	let index = 0;
	for (const character of value) {
		if (character === term[index]) index += 1;
		if (index === term.length) return true;
	}
	return false;
}

function termScore(term: string, fields: ReadonlyArray<string>): number {
	let best = 0;
	for (const field of fields) {
		if (field === term) return EXACT_MATCH_SCORE;
		if (field.startsWith(term)) best = Math.max(best, PREFIX_MATCH_SCORE);
		else if (field.includes(term)) best = Math.max(best, SUBSTRING_MATCH_SCORE);
	}
	if (best > 0 || term.length < FUZZY_TERM_MIN_LENGTH) return best;
	return fields.some((field) => isSubsequence(term, field)) ? FUZZY_MATCH_SCORE : 0;
}

function directoryScore(channel: DesktopTabsChannelMatch, terms: ReadonlyArray<string>): number {
	const fields = [
		channel.name,
		channel.guildName,
		...channel.recipients.flatMap((user) => [user.globalName, user.username]),
	]
		.filter((value): value is string => value !== null && value.length > 0)
		.map(fold);
	let lowest = Number.POSITIVE_INFINITY;
	for (const term of terms) {
		const matched = termScore(term, fields);
		if (matched === 0) return 0;
		lowest = Math.min(lowest, matched);
	}
	return terms.length === 0 ? 0 : lowest;
}

function guildScore(guild: DesktopTabsGuildMatch, terms: ReadonlyArray<string>): number {
	const fields = [fold(guild.name)];
	let lowest = Number.POSITIVE_INFINITY;
	for (const term of terms) {
		const matched = termScore(term, fields);
		if (matched === 0) return 0;
		lowest = Math.min(lowest, matched);
	}
	return terms.length === 0 ? 0 : lowest;
}

function readDirectory(value: unknown): SearchDirectory {
	const stored = record(value);
	return {
		channels: readChannels(stored?.channels, DESKTOP_TABS_SEARCH_LIMITS.directoryChannelMax).map(forDirectory),
		guilds: readGuilds(stored?.guilds, DESKTOP_TABS_SEARCH_LIMITS.directoryGuildMax).map((guild) => ({
			...guild,
			score: 0,
		})),
	};
}

function forDirectory(channel: DesktopTabsChannelMatch): DesktopTabsChannelMatch {
	return {...channel, mentionCount: 0, unread: false, lastMessageId: null, ackMessageId: null, score: 0};
}

export function clearStoredSearchDirectories(storage: DesktopAppStorage): Promise<void> {
	return storage.clearAllForScope(DIRECTORY_STORAGE_SCOPE);
}

export async function dropSearchDirectoriesOfRemovedAccounts(storage: DesktopAppStorage): Promise<void> {
	const entries = await storage.loadEntries(DIRECTORY_STORAGE_SCOPE);
	if (entries.length === 0) return;
	const stored = new Set((await storage.getAllAccounts()).map((account) => account.storageKey));
	for (const entry of entries) {
		if (!stored.has(entry.key)) await storage.deleteEntry(DIRECTORY_STORAGE_SCOPE, entry.key);
	}
}

export class SearchDirectories {
	private readonly byAccount = new Map<string, SearchDirectory>();
	private writeTail: Promise<void> = Promise.resolve();
	private cleared = false;

	public constructor(private readonly storage: DesktopAppStorage) {}

	public async load(accountKeys: ReadonlySet<string>): Promise<void> {
		let entries: ReadonlyArray<{readonly key: string; readonly value: string}> = [];
		try {
			entries = await this.storage.loadEntries(DIRECTORY_STORAGE_SCOPE);
		} catch (error) {
			log.warn('Failed to read the stored search directories', {error});
		}
		for (const entry of entries) {
			if (!accountKeys.has(entry.key)) {
				this.write(() => this.storage.deleteEntry(DIRECTORY_STORAGE_SCOPE, entry.key));
				continue;
			}
			try {
				this.byAccount.set(entry.key, readDirectory(JSON.parse(entry.value)));
			} catch {
				log.warn('Dropped a stored search directory it could not read');
			}
		}
	}

	public async capture(accountKey: string, contents: Electron.WebContents, keep: () => boolean): Promise<void> {
		const answer = await askView(contents, DIRECTORY_REQUEST);
		if (answer === null || !answer.ready || this.cleared || !keep()) return;
		const directory = {channels: answer.channels.map(forDirectory), guilds: answer.guilds};
		this.byAccount.set(accountKey, directory);
		const value = JSON.stringify(directory);
		this.write(() => this.storage.setEntry(DIRECTORY_STORAGE_SCOPE, accountKey, value));
	}

	public forget(accountKey: string): void {
		this.byAccount.delete(accountKey);
		this.write(() => this.storage.deleteEntry(DIRECTORY_STORAGE_SCOPE, accountKey));
	}

	public clearAll(): Promise<void> {
		this.cleared = true;
		this.byAccount.clear();
		this.write(() => this.storage.clearAllForScope(DIRECTORY_STORAGE_SCOPE));
		return this.writeTail;
	}

	public settled(): Promise<void> {
		return this.writeTail;
	}

	public answer(accountKey: string, request: DesktopTabsSearchRequest): DesktopTabsSearchAnswer | null {
		const directory = this.byAccount.get(accountKey);
		const terms = fold(request.query)
			.split(/\s+/u)
			.filter((term) => term.length > 0);
		if (directory === undefined || terms.length === 0 || request.channelLimit === 0) return null;
		const channels = directory.channels
			.map((channel) => ({...channel, score: directoryScore(channel, terms)}))
			.filter((channel) => channel.score > 0)
			.sort((left, right) => right.score - left.score);
		const guilds = directory.guilds
			.map((guild) => ({...guild, score: guildScore(guild, terms)}))
			.filter((guild) => guild.score > 0)
			.sort((left, right) => right.score - left.score);
		return {
			ready: true,
			channels: channels.slice(0, request.channelLimit),
			totalChannelCount: channels.length,
			guilds: guilds.slice(0, DESKTOP_TABS_SEARCH_LIMITS.guildLimitMax),
			mentions: [],
			mentionsPending: false,
			mentionsFailed: false,
			mentionsPartial: false,
		};
	}

	private write(operation: () => Promise<void>): void {
		this.writeTail = this.writeTail.then(operation).catch((error: unknown) => {
			log.warn('Failed to store a search directory', {error});
		});
	}
}

function shownKey(railId: string, channelId: string): string {
	return `${railId}|${channelId}`;
}

function rememberShown(sender: Electron.WebContents, accounts: ReadonlyArray<DesktopTabsSearchAccount>): void {
	let shown = shownChannels.get(sender.id);
	if (shown === undefined) {
		const senderId = sender.id;
		shown = new Set();
		shownChannels.set(senderId, shown);
		sender.once('destroyed', () => shownChannels.delete(senderId));
	}
	for (const account of accounts) {
		for (const channel of account.answer?.channels ?? []) {
			const key = shownKey(account.railId, channel.channelId);
			shown.delete(key);
			shown.add(key);
		}
	}
	for (const key of shown) {
		if (shown.size <= SHOWN_CHANNELS_MAX) break;
		shown.delete(key);
	}
}

export function wasShownTo(sender: Electron.WebContents, railId: string, channelId: string): boolean {
	return shownChannels.get(sender.id)?.has(shownKey(railId, channelId)) === true;
}

export async function searchOtherAccounts(
	targets: ReadonlyArray<DesktopTabsSearchTarget>,
	directories: SearchDirectories,
	sender: Electron.WebContents,
	value: unknown,
): Promise<ReadonlyArray<DesktopTabsSearchAccount>> {
	const request = readRequest(value);
	if (request === null) return [];
	const accounts = await Promise.all(
		targets.map(async ({accountKey, account, contents}) => {
			if (request.channelLimit === 0 && request.mentionLimit === 0) return account;
			const live = contents === null ? null : await askView(contents, {...request, directory: false});
			if (live?.ready === true) return {...account, answer: live};
			const stored = directories.answer(accountKey, request);
			if (live === null || stored === null) return {...account, answer: live ?? stored};
			return {
				...account,
				answer: {
					...stored,
					mentions: live.mentions,
					mentionsPending: live.mentionsPending,
					mentionsFailed: live.mentionsFailed,
					mentionsPartial: live.mentionsPartial,
				},
			};
		}),
	);
	if (!sender.isDestroyed()) rememberShown(sender, accounts);
	return accounts;
}

export function readAccountRoute(value: unknown): string | null {
	return typeof value === 'string' && ACCOUNT_ROUTE_PATTERN.test(value) ? value : null;
}

export function readChannelAck(value: unknown): DesktopTabsChannelAck | null {
	const ack = record(value);
	const channelId = snowflake(ack?.channelId);
	const messageId = snowflake(ack?.messageId);
	return channelId === null || messageId === null ? null : {channelId, messageId};
}

function receiveAnswers(answerChannel: string): void {
	ipcMain.on(answerChannel, (event, requestId: unknown, answer: unknown) => {
		if (typeof requestId !== 'number') return;
		const waiting = pending.get(requestId);
		if (waiting === undefined || waiting.contentsId !== event.sender.id || waiting.answerChannel !== answerChannel) {
			return;
		}
		waiting.resolve(answer);
	});
}

export function registerDesktopTabsSearchAnswers(): void {
	receiveAnswers(DESKTOP_TABS_CHANNELS.searchAnswer);
	receiveAnswers(DESKTOP_TABS_CHANNELS.ackChannelAnswer);
}
