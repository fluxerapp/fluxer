// SPDX-License-Identifier: AGPL-3.0-or-later

import Initialization from '@app/features/app/state/Initialization';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import type {Guild} from '@app/features/guild/models/Guild';
import GuildMatureContentAgree from '@app/features/guild/state/GuildMatureContentAgree';
import Guilds from '@app/features/guild/state/Guilds';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import * as RecentMentionCommands from '@app/features/notification/commands/RecentMentionCommands';
import MentionFeed from '@app/features/notification/state/MentionFeed';
import {messageMatchesMentionTypeFilters} from '@app/features/notification/utils/MentionFeedFilters';
import {renderPlaintextWithUserNames} from '@app/features/notification/utils/MessageNotificationPreview';
import Permission from '@app/features/permissions/state/Permission';
import ReadStates from '@app/features/read_state/state/ReadStates';
import {buildCandidateSets} from '@app/features/search/state/QuickSwitcherCandidateBuilder';
import {rankGeneralResults} from '@app/features/search/state/QuickSwitcherResultGenerators';
import {createForwardSearchCandidates} from '@app/features/search/utils/DestinationSearchSources';
import {getLoadedUnicodeConfusables} from '@app/features/search/utils/SearchTextMatching';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {QuickSwitcherResultTypes} from '@fluxer/constants/src/QuickSwitcherConstants';
import type {AccountEngineMention, AccountEngineUser} from '@fluxer/desktop_ipc/src/AccountEngineContract';
import {
	DESKTOP_TABS_SEARCH_LIMITS,
	type DesktopTabsAnswerRequest,
	type DesktopTabsChannelMatch,
	type DesktopTabsGuildMatch,
	type DesktopTabsSearchAnswer,
	type DesktopTabsSearchRequest,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {compare as compareSnowflakes} from '@fluxer/snowflake/src/SnowflakeUtils';
import {i18n} from '@lingui/core';
import {when} from 'mobx';

const NO_CONFUSABLES: ReadonlyMap<string, string> = new Map();
const MENTION_FETCH_WAIT_MS = 350;
const MENTION_FETCH_RETRY_MS = 10_000;

type MentionFeedState = 'ready' | 'pending' | 'failed';

interface ChannelSearch {
	readonly channels: Array<DesktopTabsChannelMatch>;
	readonly guilds: Array<DesktopTabsGuildMatch>;
}

let lastMentionFetchAt = Number.NEGATIVE_INFINITY;
let mentionFetchFailed = false;

function toUser(user: User): AccountEngineUser {
	return {
		id: user.id,
		username: user.username,
		globalName: user.globalName,
		avatar: user.avatar,
		discriminator: user.discriminator,
	};
}

function recipientsOf(channel: Channel): Array<AccountEngineUser> {
	return channel.recipientIds.flatMap((userId) => {
		const user = Users.getUser(userId);
		return user === undefined ? [] : [toUser(user)];
	});
}

function toActivity(
	channel: Channel,
	guild: Guild | null,
	name: string | null,
	score: number,
): DesktopTabsChannelMatch {
	const direct = channel.type === ChannelTypes.DM || channel.type === ChannelTypes.GROUP_DM;
	return {
		channelId: channel.id,
		guildId: direct ? null : (channel.guildId ?? guild?.id ?? null),
		parentId: channel.parentId,
		type: channel.type,
		name,
		guildName: direct ? null : (guild?.name ?? null),
		guildIcon: null,
		recipients: direct ? recipientsOf(channel) : [],
		mentionCount: ReadStates.getMentionCount(channel.id),
		unread: ReadStates.hasUnread(channel.id),
		lastMessageId: ReadStates.lastMessageId(channel.id),
		ackMessageId: ReadStates.ackMessageId(channel.id),
		score,
	};
}

function guildOf(channel: Channel): Guild | null {
	return channel.guildId == null ? null : (Guilds.getGuild(channel.guildId) ?? null);
}

function unreadChannels(): Array<DesktopTabsChannelMatch> {
	const channels: Array<DesktopTabsChannelMatch> = [];
	for (const channelId of ReadStates.getChannelIds()) {
		if (!ReadStates.isUnreadOrMentioned(channelId)) continue;
		const channel = Channels.getChannel(channelId);
		if (channel === undefined) continue;
		channels.push(toActivity(channel, guildOf(channel), channel.name ?? null, 0));
	}
	return channels.sort((left, right) => {
		const mentionOrder = Number(right.mentionCount > 0) - Number(left.mentionCount > 0);
		if (mentionOrder !== 0) return mentionOrder;
		return compareSnowflakes(right.lastMessageId ?? '0', left.lastMessageId ?? '0');
	});
}

function matchingResults(query: string): ChannelSearch {
	const context = {
		confusables: getLoadedUnicodeConfusables() ?? NO_CONFUSABLES,
		sets: buildCandidateSets(i18n),
		sources: createForwardSearchCandidates(i18n, {includeThreadOnlyChannels: true}).get(),
	};
	const channels = new Map<string, DesktopTabsChannelMatch>();
	const add = (match: DesktopTabsChannelMatch): void => {
		const existing = channels.get(match.channelId);
		if (existing === undefined || existing.score < match.score) channels.set(match.channelId, match);
	};
	const guilds: Array<DesktopTabsGuildMatch> = [];
	for (const {result, score} of rankGeneralResults(query, context, i18n)) {
		switch (result.type) {
			case QuickSwitcherResultTypes.GUILD:
				guilds.push({guildId: result.guild.id, name: result.guild.name, score});
				break;
			case QuickSwitcherResultTypes.TEXT_CHANNEL:
			case QuickSwitcherResultTypes.VOICE_CHANNEL:
				add(toActivity(result.channel, result.guild, result.channel.name ?? result.title, score));
				break;
			case QuickSwitcherResultTypes.GROUP_DM:
				add(toActivity(result.channel, null, result.title, score));
				break;
			case QuickSwitcherResultTypes.USER: {
				const channel = result.dmChannelId === null ? undefined : Channels.getChannel(result.dmChannelId);
				if (channel !== undefined) add(toActivity(channel, null, result.title, score));
				break;
			}
			default:
				break;
		}
	}
	return {
		channels: [...channels.values()].sort((left, right) => right.score - left.score),
		guilds: guilds.sort((left, right) => right.score - left.score),
	};
}

function directoryChannels(): Array<DesktopTabsChannelMatch> {
	const sets = buildCandidateSets(i18n);
	const channels: Array<DesktopTabsChannelMatch> = [];
	for (const [channelId, candidate] of sets.userByChannelId) {
		const channel = Channels.getChannel(channelId);
		if (channel !== undefined) channels.push(toActivity(channel, null, candidate.title, 0));
	}
	for (const candidate of sets.groupDMs) channels.push(toActivity(candidate.channel, null, candidate.title, 0));
	for (const candidate of [...sets.textChannels, ...sets.voiceChannels]) {
		if (!Permission.can(Permissions.VIEW_CHANNEL, candidate.channel)) continue;
		channels.push(toActivity(candidate.channel, candidate.guild, candidate.channel.name ?? candidate.title, 0));
	}
	return channels;
}

function directoryGuilds(): Array<DesktopTabsGuildMatch> {
	return Guilds.getGuilds().map((guild) => ({guildId: guild.id, name: guild.name, score: 0}));
}

function mentionedNames(message: Message): Record<string, string> {
	const names: Record<string, string> = {};
	for (const user of message.mentions) names[user.id] = user.globalName || user.username;
	return names;
}

function mentionSnippet(message: Message, names: Readonly<Record<string, string>>): string {
	const preview = renderPlaintextWithUserNames(message.content, MarkdownContext.STANDARD_WITHOUT_JUMBO, names, {
		channelId: message.channelId,
		preserveMarkdown: true,
		hideSpoilers: true,
		includeEmojiNames: true,
		i18n,
	});
	return preview.slice(0, DESKTOP_TABS_SEARCH_LIMITS.snippetMaxLength);
}

function toMention(message: Message): AccountEngineMention | null {
	const channel = Channels.getChannel(message.channelId);
	if (channel === undefined) return null;
	const guild = guildOf(channel);
	const gated = GuildMatureContentAgree.shouldShowGate({channelId: channel.id, guildId: channel.guildId ?? null});
	const names = gated ? {} : mentionedNames(message);
	return {
		messageId: message.id,
		channelId: channel.id,
		guildId: channel.guildId ?? null,
		channelType: channel.type,
		channelName: channel.name ?? null,
		guildName: guild?.name ?? null,
		author: toUser(message.author),
		content: gated ? '' : mentionSnippet(message, names),
		mentionedUserNames: names,
		gated,
		timestamp: message.timestamp.toISOString(),
	};
}

function feedCoversRequest(request: DesktopTabsSearchRequest): boolean {
	const own = MentionFeed.getFilters();
	return (
		MentionFeed.scopedGuildId === null &&
		own.includeGuilds &&
		(own.includeEveryone || !request.mentionTypes.includeEveryone) &&
		(own.includeRoles || !request.mentionTypes.includeRoles)
	);
}

function recentMentions(request: DesktopTabsSearchRequest): Array<AccountEngineMention> {
	const own = MentionFeed.getFilters();
	const filters = {
		includeEveryone: own.includeEveryone && request.mentionTypes.includeEveryone,
		includeRoles: own.includeRoles && request.mentionTypes.includeRoles,
		includeGuilds: own.includeGuilds,
	};
	const mentions: Array<AccountEngineMention> = [];
	for (const message of MentionFeed.getAccessibleMentions()) {
		if (!messageMatchesMentionTypeFilters(message, filters)) continue;
		const mention = toMention(message);
		if (mention !== null) mentions.push(mention);
		if (mentions.length >= request.mentionLimit) break;
	}
	return mentions;
}

function searchChannels(query: string): ChannelSearch {
	return query.length === 0 ? {channels: unreadChannels(), guilds: []} : matchingResults(query);
}

function startMentionFetch(): boolean {
	if (MentionFeed.getIsLoadingMore() || Date.now() - lastMentionFetchAt < MENTION_FETCH_RETRY_MS) return false;
	lastMentionFetchAt = Date.now();
	mentionFetchFailed = false;
	RecentMentionCommands.fetch().then(
		() => {
			mentionFetchFailed = false;
		},
		() => {
			mentionFetchFailed = true;
		},
	);
	return true;
}

async function mentionFeedState(): Promise<MentionFeedState> {
	if (MentionFeed.fetched) return 'ready';
	if (!startMentionFetch() && mentionFetchFailed && !MentionFeed.getIsLoadingMore()) return 'failed';
	await when(() => MentionFeed.fetched, {timeout: MENTION_FETCH_WAIT_MS}).catch(() => undefined);
	if (MentionFeed.fetched) return 'ready';
	return mentionFetchFailed && !MentionFeed.getIsLoadingMore() ? 'failed' : 'pending';
}

export async function answerTabsSearch(request: DesktopTabsAnswerRequest): Promise<DesktopTabsSearchAnswer> {
	const ready = Initialization.hasCompletedInitialLoad;
	if (request.directory) {
		const channels = ready ? directoryChannels() : [];
		const guilds = ready ? directoryGuilds() : [];
		return {
			ready,
			channels: channels.slice(0, request.channelLimit),
			totalChannelCount: channels.length,
			guilds: guilds.slice(0, DESKTOP_TABS_SEARCH_LIMITS.directoryGuildMax),
			mentions: [],
			mentionsPending: false,
			mentionsFailed: false,
			mentionsPartial: false,
		};
	}
	let mentionState: MentionFeedState = 'ready';
	if (request.mentionLimit > 0) mentionState = ready ? await mentionFeedState() : 'pending';
	const found = request.channelLimit === 0 ? {channels: [], guilds: []} : searchChannels(request.query.trim());
	return {
		ready,
		channels: found.channels.slice(0, request.channelLimit),
		totalChannelCount: found.channels.length,
		guilds: found.guilds.slice(0, DESKTOP_TABS_SEARCH_LIMITS.guildLimitMax),
		mentions: mentionState === 'ready' && request.mentionLimit > 0 ? recentMentions(request) : [],
		mentionsPending: mentionState === 'pending',
		mentionsFailed: mentionState === 'failed',
		mentionsPartial: request.mentionLimit > 0 && !feedCoversRequest(request),
	};
}
