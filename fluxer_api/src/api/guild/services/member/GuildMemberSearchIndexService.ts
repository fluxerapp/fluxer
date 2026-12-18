// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID, UserID} from '@app/api/BrandedTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {GuildMember} from '@app/api/models/GuildMember';
import type {User} from '@app/api/models/User';
import {getGuildMemberSearchService} from '@app/api/SearchFactory';
import type {IGuildMemberSearchService} from '@app/api/search/IGuildMemberSearchService';
import {runSearchWrite} from '@app/api/search/SearchBackgroundWrite';

interface GuildMemberSearchIndexOptions {
	includeDefault?: boolean;
}

function getGuildMemberIndexService(options: GuildMemberSearchIndexOptions = {}): IGuildMemberSearchService | null {
	const includeDefault = options.includeDefault ?? true;
	const service = getGuildMemberSearchService();
	return includeDefault ? service : null;
}

function memberKey(guildId: GuildID, userId: UserID): string {
	return `member:${guildId}_${userId}`;
}

export class GuildMemberSearchIndexService {
	private async findIndexedMembers(
		user: User,
		guildIds: Array<GuildID>,
		guildRepository: GuildRepository,
	): Promise<Array<GuildMember>> {
		if (guildIds.length === 0) return [];
		const guilds = await guildRepository.listGuilds(guildIds);
		const indexedGuilds = guilds.filter((guild) => guild.membersIndexedAt != null);
		if (indexedGuilds.length === 0) return [];
		const members = await Promise.all(indexedGuilds.map((guild) => guildRepository.getMember(guild.id, user.id)));
		return members.filter((member): member is GuildMember => member !== null);
	}

	async updateUserMembers(user: User, guildIds: Array<GuildID>, guildRepository: GuildRepository): Promise<void> {
		for (const member of await this.findIndexedMembers(user, guildIds, guildRepository)) {
			this.updateMember(member, user);
		}
	}

	async updateUserMembersNow(user: User, guildIds: Array<GuildID>, guildRepository: GuildRepository): Promise<void> {
		const searchService = getGuildMemberIndexService();
		if (!searchService) return;
		for (const member of await this.findIndexedMembers(user, guildIds, guildRepository)) {
			await searchService.updateMember(member, user);
		}
	}

	indexMember(member: GuildMember, user: User, options?: GuildMemberSearchIndexOptions): void {
		const searchService = getGuildMemberIndexService(options);
		if (!searchService) return;
		runSearchWrite('Failed to index guild member in search', () => searchService.indexMember(member, user), {
			key: memberKey(member.guildId, member.userId),
			context: {guildId: member.guildId.toString(), userId: member.userId.toString()},
		});
	}

	updateMember(member: GuildMember, user: User, options?: GuildMemberSearchIndexOptions): void {
		const searchService = getGuildMemberIndexService(options);
		if (!searchService) return;
		runSearchWrite('Failed to update guild member in search index', () => searchService.updateMember(member, user), {
			key: memberKey(member.guildId, member.userId),
			context: {guildId: member.guildId.toString(), userId: member.userId.toString()},
		});
	}

	deleteMember(guildId: GuildID, userId: UserID, options?: GuildMemberSearchIndexOptions): void {
		const searchService = getGuildMemberIndexService(options);
		if (!searchService) return;
		runSearchWrite(
			'Failed to delete guild member from search index',
			() => searchService.deleteMember(guildId, userId),
			{
				key: memberKey(guildId, userId),
				context: {guildId: guildId.toString(), userId: userId.toString()},
			},
		);
	}
}
