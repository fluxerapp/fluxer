// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import type {UserID} from '@app/api/BrandedTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {GuildMemberSearchIndexService} from '@app/api/guild/services/member/GuildMemberSearchIndexService';
import type {DiscriminatorService} from '@app/api/infrastructure/DiscriminatorService';
import {isTagStyleMigrating} from '@app/api/instance/AccountIdentityModeCache';
import {Logger} from '@app/api/Logger';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {User} from '@app/api/models/User';
import {
	type PartialUserChangePropagationDeps,
	propagateUserUpdate,
} from '@app/api/user/services/PartialUserChangePropagation';
import type {ContactChangeReason} from '@app/api/user/services/UserContactChangeLogService';
import {reserveUsername} from '@app/api/user/UniqueUsernames';
import {USERNAME_MODE_DISCRIMINATOR} from '@app/api/user/UserTag';
import {runAllInOrder} from '@app/api/utils/ConcurrencyUtils';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {TagAlreadyTakenError} from '@fluxer/errors/src/domains/user/TagAlreadyTakenError';

export interface UserRenameDeps {
	apiContext: ApiContext;
	discriminatorService: DiscriminatorService;
	userUpdateDeps: PartialUserChangePropagationDeps;
	guildRepository: GuildRepository;
}

async function reindexGuildMembers(deps: UserRenameDeps, user: User, waitForSearch: boolean): Promise<void> {
	try {
		const guildIds = await deps.apiContext.services.users.getUserGuildIds(user.id);
		const searchIndex = new GuildMemberSearchIndexService();
		if (waitForSearch) await searchIndex.updateUserMembersNow(user, guildIds, deps.guildRepository);
		else await searchIndex.updateUserMembers(user, guildIds, deps.guildRepository);
	} catch (error) {
		Logger.error({userId: user.id.toString(), error}, 'Failed to reindex guild members after a rename');
	}
}

async function chooseDiscriminator(
	deps: UserRenameDeps,
	user: User,
	uniqueUsernames: boolean,
	{username, discriminator}: {username: string; discriminator?: number},
	adminOverride: boolean,
): Promise<number> {
	if (uniqueUsernames) return USERNAME_MODE_DISCRIMINATOR;
	const keepsTag =
		username.toLowerCase() === user.username.toLowerCase() &&
		(discriminator === undefined || discriminator === user.discriminator);
	if (keepsTag) return user.discriminator;
	const result = await deps.discriminatorService.generateDiscriminator({
		username,
		requestedDiscriminator: discriminator,
		user,
		adminOverride,
	});
	if (!result.available || result.discriminator === -1) {
		throw new TagAlreadyTakenError();
	}
	return result.discriminator;
}

interface UserTagChange {
	reason: ContactChangeReason;
	actorUserId: UserID | null;
}

export async function writeUserTag(
	deps: UserRenameDeps,
	user: User,
	tag: {username: string; discriminator: number},
): Promise<User> {
	return deps.apiContext.services.users.patchUpsert(user.id, tag, user.toRow());
}

async function announceUserTag(
	deps: UserRenameDeps,
	user: User,
	updatedUser: User,
	{reason, actorUserId}: UserTagChange,
): Promise<void> {
	await runAllInOrder(
		[
			() => propagateUserUpdate(deps.userUpdateDeps, user, updatedUser, {continueAfterDispatchFailure: true}),
			() =>
				deps.apiContext.services.contactChangeLog.recordDiff({
					oldUser: user,
					newUser: updatedUser,
					reason,
					actorUserId,
				}),
		],
		'Failed to announce a username change',
	);
}

export async function announceAppliedUserTag(
	deps: UserRenameDeps,
	user: User,
	updatedUser: User,
	change: UserTagChange,
): Promise<void> {
	try {
		await announceUserTag(deps, user, updatedUser, change);
	} catch (error) {
		Logger.warn({userId: user.id.toString(), error}, 'Failed to announce a username change');
	}
	await reindexGuildMembers(deps, updatedUser, true);
}

export async function renameUser(
	deps: UserRenameDeps,
	user: User,
	tag: {username: string; discriminator?: number},
	change: UserTagChange,
): Promise<User> {
	if (!user.isBot && isTagStyleMigrating()) throw new FeatureTemporarilyDisabledError();
	const {users, cache} = deps.apiContext.services;
	const uniqueUsernames = !user.isBot && (await getInstanceConfigRepository().usesUniqueUsernames());
	const reservation = uniqueUsernames ? await reserveUsername({users, cache}, tag.username, user.id) : null;
	let updatedUser: User;
	try {
		const discriminator = await chooseDiscriminator(deps, user, uniqueUsernames, tag, change.reason === 'admin_action');
		updatedUser = await writeUserTag(deps, user, {username: tag.username, discriminator});
	} finally {
		await reservation?.release();
	}
	void reindexGuildMembers(deps, updatedUser, false);
	await announceUserTag(deps, user, updatedUser, change);
	return updatedUser;
}
