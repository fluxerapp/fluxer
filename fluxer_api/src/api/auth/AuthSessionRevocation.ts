import type {UserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {
	getAdminApiKeyService,
	getOAuth2TokenRepository,
	getVoiceIdentityService,
} from '@app/api/middleware/ServiceSingletons';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {runAllInOrder} from '@app/api/utils/ConcurrencyUtils';

interface SessionRevocationDependencies {
	users: UserRepository;
	gateway: IGatewayService;
}

interface SessionRevocationTarget {
	sessionIdHash: Buffer;
	encodedIdHash: string;
}

export async function revokeAppGrants(userId: UserID): Promise<void> {
	const oauth2Tokens = getOAuth2TokenRepository();
	await runAllInOrder(
		[
			() => oauth2Tokens.deleteAllRefreshTokensForUser(userId),
			() => oauth2Tokens.deleteAllAccessTokensForUser(userId),
			() => getAdminApiKeyService().revokeAllKeysForUser(userId),
		],
		'Failed to revoke app grants',
	);
}

export async function revokeAuthSessions(
	{users, gateway}: SessionRevocationDependencies,
	userId: UserID,
	targets: ReadonlyArray<SessionRevocationTarget>,
): Promise<void> {
	const sessionIdHashes = targets.map((target) => target.encodedIdHash);
	const steps: Array<() => Promise<unknown>> = [
		() => users.deletePushSubscriptionsForAuthSessions(userId, sessionIdHashes, {deleteUnboundSubscriptions: true}),
		() =>
			users.deleteAuthSessions(
				userId,
				targets.map((target) => target.sessionIdHash),
			),
		() =>
			getVoiceIdentityService().deleteForAuthSessions(
				userId,
				targets.map((target) => target.sessionIdHash),
			),
	];
	if (targets.length > 0) {
		steps.push(() => gateway.terminateSession({userId, sessionIdHashes}));
	}
	await runAllInOrder(steps, 'Failed to revoke auth sessions');
}

export async function revokeAllAuthSessions(
	{users, gateway}: SessionRevocationDependencies,
	userId: UserID,
	exceptSessionIdHash?: Buffer,
): Promise<number> {
	const sessionIdHashes = new Set(
		(await users.listAuthSessions(userId))
			.filter((session) => !exceptSessionIdHash?.equals(session.sessionIdHash))
			.map((session) => session.sessionIdHash.toString('base64url')),
	);
	await runAllInOrder(
		[
			() => users.deleteAllPushSubscriptions(userId),
			() =>
				users.deleteAllAuthSessions(userId, {
					exceptSessionIdHash,
					onDelete: (deleted) => {
						for (const sessionIdHash of deleted) sessionIdHashes.add(sessionIdHash.toString('base64url'));
					},
				}),
			() =>
				exceptSessionIdHash
					? getVoiceIdentityService().deleteForAuthSessions(
							userId,
							[...sessionIdHashes].map((sessionIdHash) => Buffer.from(sessionIdHash, 'base64url')),
						)
					: getVoiceIdentityService().deleteAllForUser(userId),
			async () => {
				if (sessionIdHashes.size > 0) {
					await gateway.terminateSession({userId, sessionIdHashes: [...sessionIdHashes]});
				}
			},
		],
		'Failed to revoke auth sessions',
	);
	return sessionIdHashes.size;
}
