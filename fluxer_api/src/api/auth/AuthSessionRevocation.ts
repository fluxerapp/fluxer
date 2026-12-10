import type {UserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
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
