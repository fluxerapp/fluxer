// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {usesUniqueUsernames, usesUsernameSignIn} from '@app/api/instance/AccountIdentityModeCache';
import {getInstanceProductName} from '@app/api/instance/ProductName';
import {Logger} from '@app/api/Logger';
import {getKVClient} from '@app/api/middleware/ServiceRegistry';
import type {User} from '@app/api/models/User';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {USERNAME_MODE_DISCRIMINATOR} from '@app/api/user/UserTag';
import {randomUsernameVariant, withNumericSuffix} from '@app/api/utils/UsernameSuggestionUtils';
import {DELETED_USER_USERNAME, UserFlags} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import {ms} from 'itty-time';

type UsernameLookup = Pick<UserRepository, 'findUsersByUsername'>;
type LoginHandleLookup = Pick<UserRepository, 'findUsersByUsername' | 'findUnique'>;

interface UniqueUsernameDeps {
	users: UsernameLookup;
	cache: ICacheService;
}

export interface UsernameReservation {
	readonly username: string;
	release(): Promise<void>;
}

export interface ParsedLoginHandle {
	username: string;
	discriminator: number | null;
}

const RESERVATION_TTL_SECONDS = 15;
const RESERVATION_WAIT_MS = ms('5 seconds');
const RESERVATION_RETRY_MS = 50;
const DERIVE_ATTEMPTS = 20;
const LOGIN_HANDLE_REGEX = /^([a-zA-Z0-9_]{1,32})(?:#(\d{1,4}))?$/;
const UNTAGGED_EXTRA_CANDIDATES = 5;

function usernameTakenError(): InputValidationError {
	return InputValidationError.fromCode('username', ValidationErrorCodes.USERNAME_ALREADY_TAKEN);
}

export function isUsernameTakenError(error: unknown): boolean {
	return (
		error instanceof InputValidationError &&
		(error.getLocalizedErrors()?.some(({code}) => code === ValidationErrorCodes.USERNAME_ALREADY_TAKEN) ?? false)
	);
}

export function assertNoDiscriminatorChange(requested: number | undefined, current: number): void {
	if (requested === undefined || requested === current || requested === USERNAME_MODE_DISCRIMINATOR) return;
	throw InputValidationError.fromCode('discriminator', ValidationErrorCodes.DISCRIMINATOR_NOT_SUPPORTED_ON_INSTANCE);
}

export function parseLoginHandle(input: string): ParsedLoginHandle | null {
	const match = LOGIN_HANDLE_REGEX.exec(input.trim());
	if (!match) return null;
	return {
		username: match[1]!,
		discriminator: match[2] === undefined ? null : Number.parseInt(match[2], 10),
	};
}

export function isPerson(user: User): boolean {
	return !user.isBot && (user.flags & UserFlags.DELETED) === 0n;
}

export async function findUsernameHolders(users: UsernameLookup, username: string): Promise<Array<User>> {
	const usernameLower = username.toLowerCase();
	const holders = new Map<UserID, User>();
	for (const user of await users.findUsersByUsername(username)) {
		if (user.username.toLowerCase() === usernameLower) holders.set(user.id, user);
	}
	return [...holders.values()];
}

export async function findPeopleByUsername(users: UsernameLookup, username: string): Promise<Array<User>> {
	return (await findUsernameHolders(users, username)).filter(isPerson);
}

function untaggedUsername(username: string, discriminator: number): string {
	return withNumericSuffix(username, discriminator.toString().padStart(4, '0'));
}

export function untaggedCandidates(username: string, discriminator: number): Array<string> {
	const padded = discriminator.toString().padStart(4, '0');
	return [
		untaggedUsername(username, discriminator),
		...Array.from({length: UNTAGGED_EXTRA_CANDIDATES}, (_, index) =>
			withNumericSuffix(username, `${padded}${index + 1}`),
		),
	];
}

export function bareNameHolderKey(username: string): string {
	return `tag_style_migration:bare:${username.toLowerCase()}`;
}

export function untaggedHolderKey(username: string, discriminator: number): string {
	return `tag_style_migration:untagged:${username.toLowerCase()}#${discriminator}`;
}

async function findUntaggedHolder(users: LoginHandleLookup, username: string, discriminator: number) {
	const holderId = await getKVClient().get(untaggedHolderKey(username, discriminator));
	if (holderId === null || !/^\d+$/.test(holderId)) return null;
	const holder = await users.findUnique(createUserID(BigInt(holderId)));
	return holder && isPerson(holder) && holder.discriminator === USERNAME_MODE_DISCRIMINATOR ? holder : null;
}

async function findBareNameHolder(matches: ReadonlyArray<User>, username: string): Promise<User | null> {
	const holderId = await getKVClient().get(bareNameHolderKey(username));
	return matches.find((user) => user.id.toString() === holderId) ?? null;
}

export async function findPersonByLoginHandle(
	users: LoginHandleLookup,
	handle: ParsedLoginHandle,
): Promise<User | null> {
	const people = await findPeopleByUsername(users, handle.username);
	const matches =
		handle.discriminator === null ? people : people.filter((user) => user.discriminator === handle.discriminator);
	if (matches.length === 1) return matches[0]!;
	if (matches.length > 1) {
		if (handle.discriminator !== null || !usesUsernameSignIn()) return null;
		const holder = await findBareNameHolder(matches, handle.username);
		if (holder) return holder;
		const untagged = matches.filter((user) => user.discriminator === USERNAME_MODE_DISCRIMINATOR);
		return untagged.length === 1 ? untagged[0]! : null;
	}
	if (handle.discriminator === null || !usesUniqueUsernames()) return null;
	const untaggedHolder = await findUntaggedHolder(users, handle.username, handle.discriminator);
	if (untaggedHolder) return untaggedHolder;
	const untagged = people.filter((user) => user.discriminator === USERNAME_MODE_DISCRIMINATOR);
	return untagged.length === 1 ? untagged[0]! : null;
}

export function isReservedUsername(username: string): boolean {
	const usernameLower = username.toLowerCase();
	return (
		usernameLower === DELETED_USER_USERNAME.toLowerCase() || usernameLower === getInstanceProductName().toLowerCase()
	);
}

export async function isUsernameTaken(
	users: UsernameLookup,
	username: string,
	exceptUserId?: UserID,
): Promise<boolean> {
	if (isReservedUsername(username)) return true;
	const holders = await findUsernameHolders(users, username);
	return holders.some(
		(user) => user.id !== exceptUserId && (isPerson(user) || user.discriminator === USERNAME_MODE_DISCRIMINATOR),
	);
}

async function acquireReservationLock(cache: ICacheService, key: string): Promise<string | null> {
	const deadline = Date.now() + RESERVATION_WAIT_MS;
	while (Date.now() < deadline) {
		const token = await cache.acquireLock(key, RESERVATION_TTL_SECONDS);
		if (token) return token;
		await new Promise((resolve) => setTimeout(resolve, RESERVATION_RETRY_MS));
	}
	return null;
}

function holdLock(cache: ICacheService, key: string, token: string): () => Promise<void> {
	const keepAlive = setInterval(
		() => {
			cache.extendLock(key, token, RESERVATION_TTL_SECONDS).catch(() => {});
		},
		(RESERVATION_TTL_SECONDS * 1000) / 3,
	);
	return async () => {
		clearInterval(keepAlive);
		await cache.releaseLock(key, token).catch((error: unknown) => {
			Logger.warn({key, error}, 'Failed to release a username lock');
		});
	};
}

export async function lockUsername(cache: ICacheService, username: string): Promise<UsernameReservation> {
	const key = `unique-username:${username.toLowerCase()}`;
	const token = await acquireReservationLock(cache, key);
	if (!token) throw usernameTakenError();
	return {username, release: holdLock(cache, key, token)};
}

export async function lockUserTag(cache: ICacheService, userId: UserID): Promise<() => Promise<void>> {
	const key = `user-tag:${userId.toString()}`;
	const token = await acquireReservationLock(cache, key);
	if (!token) throw new Error('Could not lock the username of this account');
	return holdLock(cache, key, token);
}

export async function reserveUsername(
	deps: UniqueUsernameDeps,
	username: string,
	exceptUserId?: UserID,
): Promise<UsernameReservation> {
	const reservation = await lockUsername(deps.cache, username);
	try {
		if (await isUsernameTaken(deps.users, username, exceptUserId)) throw usernameTakenError();
	} catch (error) {
		await reservation.release();
		throw error;
	}
	return reservation;
}

export async function reserveDerivedUsername(
	deps: UniqueUsernameDeps,
	base: string,
	exceptUserId?: UserID,
): Promise<UsernameReservation> {
	for (let attempt = 0; attempt < DERIVE_ATTEMPTS; attempt++) {
		const candidate = attempt === 0 ? base : randomUsernameVariant(base);
		if (await isUsernameTaken(deps.users, candidate, exceptUserId)) continue;
		try {
			return await reserveUsername(deps, candidate, exceptUserId);
		} catch (error) {
			if (!isUsernameTakenError(error)) throw error;
		}
	}
	throw usernameTakenError();
}

export async function deriveAvailableUsername(users: UsernameLookup, base: string): Promise<string> {
	for (let attempt = 0; attempt < DERIVE_ATTEMPTS; attempt++) {
		const candidate = attempt === 0 ? base : randomUsernameVariant(base);
		if (!(await isUsernameTaken(users, candidate))) return candidate;
	}
	throw usernameTakenError();
}
