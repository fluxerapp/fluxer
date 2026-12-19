// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import {createApiContext} from '@app/api/CreateApiContext';
import type {User} from '@app/api/models/User';
import {trySendSystemDm} from '@app/api/user/services/SystemDmMessage';
import {UserChannelService} from '@app/api/user/services/UserChannelService';
import {
	bareNameHolderKey,
	findPeopleByUsername,
	findUsernameHolders,
	isPerson,
	isReservedUsername,
	isUsernameTakenError,
	lockUsername,
	lockUserTag,
	reserveDerivedUsername,
	reserveUsername,
	type UsernameReservation,
	untaggedCandidates,
	untaggedHolderKey,
} from '@app/api/user/UniqueUsernames';
import {announceAppliedUserTag, type UserRenameDeps, writeUserTag} from '@app/api/user/UserRename';
import {formatUserTag, USERNAME_MODE_DISCRIMINATOR} from '@app/api/user/UserTag';
import {allSettledWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {TagStyles} from '@fluxer/constants/src/AccountIdentityConstants';
import {DELETED_USER_USERNAME} from '@fluxer/constants/src/UserConstants';
import {JobCancelledError, type WorkerTaskHelpers, type WorkerTaskResult} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const PAGE_SIZE = 100;
const USER_CONCURRENCY = 4;
const MAX_PASSES = 3;
const MAX_SAMPLES = 20;
const MAX_FAILED_IDS = 50;
const SCAN_STATE_TTL_SECONDS = 7 * 24 * 60 * 60;

const TargetTagStyleSchema = z.enum([TagStyles.NONE, TagStyles.RANDOM]);

const PayloadSchema = z.discriminatedUnion('dry_run', [
	z.object({dry_run: z.literal(true), to: TargetTagStyleSchema}),
	z.object({
		dry_run: z.literal(false),
		to: TargetTagStyleSchema,
		migration_id: z.string(),
		admin_user_id: z.string().regex(/^\d+$/),
		expected_total: z.number().int().nonnegative().nullable(),
	}),
]);

type TargetTagStyle = z.infer<typeof TargetTagStyleSchema>;
type Payload = Extract<z.infer<typeof PayloadSchema>, {dry_run: false}>;

type Outcome = 'changed' | 'renamed' | 'skipped';

interface AppliedTag {
	before: User;
	after: User;
}

interface Sample {
	user_id: string;
	from: string;
	to: string | null;
}

interface MigrationRun {
	payload: Payload;
	helpers: WorkerTaskHelpers;
	renameDeps: UserRenameDeps;
	notify: (user: User, content: string) => Promise<void>;
}

function formatCount(count: number): string {
	return count.toLocaleString('en-GB');
}

function nameKey(username: string): string {
	return username.toLowerCase();
}

function keeperOf(username: string, holders: ReadonlyArray<User>): User | null {
	const zeroHolder = holders.find((user) => user.discriminator === USERNAME_MODE_DISCRIMINATOR);
	if (zeroHolder) return isPerson(zeroHolder) ? zeroHolder : null;
	const people = holders.filter(isPerson);
	if (isReservedUsername(username) || people.length === 0) return null;
	return people.reduce((oldest, user) => (user.id < oldest.id ? user : oldest));
}

function holdsTag(user: User | null, scanned: User): user is User {
	return (
		user !== null &&
		!user.isBot &&
		isPerson(user) === isPerson(scanned) &&
		nameKey(user.username) === nameKey(scanned.username) &&
		user.discriminator === scanned.discriminator
	);
}

function isInTargetForm(user: User, to: TargetTagStyle): boolean {
	return to === TagStyles.NONE
		? user.discriminator === USERNAME_MODE_DISCRIMINATOR
		: user.discriminator !== USERNAME_MODE_DISCRIMINATOR;
}

function needsChange(user: User, to: TargetTagStyle): boolean {
	if (user.isBot || isInTargetForm(user, to)) return false;
	return isPerson(user) || user.username !== DELETED_USER_USERNAME;
}

function renamedNotice(oldUsername: string, newUsername: string, reserved: boolean): string {
	const reason = reserved
		? `The username ${oldUsername} is reserved on this instance`
		: `Another account already uses the username ${oldUsername}`;
	return `Usernames on this instance no longer have tags. ${reason}, so yours is now ${newUsername}. You can change it in your account settings. If that does not work yet, try again later, as the change can take a while to finish.`;
}

async function reserveUntaggedName(run: MigrationRun, user: User): Promise<UsernameReservation> {
	const {users, cache} = run.renameDeps.apiContext.services;
	for (const candidate of untaggedCandidates(user.username, user.discriminator)) {
		try {
			return await reserveUsername({users, cache}, candidate, user.id);
		} catch (error) {
			if (!isUsernameTakenError(error)) throw error;
		}
	}
	return await reserveDerivedUsername({users, cache}, user.username, user.id);
}

async function isCurrentMigration(payload: Payload): Promise<boolean> {
	const {tagStyle, migration} = await getWorkerDependencies().instanceConfigRepository.getTagStyleState();
	return migration?.id === payload.migration_id && tagStyle === payload.to;
}

async function rememberSignInHandle(key: string, user: User): Promise<void> {
	await getWorkerDependencies().kvClient.set(key, user.id.toString());
}

function adminChange(run: MigrationRun) {
	return {reason: 'admin_action' as const, actorUserId: createUserID(BigInt(run.payload.admin_user_id))};
}

async function withUserLock<T>(run: MigrationRun, user: User, action: () => Promise<T>): Promise<T> {
	const unlock = await lockUserTag(run.renameDeps.apiContext.services.cache, user.id);
	try {
		return await action();
	} finally {
		await unlock();
	}
}

async function announce(run: MigrationRun, applied: AppliedTag): Promise<void> {
	await announceAppliedUserTag(run.renameDeps, applied.before, applied.after, adminChange(run));
}

async function keepUntaggedName(run: MigrationRun, scanned: User): Promise<Outcome | null> {
	const {users, cache} = run.renameDeps.apiContext.services;
	const nameLock = await lockUsername(cache, scanned.username);
	let kept: AppliedTag | 'skipped' | null;
	try {
		kept = await withUserLock(run, scanned, async () => {
			const current = await users.findUnique(scanned.id);
			if (!holdsTag(current, scanned)) return 'skipped';
			const keeper = keeperOf(current.username, await findUsernameHolders(users, current.username));
			if (keeper?.id !== current.id) return null;
			if (!(await isCurrentMigration(run.payload))) return 'skipped';
			await rememberSignInHandle(untaggedHolderKey(current.username, current.discriminator), current);
			const after = await writeUserTag(run.renameDeps, current, {
				username: current.username,
				discriminator: USERNAME_MODE_DISCRIMINATOR,
			});
			return {before: current, after};
		});
	} finally {
		await nameLock.release();
	}
	if (kept === null || kept === 'skipped') return kept;
	await announce(run, kept);
	return 'changed';
}

async function giveUntaggedName(run: MigrationRun, scanned: User): Promise<Outcome> {
	const {users} = run.renameDeps.apiContext.services;
	const reservation = await reserveUntaggedName(run, scanned);
	let applied: AppliedTag | null;
	try {
		applied = await withUserLock(run, scanned, async () => {
			const current = await users.findUnique(scanned.id);
			if (!holdsTag(current, scanned) || !(await isCurrentMigration(run.payload))) return null;
			await rememberSignInHandle(untaggedHolderKey(current.username, current.discriminator), current);
			const after = await writeUserTag(run.renameDeps, current, {
				username: reservation.username,
				discriminator: USERNAME_MODE_DISCRIMINATOR,
			});
			return {before: current, after};
		});
	} finally {
		await reservation.release();
	}
	if (applied === null) return 'skipped';
	await announce(run, applied);
	const renamed = applied.after;
	if (isPerson(renamed)) {
		await run.notify(renamed, renamedNotice(scanned.username, renamed.username, isReservedUsername(scanned.username)));
	}
	return 'renamed';
}

async function untag(run: MigrationRun, scanned: User): Promise<Outcome> {
	if (isPerson(scanned)) {
		const kept = await keepUntaggedName(run, scanned);
		if (kept !== null) return kept;
	}
	return await giveUntaggedName(run, scanned);
}

async function tag(run: MigrationRun, scanned: User): Promise<Outcome> {
	const {users} = run.renameDeps.apiContext.services;
	const result = await run.renameDeps.discriminatorService.generateDiscriminator({
		username: scanned.username,
		user: scanned,
	});
	if (!result.available || result.discriminator === -1) {
		throw new Error('No free tag is left for this username');
	}
	const applied = await withUserLock(run, scanned, async () => {
		const current = await users.findUnique(scanned.id);
		if (!holdsTag(current, scanned) || !(await isCurrentMigration(run.payload))) return null;
		if (isPerson(current)) await rememberSignInHandle(bareNameHolderKey(current.username), current);
		const after = await writeUserTag(run.renameDeps, current, {
			username: current.username,
			discriminator: result.discriminator,
		});
		return {before: current, after};
	});
	if (applied === null) return 'skipped';
	await announce(run, applied);
	return 'changed';
}

const ScanStateSchema = z.object({
	page_state: z.string(),
	pass: z.number().int().positive(),
	checked: z.number().int().nonnegative(),
});

type ScanState = z.infer<typeof ScanStateSchema>;

function scanStateKey(helpers: WorkerTaskHelpers): string {
	return `tag_style_migration:scan:${helpers.jobId}`;
}

async function readScanState(helpers: WorkerTaskHelpers): Promise<ScanState | null> {
	const raw = await getWorkerDependencies().kvClient.get(scanStateKey(helpers));
	if (raw === null) return null;
	const parsed = ScanStateSchema.safeParse(JSON.parse(raw));
	return parsed.success ? parsed.data : null;
}

async function* scanUserPages(
	helpers: WorkerTaskHelpers,
	startPageState: string | null,
	saveState: ((pageState: string) => ScanState) | null,
): AsyncGenerator<Array<User>> {
	const {userRepository, kvClient} = getWorkerDependencies();
	let pageState = startPageState;
	do {
		const page = await userRepository.scanAllUsersPage(PAGE_SIZE, pageState);
		yield page.users;
		pageState = page.pageState;
		if (saveState && pageState !== null) {
			await kvClient.setex(scanStateKey(helpers), SCAN_STATE_TTL_SECONDS, JSON.stringify(saveState(pageState)));
		}
	} while (pageState !== null);
	if (saveState) await kvClient.del(scanStateKey(helpers));
}

async function assertNotCancelled(helpers: WorkerTaskHelpers): Promise<void> {
	if (await helpers.shouldCancel()) throw new JobCancelledError();
}

async function firstFreeUntaggedName(user: User): Promise<string | null> {
	const {userRepository} = getWorkerDependencies();
	for (const candidate of untaggedCandidates(user.username, user.discriminator)) {
		if ((await findPeopleByUsername(userRepository, candidate)).length === 0) return candidate;
	}
	return null;
}

async function preview(to: TargetTagStyle, helpers: WorkerTaskHelpers): Promise<WorkerTaskResult> {
	const {userRepository} = getWorkerDependencies();
	const counts = {
		checked: 0,
		bots_skipped: 0,
		deleted_skipped: 0,
		already_done: 0,
		to_change: 0,
		keepers: 0,
		renamed: 0,
		deleted_renamed: 0,
	};
	const sharedNames = new Set<string>();
	let largestGroup = 0;
	const samples: Array<Sample> = [];
	for await (const page of scanUserPages(helpers, null, null)) {
		await assertNotCancelled(helpers);
		for (const user of page) {
			counts.checked += 1;
			if (user.isBot) {
				counts.bots_skipped += 1;
				continue;
			}
			if (!needsChange(user, to)) {
				if (isPerson(user)) counts.already_done += 1;
				else counts.deleted_skipped += 1;
				continue;
			}
			counts.to_change += 1;
			if (!isPerson(user)) {
				counts.deleted_renamed += 1;
				continue;
			}
			if (to === TagStyles.RANDOM) {
				if (samples.length < MAX_SAMPLES) samples.push({user_id: user.id.toString(), from: user.username, to: null});
				continue;
			}
			const holders = await findUsernameHolders(userRepository, user.username);
			const people = holders.filter(isPerson);
			if (people.length > 1) sharedNames.add(nameKey(user.username));
			largestGroup = Math.max(largestGroup, people.length);
			if (keeperOf(user.username, holders)?.id === user.id) {
				counts.keepers += 1;
				if (samples.length < MAX_SAMPLES) {
					samples.push({user_id: user.id.toString(), from: formatUserTag(user), to: user.username});
				}
				continue;
			}
			counts.renamed += 1;
			if (samples.length < MAX_SAMPLES) {
				samples.push({
					user_id: user.id.toString(),
					from: formatUserTag(user),
					to: await firstFreeUntaggedName(user),
				});
			}
		}
		await helpers.reportProgress(
			counts.checked,
			null,
			`${formatCount(counts.checked)} checked, ${formatCount(counts.to_change)} to change`,
		);
	}
	await helpers.reportProgress(
		counts.checked,
		counts.checked,
		`${formatCount(counts.checked)} checked, ${formatCount(counts.to_change)} to change`,
	);
	return {
		dry_run: true,
		to,
		...counts,
		shared_names: sharedNames.size,
		largest_group: largestGroup,
		samples,
		estimated: to === TagStyles.NONE,
	};
}

async function refreshPendingRegistrations(): Promise<void> {
	const {instanceConfigRepository, userRepository} = getWorkerDependencies();
	const pending = await instanceConfigRepository.getPendingRegistrations();
	if (pending.length === 0) return;
	const users = await userRepository.listUsers(pending.map((entry) => createUserID(BigInt(entry.user_id))));
	await instanceConfigRepository.updatePendingRegistrationTags(
		new Map(users.map((user) => [user.id.toString(), {username: user.username, discriminator: user.discriminator}])),
	);
}

function createRun(payload: Payload, helpers: WorkerTaskHelpers): MigrationRun {
	const deps = getWorkerDependencies();
	const apiContext = createApiContext();
	const systemDm = {
		channelService: deps.channelService,
		userCacheService: deps.userCacheService,
		userChannelService: new UserChannelService(
			deps.userRepository,
			deps.channelService,
			deps.channelRepository,
			deps.gatewayService,
			deps.snowflakeService,
			deps.userPermissionUtils,
			deps.limitConfigService,
		),
	};
	return {
		payload,
		helpers,
		renameDeps: {
			apiContext,
			discriminatorService: deps.discriminatorService,
			guildRepository: deps.guildRepository,
			userUpdateDeps: {
				userCacheService: deps.userCacheService,
				gatewayService: deps.gatewayService,
				userRepository: deps.userRepository,
				guildRepository: deps.guildRepository,
			},
		},
		notify: async (user, content) => {
			await trySendSystemDm(systemDm, deps.userRepository, user.id, content);
		},
	};
}

export async function migrateTagStyle(rawPayload: unknown, helpers: WorkerTaskHelpers): Promise<WorkerTaskResult> {
	const payload = PayloadSchema.parse(rawPayload);
	if (payload.dry_run) return await preview(payload.to, helpers);
	const run = createRun(payload, helpers);
	const changes = {changed: 0, renamed: 0};
	let pass = {checked: 0, bots_skipped: 0, deleted_skipped: 0, failed: 0};
	let failedUserIds = new Set<string>();
	let saved = await readScanState(helpers);
	let passes = saved?.pass ?? 0;
	const maxPasses = MAX_PASSES + (saved === null ? 0 : 1);
	let previousPassChangedNobody = false;
	let finished = false;
	while ((saved !== null || passes < maxPasses) && !finished) {
		if (!(await isCurrentMigration(payload))) {
			helpers.logger.info('A newer tag style change replaced this one, stopping');
			await refreshPendingRegistrations();
			return {superseded: true, ...changes, passes};
		}
		const resumed = saved !== null;
		if (!resumed) passes += 1;
		const passNumber = passes;
		pass = {checked: saved?.checked ?? 0, bots_skipped: 0, deleted_skipped: 0, failed: 0};
		failedUserIds = new Set<string>();
		const changedBefore = changes.changed + changes.renamed;
		const saveState = (pageState: string): ScanState => ({
			page_state: pageState,
			pass: passNumber,
			checked: pass.checked,
		});
		for await (const page of scanUserPages(helpers, saved?.page_state ?? null, saveState)) {
			await assertNotCancelled(helpers);
			if (!(await isCurrentMigration(payload))) {
				helpers.logger.info('A newer tag style change replaced this one, stopping');
				await refreshPendingRegistrations();
				return {superseded: true, ...changes, passes};
			}
			const toChange = page.filter((user) => {
				pass.checked += 1;
				const change = needsChange(user, payload.to);
				if (user.isBot) pass.bots_skipped += 1;
				else if (!change && !isPerson(user)) pass.deleted_skipped += 1;
				return change;
			});
			const outcomes = await allSettledWithConcurrency(toChange, USER_CONCURRENCY, (user) =>
				payload.to === TagStyles.NONE ? untag(run, user) : tag(run, user),
			);
			outcomes.forEach((outcome, index) => {
				if (outcome.status === 'fulfilled') {
					if (outcome.value === 'changed') changes.changed += 1;
					if (outcome.value === 'renamed') changes.renamed += 1;
					return;
				}
				pass.failed += 1;
				const userId = toChange[index]!.id.toString();
				if (failedUserIds.size < MAX_FAILED_IDS) failedUserIds.add(userId);
				helpers.logger.warn({userId, error: outcome.reason}, 'Could not change the tag of a user');
			});
			const counts = `${formatCount(pass.checked)} checked, ${formatCount(changes.changed + changes.renamed)} changed, ${formatCount(changes.renamed)} renamed`;
			await helpers.reportProgress(
				pass.checked,
				passNumber === 1 ? payload.expected_total : null,
				passNumber === 1 ? counts : `Checking again, pass ${passNumber} of at most ${maxPasses}: ${counts}`,
			);
		}
		saved = null;
		const changedNobody = changes.changed + changes.renamed === changedBefore;
		if (resumed || !changedNobody) await refreshPendingRegistrations();
		if (resumed) continue;
		finished = changedNobody && (pass.failed === 0 || previousPassChangedNobody);
		previousPassChangedNobody = changedNobody;
	}
	const result = {...pass, ...changes, passes, failed_user_ids: [...failedUserIds], finished};
	if (!finished) {
		helpers.logger.warn(result, 'Tag style change did not settle, leaving the migration marker in place');
		return result;
	}
	await getWorkerDependencies().instanceConfigRepository.clearTagStyleMigration(payload.migration_id);
	helpers.logger.info(result, 'Tag style change finished');
	return result;
}
