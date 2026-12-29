// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {Db, type DbOp} from '@app/api/database/CassandraTypes';
import {EMPTY_USER_ROW, type UserRow} from '@app/api/database/types/UserTypes';
import {emitProductEvent} from '@app/api/infrastructure/events/ProductEvents';
import {Logger} from '@app/api/Logger';
import {User} from '@app/api/models/User';
import {
	UserDataRepository,
	type UserDeletionTransition,
} from '@app/api/user/repositories/account/crud/UserDataRepository';
import {
	type EmailClaimReservation,
	UserEmailOwnershipRepository,
} from '@app/api/user/repositories/account/crud/UserEmailOwnershipRepository';
import {UserIndexRepository} from '@app/api/user/repositories/account/crud/UserIndexRepository';
import {UserSearchRepository} from '@app/api/user/repositories/account/crud/UserSearchRepository';
import {isUnderLegalHold} from '@app/api/user/UserHelpers';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {ConflictError} from '@fluxer/errors/src/domains/core/ConflictError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export interface UserDeletionScheduleUpdate {
	pending_deletion_at: Date | null;
	flags?: bigint;
	deletion_reason_code?: number | null;
	deletion_public_reason?: string | null;
	deletion_audit_log_reason?: string | null;
	deletion_scheduled_by?: UserID | null;
	deletion_scheduled_at?: Date | null;
	temp_banned_until?: Date | null;
	enforcement_decision_id?: bigint | null;
	first_refund_at?: Date | null;
	pending_bulk_message_deletion_at?: Date | null;
	pending_bulk_message_deletion_channel_count?: number | null;
	pending_bulk_message_deletion_message_count?: number | null;
}

const USER_FLAGS_WRITE_ATTEMPTS = 3;
const CREDENTIAL_OVERRIDE_ATTEMPTS = 10;

function emitPremiumChanged(previous: UserRow | null, updated: UserRow): void {
	const before = previous?.premium_type ?? 0;
	const after = updated.premium_type ?? 0;
	if (before === after) return;
	emitProductEvent('premium.changed', {
		user_id: updated.user_id.toString(),
		premium_type: after,
		premium_type_before: before,
	});
}

export class UserAccountRepository {
	private dataRepo: UserDataRepository;
	private emailOwnershipRepo: UserEmailOwnershipRepository;
	private indexRepo: UserIndexRepository;
	private searchRepo: UserSearchRepository;

	constructor(kv: IKVProvider) {
		this.dataRepo = new UserDataRepository();
		this.emailOwnershipRepo = new UserEmailOwnershipRepository((userId: UserID) => this.findUnique(userId), kv);
		this.indexRepo = new UserIndexRepository();
		this.searchRepo = new UserSearchRepository();
	}

	async create(data: UserRow): Promise<User> {
		return this.upsert(data);
	}

	async findUnique(userId: UserID): Promise<User | null> {
		return this.dataRepo.findUnique(userId);
	}

	async findUniqueAssert(userId: UserID): Promise<User> {
		return this.dataRepo.findUniqueAssert(userId);
	}

	async scanAllUsersPage(
		limit: number,
		pageState?: string | null,
	): Promise<{
		users: Array<User>;
		pageState: string | null;
	}> {
		return this.dataRepo.scanAllUsersPage(limit, pageState);
	}

	async listUsers(userIds: Array<UserID>): Promise<Array<User>> {
		return this.dataRepo.listUsers(userIds);
	}

	async removeStoredSyntheticUser(userId: UserID): Promise<UserRow | null> {
		const row = await this.dataRepo.removeStoredSyntheticRow(userId);
		if (!row) return null;
		await this.indexRepo.syncIndices({...EMPTY_USER_ROW, user_id: userId}, row);
		if (row.email) await this.emailOwnershipRepo.releaseEmail(row.email, userId);
		this.searchRepo.updateUser(new User(row));
		return row;
	}

	async upsert(data: UserRow, oldData?: UserRow | null): Promise<User> {
		const userId = data.user_id;
		if (oldData === undefined) {
			oldData = (await this.findUnique(userId))?.toRow() ?? null;
		}
		const claimedNewEmail = this.didEmailChange(oldData, data);
		let emailClaim: EmailClaimReservation | null = null;
		if (claimedNewEmail && data.email) {
			emailClaim = await this.emailOwnershipRepo.claimEmail(data.email, userId);
		}
		let dataCommitted = false;
		try {
			const result = await this.dataRepo.upsertUserRow(data, oldData);
			if (result.finalVersion === null) {
				throw new Error(`Failed to update user ${userId} after max retries due to concurrent updates`);
			}
			dataCommitted = true;
			const updatedData = result.updatedData;
			const previousData = result.previousData;
			const updatedUser = new User(updatedData);
			await this.finalizeEmailClaimOrRevert(emailClaim, userId, previousData);
			await this.releasePreviousEmailIfChanged(previousData, updatedData);
			await this.indexRepo.syncIndices(updatedData, previousData);
			this.searchRepo.indexUser(updatedUser);
			return updatedUser;
		} catch (error) {
			if (!dataCommitted && emailClaim) {
				await this.emailOwnershipRepo.abortEmailClaim(emailClaim).catch((abortError: unknown) => {
					Logger.warn(
						{userId: userId.toString(), abortError},
						'Failed to abort the email claim of a user write that did not commit',
					);
				});
			}
			throw error;
		}
	}

	async patchUpsert(userId: UserID, patchData: Partial<UserRow>, oldData?: UserRow | null): Promise<User> {
		return this.patchAccount(userId, patchData, oldData);
	}

	async patchCredentials(user: User, patchData: Partial<UserRow>): Promise<User> {
		const row = user.toRow();
		return this.patchAccount(user.id, patchData, row, undefined, {
			username: row.username,
			password_hash: row.password_hash,
			password_last_changed_at: row.password_last_changed_at,
			email: row.email,
		});
	}

	async overrideCredentials(user: User, patchData: Partial<UserRow>): Promise<User> {
		let current = user;
		for (let attempt = 1; ; attempt++) {
			try {
				return await this.patchCredentials(current, patchData);
			} catch (error) {
				if (!(error instanceof ConflictError) || attempt === CREDENTIAL_OVERRIDE_ATTEMPTS) throw error;
				current = await this.findUniqueAssert(user.id);
			}
		}
	}

	async compareAndSetFlags(user: User, flags: bigint): Promise<User | null> {
		const result = await this.dataRepo.compareAndSetFlags(user, flags);
		if (!result) return null;
		const updatedUser = new User(result.updatedData);
		this.searchRepo.updateUser(updatedUser);
		return updatedUser;
	}

	async compareAndClearSuspension(user: User, flags: bigint): Promise<User | null> {
		const result = await this.dataRepo.compareAndClearSuspension(user, flags);
		if (!result) return null;
		const updatedUser = new User(result.updatedData);
		this.searchRepo.updateUser(updatedUser);
		return updatedUser;
	}

	async updateFlags(userId: UserID, mutate: (flags: bigint) => bigint): Promise<User | null> {
		for (let attempt = 0; attempt < USER_FLAGS_WRITE_ATTEMPTS; attempt++) {
			const user = await this.findUnique(userId);
			if (!user) return null;
			const next = mutate(user.flags);
			if (next === user.flags) return user;
			const updated = await this.compareAndSetFlags(user, next);
			if (updated) return updated;
		}
		throw new Error(`User ${userId} flags kept changing during update`);
	}

	async updateDeletionSchedule(user: User, patch: UserDeletionScheduleUpdate): Promise<User> {
		return this.patchAccount(
			user.id,
			{
				...patch,
				deletion_scheduled_by: patch.deletion_scheduled_by ?? null,
				deletion_scheduled_at: patch.deletion_scheduled_at ?? null,
			},
			user.toRow(),
			'schedule',
		);
	}

	async startDeletion(userId: UserID, pendingDeletionAt: Date): Promise<User | null> {
		return this.dataRepo.startDeletion(userId, pendingDeletionAt);
	}

	async anonymizeForDeletion(user: User, patch: Partial<UserRow>): Promise<User> {
		if (isUnderLegalHold(user)) {
			throw new Error(`User ${user.id} is under legal hold and can't be anonymised`);
		}
		return this.patchAccount(user.id, patch, user.toRow(), 'anonymise');
	}

	async completeDeletion(user: User): Promise<void> {
		const {updatedData} = await this.dataRepo.patchDeletion(user, {pending_deletion_at: Db.clear()}, 'complete');
		this.searchRepo.updateUser(new User(updatedData));
	}

	private async patchAccount(
		userId: UserID,
		patchData: Partial<UserRow>,
		oldData?: UserRow | null,
		deletionTransition?: UserDeletionTransition,
		expected?: Partial<UserRow>,
	): Promise<User> {
		if (!oldData) {
			const existingUser = await this.findUniqueAssert(userId);
			oldData = existingUser.toRow();
		}
		const userPatch: Record<string, DbOp<unknown>> = {};
		for (const [key, value] of Object.entries(patchData)) {
			if (key === 'user_id' || value === undefined) continue;
			if (value !== null) {
				userPatch[key] = Db.set(value);
				continue;
			}
			if (oldData[key as keyof UserRow] != null) {
				userPatch[key] = Db.clear();
			}
		}
		const nextEmail = typeof patchData.email === 'string' ? patchData.email : null;
		const claimedNewEmail = nextEmail !== null && this.didEmailChange(oldData, {email: nextEmail});
		let emailClaim: EmailClaimReservation | null = null;
		if (claimedNewEmail && nextEmail) {
			emailClaim = await this.emailOwnershipRepo.claimEmail(nextEmail, userId);
		}
		let dataCommitted = false;
		try {
			const result = deletionTransition
				? await this.dataRepo.patchDeletion(new User(oldData), userPatch, deletionTransition)
				: await this.dataRepo.patchUser(userId, userPatch, oldData, expected);
			if (result.finalVersion === null) {
				throw new Error(`Failed to update user ${userId} due to concurrent modification`);
			}
			dataCommitted = true;
			const updatedData = result.updatedData;
			const previousData = result.previousData;
			const updatedUser = new User(updatedData);
			await this.finalizeEmailClaimOrRevert(emailClaim, userId, previousData);
			await this.releasePreviousEmailIfChanged(previousData, updatedData);
			if (deletionTransition !== 'anonymise') {
				await this.indexRepo.syncIndices(
					updatedData,
					previousData,
					new Set(Object.keys(userPatch) as Array<keyof UserRow>),
				);
			}
			this.searchRepo.updateUser(updatedUser);
			emitPremiumChanged(previousData, updatedData);
			return updatedUser;
		} catch (error) {
			if (!dataCommitted && emailClaim) {
				await this.emailOwnershipRepo.abortEmailClaim(emailClaim);
			}
			throw error;
		}
	}

	private async finalizeEmailClaimOrRevert(
		emailClaim: EmailClaimReservation | null,
		userId: UserID,
		previousData: UserRow | null,
	): Promise<void> {
		if (await this.emailOwnershipRepo.finalizeEmailClaim(emailClaim)) return;
		await this.dataRepo.patchUser(userId, {email: previousData?.email ? Db.set(previousData.email) : Db.clear()});
		throw InputValidationError.fromCode('email', ValidationErrorCodes.EMAIL_ALREADY_IN_USE);
	}

	async deleteUserSecondaryIndices(userId: UserID): Promise<void> {
		const user = await this.findUnique(userId);
		if (!user) return;
		await this.indexRepo.deleteIndices(
			userId,
			user.username,
			user.discriminator,
			user.email,
			user.stripeCustomerId,
			user.stripeSubscriptionId,
			user.lastActiveIp,
			user.acls,
		);
	}

	async updateLastActiveAt(params: {userId: UserID; lastActiveAt: Date; lastActiveIp?: string}): Promise<void> {
		const activityUpdate = await this.dataRepo.updateLastActiveAt(params);
		if (activityUpdate && !activityUpdate.isBot && params.lastActiveIp !== undefined) {
			await this.indexRepo.updateLastActiveIpIndex(
				params.userId,
				activityUpdate.updatedData.last_active_ip ?? params.lastActiveIp,
				activityUpdate.updatedData.last_active_at ?? params.lastActiveAt,
				activityUpdate.previousData.last_active_ip,
				activityUpdate.flags,
			);
		}
	}

	async getActivityTracking(userId: UserID): Promise<{
		last_active_at: Date | null;
		last_active_ip: string | null;
	} | null> {
		return this.dataRepo.getActivityTracking(userId);
	}

	async updateSubscriptionStatus(
		userId: UserID,
		updates: {
			premiumWillCancel: boolean;
			computedPremiumUntil: Date | null;
			periodStart: Date | null;
		},
	): Promise<{
		finalVersion: number | null;
	}> {
		return this.dataRepo.updateSubscriptionStatus(userId, updates);
	}

	private didEmailChange(oldData: Pick<UserRow, 'email'> | null | undefined, newData: Pick<UserRow, 'email'>): boolean {
		return oldData?.email?.toLowerCase() !== newData.email?.toLowerCase();
	}

	private async releasePreviousEmailIfChanged(oldData: UserRow | null, newData: UserRow): Promise<void> {
		if (!oldData?.email) {
			return;
		}
		if (oldData.email.toLowerCase() === newData.email?.toLowerCase()) {
			return;
		}
		await this.emailOwnershipRepo.releaseEmail(oldData.email, oldData.user_id);
	}
}
