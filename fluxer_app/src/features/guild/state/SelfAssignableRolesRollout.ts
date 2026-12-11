// SPDX-License-Identifier: AGPL-3.0-or-later

import ExperimentAssignments from '@app/features/experiment/state/ExperimentAssignments';
import Guilds from '@app/features/guild/state/Guilds';
import SessionManager from '@app/features/platform/state/AuthSession';
import {getProtectedLocalStorage} from '@app/features/platform/state/ProtectedWebStorage';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {experimentActiveForUserOrGuild} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE} from '@fluxer/schema/src/domains/experiment/ExperimentSchemas';
import {makeAutoObservable, reaction} from 'mobx';

const SELF_ASSIGNABLE_ROLES_ROLLOUT_STORAGE_KEY = 'self_assignable_roles_rollout_users';

function readStoredUserIds(): ReadonlySet<string> {
	try {
		const raw = getProtectedLocalStorage()?.getItem(SELF_ASSIGNABLE_ROLES_ROLLOUT_STORAGE_KEY) ?? null;
		if (raw === null) return new Set();
		const parsed: unknown = JSON.parse(raw);
		if (!Array.isArray(parsed)) return new Set();
		return new Set(parsed.filter((value): value is string => typeof value === 'string'));
	} catch {
		return new Set();
	}
}

function writeStoredUserIds(userIds: ReadonlySet<string>): void {
	try {
		const storage = getProtectedLocalStorage();
		if (userIds.size === 0) storage?.removeItem(SELF_ASSIGNABLE_ROLES_ROLLOUT_STORAGE_KEY);
		else storage?.setItem(SELF_ASSIGNABLE_ROLES_ROLLOUT_STORAGE_KEY, JSON.stringify([...userIds]));
	} catch {}
}

class SelfAssignableRolesRolloutSelector {
	storedUserIds: ReadonlySet<string> = readStoredUserIds();

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		reaction(
			() => this.assignment,
			(assignment) => {
				if (assignment !== null) this.remember(assignment.userId, assignment.enabled);
			},
		);
	}

	get assignment(): {userId: string; enabled: boolean; experimentEnabled: boolean} | null {
		const userId = SessionManager.userId;
		if (
			!userId ||
			ExperimentAssignments.response === INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE ||
			ExperimentAssignments.ownerId !== userId
		) {
			return null;
		}
		const selfAssignableRoles = ExperimentAssignments.response.assignments.self_assignable_roles;
		return {
			userId,
			enabled: selfAssignableRoles?.enabled === true,
			experimentEnabled: selfAssignableRoles?.experiment_enabled === true,
		};
	}

	get enabled(): boolean {
		const assignment = this.assignment;
		if (assignment !== null) return assignment.enabled;
		const userId = SessionManager.userId;
		return userId ? this.storedUserIds.has(userId) : false;
	}

	isActiveIn(guildId: string | null | undefined): boolean {
		const guild = guildId ? Guilds.getGuild(guildId) : undefined;
		return experimentActiveForUserOrGuild({
			experimentEnabled: this.assignment?.experimentEnabled ?? this.enabled,
			userAssigned: this.enabled,
			guildFeatures: guild?.features,
			guildFeature: GuildFeatures.SELF_ASSIGNABLE_ROLES,
		});
	}

	private remember(userId: string, enabled: boolean): void {
		if (this.storedUserIds.has(userId) === enabled) return;
		const next = new Set(this.storedUserIds);
		if (enabled) next.add(userId);
		else next.delete(userId);
		this.storedUserIds = next;
		writeStoredUserIds(next);
	}
}

const SelfAssignableRolesRollout = new SelfAssignableRolesRolloutSelector();

export default SelfAssignableRolesRollout;
