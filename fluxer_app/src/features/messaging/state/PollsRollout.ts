// SPDX-License-Identifier: AGPL-3.0-or-later

import ExperimentAssignments from '@app/features/experiment/state/ExperimentAssignments';
import Guilds from '@app/features/guild/state/Guilds';
import SessionManager from '@app/features/platform/state/AuthSession';
import {getProtectedLocalStorage} from '@app/features/platform/state/ProtectedWebStorage';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {experimentActiveForUserOrGuild} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE} from '@fluxer/schema/src/domains/experiment/ExperimentSchemas';
import {msg} from '@lingui/core/macro';
import {makeAutoObservable, reaction} from 'mobx';

export const POLLS_UNAVAILABLE_DESCRIPTOR = msg({
	message: "Polls aren't available for your account.",
	comment: 'Shown when the server refuses to send a poll because polls are not turned on for this account.',
});

const POLLS_ROLLOUT_STORAGE_KEY = 'polls_rollout_users';

function readStoredUserIds(): ReadonlySet<string> {
	try {
		const raw = getProtectedLocalStorage()?.getItem(POLLS_ROLLOUT_STORAGE_KEY) ?? null;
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
		if (userIds.size === 0) storage?.removeItem(POLLS_ROLLOUT_STORAGE_KEY);
		else storage?.setItem(POLLS_ROLLOUT_STORAGE_KEY, JSON.stringify([...userIds]));
	} catch {}
}

class PollsRolloutSelector {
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
		const polls = ExperimentAssignments.response.assignments.polls;
		return {userId, enabled: polls?.enabled === true, experimentEnabled: polls?.experiment_enabled === true};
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
			guildFeature: GuildFeatures.POLLS,
		});
	}

	handleUnavailable(): void {
		ExperimentAssignments.refreshNow();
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

const PollsRollout = new PollsRolloutSelector();

export default PollsRollout;
