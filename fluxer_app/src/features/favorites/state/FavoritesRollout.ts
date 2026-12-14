// SPDX-License-Identifier: AGPL-3.0-or-later

import ExperimentAssignments from '@app/features/experiment/state/ExperimentAssignments';
import {favoritesRolloutKey} from '@app/features/platform/state/AppStorageKeys';
import SessionManager from '@app/features/platform/state/AuthSession';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE} from '@fluxer/schema/src/domains/experiment/ExperimentSchemas';
import {compareStructural, makeAutoObservable, reaction} from 'mobx';

class FavoritesRolloutSelector {
	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		reaction(
			() => ({userId: ExperimentAssignments.ownerId, assignment: this.assignmentFor(ExperimentAssignments.ownerId)}),
			({userId, assignment}) => {
				if (userId === null || assignment === null) return;
				if (assignment) AppStorage.setItem(favoritesRolloutKey(userId), '1');
				else AppStorage.removeItem(favoritesRolloutKey(userId));
			},
			{equals: compareStructural},
		);
	}

	private assignmentFor(userId: string | null): boolean | null {
		if (
			userId === null ||
			ExperimentAssignments.response === INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE ||
			ExperimentAssignments.ownerId !== userId
		) {
			return null;
		}
		return ExperimentAssignments.response.assignments.favorites?.enabled === true;
	}

	enabledFor(userId: string | null): boolean {
		if (userId === null) return false;
		return this.assignmentFor(userId) ?? AppStorage.getItem(favoritesRolloutKey(userId)) === '1';
	}

	get enabled(): boolean {
		return this.enabledFor(SessionManager.userId);
	}
}

const FavoritesRollout = new FavoritesRolloutSelector();

export default FavoritesRollout;
