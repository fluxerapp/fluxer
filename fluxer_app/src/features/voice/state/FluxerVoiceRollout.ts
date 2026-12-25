// SPDX-License-Identifier: AGPL-3.0-or-later

import ExperimentAssignments from '@app/features/experiment/state/ExperimentAssignments';
import {fluxerVoiceRolloutKey} from '@app/features/platform/state/AppStorageKeys';
import SessionManager from '@app/features/platform/state/AuthSession';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import {INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE} from '@fluxer/schema/src/domains/experiment/ExperimentSchemas';
import {compareStructural, makeAutoObservable} from 'mobx';

class FluxerVoiceRolloutSelector {
	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		safeReaction(
			() => ({userId: ExperimentAssignments.ownerId, assignment: this.assignmentFor(ExperimentAssignments.ownerId)}),
			({userId, assignment}) => {
				if (userId === null || assignment === null) return;
				if (assignment) AppStorage.setItem(fluxerVoiceRolloutKey(userId), '1');
				else AppStorage.removeItem(fluxerVoiceRolloutKey(userId));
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
		return ExperimentAssignments.response.assignments.fluxer_voice?.enabled === true;
	}

	enabledFor(userId: string | null): boolean {
		if (userId === null) return false;
		return this.assignmentFor(userId) ?? AppStorage.getItem(fluxerVoiceRolloutKey(userId)) === '1';
	}

	get enabled(): boolean {
		return this.enabledFor(SessionManager.userId);
	}
}

const FluxerVoiceRollout = new FluxerVoiceRolloutSelector();

export default FluxerVoiceRollout;
