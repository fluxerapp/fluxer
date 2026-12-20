// SPDX-License-Identifier: AGPL-3.0-or-later

import ExperimentAssignments from '@app/features/experiment/state/ExperimentAssignments';
import SessionManager from '@app/features/platform/state/AuthSession';
import {INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE} from '@fluxer/schema/src/domains/experiment/ExperimentSchemas';
import {makeAutoObservable} from 'mobx';

class TokenSendWarningRolloutSelector {
	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	get enabled(): boolean {
		if (
			ExperimentAssignments.response === INERT_EXPERIMENT_ASSIGNMENTS_RESPONSE ||
			ExperimentAssignments.ownerId !== SessionManager.userId
		) {
			return false;
		}
		return ExperimentAssignments.response.assignments.token_send_warning?.enabled === true;
	}
}

const TokenSendWarningRollout = new TokenSendWarningRolloutSelector();

export default TokenSendWarningRollout;
