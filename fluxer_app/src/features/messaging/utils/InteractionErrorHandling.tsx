// SPDX-License-Identifier: AGPL-3.0-or-later

import {showDmActionErrorModal} from '@app/features/app/components/alerts/DmActionErrorModal';
import {FeatureTemporarilyDisabledModal} from '@app/features/app/components/alerts/FeatureTemporarilyDisabledModal';
import {promptForAccountTier} from '@app/features/auth/utils/AccountTierPrompt';
import type {HttpError} from '@app/features/platform/types/EndpointError';
import {failureCode, failureMessage} from '@app/features/platform/utils/ResponseInspection';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {showAccountLimitedModal} from '@app/features/user/utils/AccountLimitUtils';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';

export function handleInteractionAccessError(
	error: HttpError,
	{timedOutMessage, dataFlx}: {timedOutMessage: string; dataFlx: string},
): boolean {
	if (promptForAccountTier(error)) return true;
	if (error.status !== 403) return false;
	switch (failureCode(error)) {
		case APIErrorCodes.FEATURE_TEMPORARILY_DISABLED:
			ModalCommands.push(modal(() => <FeatureTemporarilyDisabledModal data-flx={dataFlx} />));
			return true;
		case APIErrorCodes.ACCOUNT_LIMITED:
			showAccountLimitedModal(failureMessage(error));
			return true;
		case APIErrorCodes.NEW_CONVERSATIONS_LIMITED:
			showDmActionErrorModal(error);
			return true;
		case APIErrorCodes.COMMUNICATION_DISABLED:
			ToastCommands.createToast({type: 'info', children: timedOutMessage});
			return true;
		default:
			return false;
	}
}
