// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {CONTINUE_TO_APP_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import type React from 'react';

const INVALID_AUTHORIZATION_REQUEST_DESCRIPTOR = msg({
	message: 'Invalid authorization request',
	comment: 'Short label in the authentication OAUTH error state. Keep the tone plain and specific.',
});

interface OAuthErrorStateProps {
	error: string | null;
	validationError: string | null;
}

export const OAuthErrorState: React.FC<OAuthErrorStateProps> = ({error, validationError}) => {
	const {i18n} = useLingui();
	return (
		<AuthStep
			title={<Trans>Authorization failed</Trans>}
			subtitle={error ?? validationError ?? i18n._(INVALID_AUTHORIZATION_REQUEST_DESCRIPTOR)}
			subtitleRole="alert"
			focusHeading
			data-flx="auth.o-auth-authorize-page.error"
		>
			<AuthActions
				primary={
					<Button onClick={() => RouterUtils.transitionTo(Routes.ME)} data-flx="auth.o-auth-authorize-page.error.home">
						{i18n._(CONTINUE_TO_APP_DESCRIPTOR, {productName: RuntimeConfig.productName})}
					</Button>
				}
				data-flx="auth.o-auth-authorize-page.error.actions"
			/>
		</AuthStep>
	);
};
