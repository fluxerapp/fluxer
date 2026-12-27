// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import {Button} from '@app/features/ui/button/Button';
import {Trans} from '@lingui/react/macro';
import type React from 'react';

interface OAuthSuccessStateProps {
	destinationName?: string | null;
	onDone?: () => void;
}

export const OAuthSuccessState: React.FC<OAuthSuccessStateProps> = ({destinationName, onDone}) => {
	return (
		<AuthStep
			title={<Trans>Bot added</Trans>}
			subtitle={
				destinationName ? (
					<Trans>
						The bot has been added to <strong data-flx="auth.o-auth-authorize-page.strong">{destinationName}</strong>.
					</Trans>
				) : (
					<Trans>The bot has been added.</Trans>
				)
			}
			subtitleRole="status"
			focusHeading
			data-flx="auth.o-auth-authorize-page.success"
		>
			{onDone ? (
				<AuthActions
					primary={
						<Button type="button" onClick={onDone} data-flx="auth.o-auth-authorize-page.success-button.done">
							<Trans>Done</Trans>
						</Button>
					}
					data-flx="auth.o-auth-authorize-page.success-actions"
				/>
			) : null}
		</AuthStep>
	);
};
