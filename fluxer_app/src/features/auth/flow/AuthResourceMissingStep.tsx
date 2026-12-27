// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {CONTINUE_TO_APP_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import identityStyles from '@app/features/auth/flow/AuthResourceIdentity.module.css';
import {AuthRuntimeTargetResetAction} from '@app/features/auth/flow/AuthRuntimeTargetResetAction';
import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {Button} from '@app/features/ui/button/Button';
import {useLingui} from '@lingui/react/macro';
import {LinkBreakIcon} from '@phosphor-icons/react';
import type {ReactNode} from 'react';

export function AuthResourceMissingStep({
	title,
	text,
	'data-flx': dataFlx,
}: {
	readonly title: ReactNode;
	readonly text: ReactNode;
	readonly 'data-flx': string;
}) {
	const {i18n} = useLingui();
	return (
		<AuthStep
			media={
				<span className={identityStyles.tileMissing} aria-hidden="true" data-flx={`${dataFlx}.tile`}>
					<LinkBreakIcon weight="bold" data-flx={`${dataFlx}.tile.icon`} />
				</span>
			}
			single
			title={title}
			subtitle={text}
			subtitleRole="alert"
			focusHeading
			data-flx={dataFlx}
		>
			<AuthActions
				primary={
					<Button onClick={() => RouterUtils.transitionTo('/login')} data-flx={`${dataFlx}.sign-in`}>
						{i18n._(CONTINUE_TO_APP_DESCRIPTOR, {productName: RuntimeConfig.productName})}
					</Button>
				}
				secondary={<AuthRuntimeTargetResetAction data-flx={`${dataFlx}.reset`} />}
				data-flx={`${dataFlx}.actions`}
			/>
		</AuthStep>
	);
}
