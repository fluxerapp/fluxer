// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {getActiveInstanceProductName} from '@app/features/app/state/ActiveInstanceProductName';
import {CONTINUE_TO_APP_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

interface Props {
	onStartOver: () => void;
}

const REPORT_COMPLETE_DESCRIPTION_DESCRIPTOR = msg({
	message: "Thank you for helping keep {productName} safe. We'll review your report as soon as possible.",
	comment: 'Confirmation text shown after a user submits a moderation report.',
});
export function OpenAppButton({'data-flx': dataFlx}: {readonly 'data-flx': string}) {
	const {i18n} = useLingui();
	return (
		<Button onClick={() => RouterUtils.transitionTo(Routes.ME)} data-flx={dataFlx}>
			{i18n._(CONTINUE_TO_APP_DESCRIPTOR, {productName: getActiveInstanceProductName()})}
		</Button>
	);
}

export const ReportStepComplete: React.FC<Props> = observer(({onStartOver}) => {
	const {i18n} = useLingui();
	return (
		<AuthStep
			title={<Trans>Report sent</Trans>}
			subtitle={i18n._(REPORT_COMPLETE_DESCRIPTION_DESCRIPTOR, {productName: getActiveInstanceProductName()})}
			subtitleRole="status"
			focusHeading
			data-flx="moderation.report.report-step-complete.status-slate"
		>
			<AuthActions
				primary={<OpenAppButton data-flx="moderation.report.report-step-complete.open-app" />}
				secondary={
					<QuietButton onClick={onStartOver} data-flx="moderation.report.report-step-complete.start-over">
						<Trans>Send another report</Trans>
					</QuietButton>
				}
				data-flx="moderation.report.report-step-complete.actions"
			/>
		</AuthStep>
	);
});
