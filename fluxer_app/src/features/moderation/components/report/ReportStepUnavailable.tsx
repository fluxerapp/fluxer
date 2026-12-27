// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthActions, AuthStep} from '@app/features/auth/flow/AuthStep';
import {OpenAppButton} from '@app/features/moderation/components/report/ReportStepComplete';
import {Trans} from '@lingui/react/macro';
import type React from 'react';

export const ReportStepUnavailable: React.FC = () => (
	<AuthStep
		title={<Trans>Reports aren't available</Trans>}
		subtitle={
			<Trans>This server can't email you about a report. Report it from inside the app, or contact its admins.</Trans>
		}
		data-flx="moderation.report.report-step-unavailable.status-slate"
	>
		<AuthActions
			primary={<OpenAppButton data-flx="moderation.report.report-step-unavailable.open-app" />}
			data-flx="moderation.report.report-step-unavailable.actions"
		/>
	</AuthStep>
);
