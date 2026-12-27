// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthStep} from '@app/features/auth/flow/AuthStep';
import type {FlowStep} from '@app/features/moderation/components/report/ReportTypes';
import {createContext, type ReactNode, useContext} from 'react';

const REPORT_STEPS: ReadonlyArray<FlowStep> = ['selection', 'email', 'verification', 'reason', 'details'];

export interface ReportProgress {
	readonly current: number;
	readonly total: number;
}

export function reportProgress(step: FlowStep): ReportProgress | null {
	const index = REPORT_STEPS.indexOf(step);
	return index < 0 ? null : {current: index + 1, total: REPORT_STEPS.length};
}

export const ReportProgressContext = createContext<ReportProgress | null>(null);

interface ReportStepFrameProps {
	readonly title: ReactNode;
	readonly subtitle?: ReactNode;
	readonly aside?: ReactNode;
	readonly single?: boolean;
	readonly children: ReactNode;
	readonly 'data-flx': string;
}

export function ReportStepFrame({
	title,
	subtitle = null,
	aside = null,
	single = false,
	children,
	'data-flx': dataFlx,
}: ReportStepFrameProps) {
	const progress = useContext(ReportProgressContext);
	return (
		<AuthStep title={title} subtitle={subtitle} chip={aside} progress={progress} single={single} data-flx={dataFlx}>
			{children}
		</AuthStep>
	);
}
