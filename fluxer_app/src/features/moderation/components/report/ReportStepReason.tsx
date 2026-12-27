// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthFormStatus} from '@app/features/auth/flow/AuthFormStatus';
import {AuthActions} from '@app/features/auth/flow/AuthStep';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {
	BACK_DESCRIPTOR,
	NEXT_DESCRIPTOR,
	TRY_AGAIN_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {ReportStepFrame} from '@app/features/moderation/components/report/ReportStepFrame';
import type {ReportFlowStatus} from '@app/features/moderation/components/report/ReportTypes';
import {ReportFlowScreenView} from '@app/features/moderation/components/report_flow/ReportFlowScreenView';
import {
	backReportFlowWalk,
	canContinueReportFlowChecklist,
	canGoBackInReportFlow,
	chooseReportFlowOption,
	continueReportFlowChecklist,
	continueReportFlowInfo,
	getReportFlowScreen,
	getReportFlowScreenKind,
	getReportFlowStepKey,
	type ReportFlowWalk,
	startReportFlowWalk,
	toggleReportFlowItem,
} from '@app/features/moderation/components/report_flow/ReportFlowWalk';
import {Button} from '@app/features/ui/button/Button';
import {Spinner} from '@app/features/ui/components/Spinner';
import {SteppedCarousel} from '@app/features/ui/stepped_carousel/SteppedCarousel';
import {openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import type {ReportFlowOption, ReportFlowResponse} from '@fluxer/schema/src/domains/report/ReportFlowSchemas';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import type React from 'react';
import {useState} from 'react';

const TICK_AT_LEAST_ONE_DESCRIPTOR = msg({
	message: 'Tick at least one.',
	comment: 'DSA report page: error under a checklist when Next is pressed with nothing ticked.',
});
const WHAT_ARE_YOU_REPORTING_DESCRIPTOR = msg({
	message: "What's wrong with it?",
	comment: 'DSA report page: title of the reason step while its questions load.',
});
const QUESTIONS_LOAD_FAILED_TITLE_DESCRIPTOR = msg({
	message: "Couldn't load questions",
	comment:
		'DSA report page: title of the reason step when its questions could not be loaded. A Try again button follows.',
});
const QUESTIONS_LOAD_FAILED_BODY_DESCRIPTOR = msg({
	message: 'Check your connection and try again.',
	comment: 'DSA report page: text under the title when the report questions could not be loaded.',
});

interface Props {
	flow: ReportFlowResponse | null;
	flowStatus: ReportFlowStatus;
	walk: ReportFlowWalk | null;
	onWalkChange: (walk: ReportFlowWalk) => void;
	onBack: () => void;
	onRetryLoad: () => void;
}

export const ReportStepReason: React.FC<Props> = ({flow, flowStatus, walk, onWalkChange, onBack, onRetryLoad}) => {
	const {i18n} = useLingui();
	const ready = flowStatus === 'loaded' && flow !== null && walk !== null;
	const screen = ready ? getReportFlowScreen(flow, walk.screenId) : null;
	const notice =
		ready && walk.phase === 'notice' ? (flow.notices.find((entry) => entry.id === walk.noticeId) ?? null) : null;
	const kind = screen !== null ? getReportFlowScreenKind(screen) : null;
	const handleChooseOption = (option: ReportFlowOption) => {
		if (!ready) return;
		if (option.outcome.type === 'link') {
			if (option.outcome.url !== null) void openExternalUrl(option.outcome.url);
			return;
		}
		onWalkChange(chooseReportFlowOption(flow, walk, option.id));
	};
	const [checklistError, setChecklistError] = useState(false);
	const handleToggleItem = (itemId: string) => {
		setChecklistError(false);
		if (ready) onWalkChange(toggleReportFlowItem(flow, walk, itemId));
	};
	const handleNext = () => {
		if (!ready) return;
		if (kind === 'checklist' && !canContinueReportFlowChecklist(flow, walk)) {
			setChecklistError(true);
			return;
		}
		setChecklistError(false);
		onWalkChange(kind === 'checklist' ? continueReportFlowChecklist(flow, walk) : continueReportFlowInfo(flow, walk));
	};
	const handleBack = () => {
		if (ready && canGoBackInReportFlow(walk)) {
			onWalkChange(backReportFlowWalk(walk));
			return;
		}
		onBack();
	};
	const handleRestart = () => {
		if (flow !== null) onWalkChange(startReportFlowWalk(flow));
	};
	let title = i18n._(WHAT_ARE_YOU_REPORTING_DESCRIPTOR);
	let description: string | null = null;
	if (flowStatus === 'unavailable') {
		title = i18n._(QUESTIONS_LOAD_FAILED_TITLE_DESCRIPTOR);
		description = i18n._(QUESTIONS_LOAD_FAILED_BODY_DESCRIPTOR);
	} else if (notice !== null) {
		title = notice.title;
		description = notice.body;
	} else if (screen !== null && walk?.phase === 'screen') {
		title = screen.title;
		description = screen.subtitle;
	}
	const previousStep = walk?.steps.at(-1) ?? null;
	const afterUrgentScreen =
		ready && previousStep !== null && getReportFlowScreen(flow, previousStep.screen_id)?.urgent === true;
	const backButton = (
		<QuietButton onClick={handleBack} data-flx="moderation.report.report-step-reason.button.back">
			{i18n._(BACK_DESCRIPTOR)}
		</QuietButton>
	);
	const renderBody = (): React.ReactNode => {
		if (flowStatus === 'unavailable') {
			return (
				<AuthActions
					primary={
						<Button
							type="button"
							onClick={onRetryLoad}
							data-flx="moderation.report.report-step-reason.action-button.retry-load"
						>
							{i18n._(TRY_AGAIN_DESCRIPTOR)}
						</Button>
					}
					secondary={backButton}
					data-flx="moderation.report.report-step-reason.action-row"
				/>
			);
		}
		if (!ready) {
			return <Spinner data-flx="moderation.report.report-step-reason.spinner" />;
		}
		if (notice !== null) {
			return (
				<AuthActions
					primary={
						<Button
							type="button"
							onClick={handleRestart}
							data-flx="moderation.report.report-step-reason.action-button.restart"
						>
							<Trans>Report something else</Trans>
						</Button>
					}
					secondary={backButton}
					data-flx="moderation.report.report-step-reason.action-row--2"
				/>
			);
		}
		if (screen === null || walk.phase !== 'screen') return null;
		const hasScreenBody = kind !== 'info' || screen.options.length > 0;
		return (
			<>
				{hasScreenBody ? (
					<SteppedCarousel
						step={getReportFlowStepKey(walk)}
						steps={[getReportFlowStepKey(walk)]}
						direction={walk.direction}
						focusOnStepChange
						data-flx="moderation.report.report-step-reason.stepped-carousel"
					>
						<ReportFlowScreenView
							screen={screen}
							walk={walk}
							onChooseOption={handleChooseOption}
							onToggleItem={handleToggleItem}
							headingInTitle
							afterUrgentScreen={afterUrgentScreen}
							data-flx="moderation.report.report-step-reason.report-flow-screen-view"
						/>
					</SteppedCarousel>
				) : null}
				{checklistError && kind === 'checklist' ? (
					<AuthFormStatus
						message={i18n._(TICK_AT_LEAST_ONE_DESCRIPTOR)}
						data-flx="moderation.report.report-step-reason.checklist-error"
					/>
				) : null}
				<AuthActions
					primary={
						kind === 'choice' ? null : (
							<Button
								type="button"
								onClick={handleNext}
								data-flx="moderation.report.report-step-reason.action-button.next"
							>
								{i18n._(NEXT_DESCRIPTOR)}
							</Button>
						)
					}
					secondary={backButton}
					data-flx="moderation.report.report-step-reason.action-row--3"
				/>
			</>
		);
	};
	return (
		<ReportStepFrame title={title} subtitle={description} data-flx="moderation.report.report-step-reason.card">
			{renderBody()}
		</ReportStepFrame>
	);
};
