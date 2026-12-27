// SPDX-License-Identifier: AGPL-3.0-or-later

import {AuthOptionList, AuthOptionRow} from '@app/features/auth/flow/AuthStep';
import {ReportStepFrame} from '@app/features/moderation/components/report/ReportStepFrame';
import type {ReportType} from '@app/features/moderation/components/report/ReportTypes';
import type {RadioOption} from '@app/features/ui/radio_group/RadioGroup';
import {Trans} from '@lingui/react/macro';
import {ChatCircleTextIcon, UserIcon, UsersThreeIcon} from '@phosphor-icons/react';
import type React from 'react';

const REPORT_TYPE_ICONS: Record<ReportType, React.ReactNode> = {
	message: <ChatCircleTextIcon weight="bold" data-flx="moderation.report.report-step-selection.icon.message" />,
	user: <UserIcon weight="bold" data-flx="moderation.report.report-step-selection.icon.user" />,
	guild: <UsersThreeIcon weight="bold" data-flx="moderation.report.report-step-selection.icon.guild" />,
};

interface Props {
	reportTypeOptions: ReadonlyArray<RadioOption<ReportType>>;
	selectedType: ReportType | null;
	onSelect: (type: ReportType) => void;
}

export const ReportStepSelection: React.FC<Props> = ({reportTypeOptions, selectedType, onSelect}) => (
	<ReportStepFrame
		title={<Trans>Report illegal content</Trans>}
		subtitle={<Trans>Select what you want to report.</Trans>}
		data-flx="moderation.report.report-step-selection.card"
	>
		<AuthOptionList data-flx="moderation.report.report-step-selection.options">
			{reportTypeOptions.map((option) => (
				<AuthOptionRow
					key={option.value}
					icon={REPORT_TYPE_ICONS[option.value]}
					label={option.name}
					description={option.desc}
					current={selectedType === option.value}
					disabled={option.disabled}
					onClick={() => onSelect(option.value)}
					data-flx={`moderation.report.report-step-selection.option.${option.value}`}
				/>
			))}
		</AuthOptionList>
	</ReportStepFrame>
);
