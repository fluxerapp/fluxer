// SPDX-License-Identifier: AGPL-3.0-or-later

import {StatusSlate} from '@app/features/app/components/dialogs/shared/StatusSlate';
import {ExternalLink} from '@app/features/app/components/shared/ExternalLink';
import {HelpCenterArticleSlug} from '@app/features/app/config/HelpCenterConstants';
import * as HelpCenterUtils from '@app/features/ui/utils/HelpCenterUtils';
import {DiscoveryApplicationStatus} from '@fluxer/constants/src/DiscoveryConstants';
import {Trans} from '@lingui/react/macro';
import {PauseCircleIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const FilledPauseCircleIcon: React.FC<React.ComponentProps<typeof PauseCircleIcon>> = (props) => (
	<PauseCircleIcon
		weight="fill"
		data-flx="guild.guild-tabs.guild-discovery-paused-slate.filled-pause-circle-icon"
		{...props}
	/>
);

interface Props {
	applicationStatus: string | null;
	onWithdraw: () => void;
	withdrawing: boolean;
}

function ListingNote({applicationStatus}: {applicationStatus: string | null}) {
	if (applicationStatus === DiscoveryApplicationStatus.APPROVED) {
		return (
			<Trans comment="Shown in the Explore tab in community settings while applications to Explore are paused, for a community that is already listed.">
				Your community stays listed in Explore. You can withdraw it, but you can't apply again while applications are
				paused.
			</Trans>
		);
	}
	if (applicationStatus === DiscoveryApplicationStatus.PENDING) {
		return (
			<Trans comment="Shown in the Explore tab in community settings while applications to Explore are paused, for a community whose application is still waiting for review.">
				Your application is still pending. You can withdraw it, but you can't apply again while applications are paused.
			</Trans>
		);
	}
	return null;
}

export const GuildDiscoveryPausedSlate: React.FC<Props> = observer(({applicationStatus, onWithdraw, withdrawing}) => {
	const helpUrl = HelpCenterUtils.getURL(HelpCenterArticleSlug.VerificationAndExplore);
	const canWithdraw =
		applicationStatus === DiscoveryApplicationStatus.APPROVED ||
		applicationStatus === DiscoveryApplicationStatus.PENDING;
	return (
		<StatusSlate
			Icon={FilledPauseCircleIcon}
			title={
				<Trans comment="Title in the Explore tab in community settings while new applications to Explore are paused on the instance.">
					Explore applications are paused
				</Trans>
			}
			description={
				<>
					{canWithdraw && (
						<>
							<ListingNote
								applicationStatus={applicationStatus}
								data-flx="guild.guild-tabs.guild-discovery-paused-slate.listing-note"
							/>{' '}
						</>
					)}
					{helpUrl ? (
						<Trans comment="Shown in the Explore tab in community settings while applications to Explore are paused. 'Learn more' links to a help article about the new Explore.">
							We're rebuilding Explore so communities can be listed without a manual review. The new Explore will make
							it easier to get noticed and let our team focus on other work.{' '}
							<ExternalLink href={helpUrl} data-flx="guild.guild-tabs.guild-discovery-paused-slate.learn-more-link">
								Learn more
							</ExternalLink>
						</Trans>
					) : (
						<Trans comment="Shown in the Explore tab in community settings on a self-hosted instance whose admins paused applications to Explore.">
							Applications to Explore are paused on this instance.
						</Trans>
					)}
				</>
			}
			actions={
				canWithdraw
					? [
							{
								text: <Trans>Withdraw</Trans>,
								onClick: onWithdraw,
								variant: 'danger',
								submitting: withdrawing,
							},
						]
					: []
			}
			fullHeight
			data-flx="guild.guild-tabs.guild-discovery-paused-slate.status-slate"
		/>
	);
});
