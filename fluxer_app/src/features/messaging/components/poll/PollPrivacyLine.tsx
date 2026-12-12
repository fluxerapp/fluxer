// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/messaging/components/poll/PollPrivacyLine.module.css';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ChartBarIcon, EyeIcon, EyeSlashIcon, ShieldCheckIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';

const PUBLIC_POLL_DESCRIPTOR = msg({
	message: 'Public poll. Everyone in this channel can see how you vote.',
	comment:
		'Line on a poll, and in the poll composer, saying that everyone who can see the poll in this channel can see who voted for what.',
});
const ANONYMOUS_TO_MEMBERS_DESCRIPTOR = msg({
	message: "Anonymous poll. Moderators can see how you vote, other members can't.",
	comment:
		'Line on a poll, and in the poll composer, for an anonymous poll in a community channel where moderators with the See votes on anonymous polls permission can see who voted. Other members only see the counts.',
});
const ANONYMOUS_POLL_DESCRIPTOR = msg({
	message: "Anonymous poll. Other members and moderators can't see how you vote.",
	comment:
		'Line on a poll, and in the poll composer, for an anonymous poll in a community channel. Other members, moderators and the author of the poll only see the counts.',
});
const ANONYMOUS_GROUP_POLL_DESCRIPTOR = msg({
	message: "Anonymous poll. Other people in this group can't see how you vote.",
	comment:
		'Line on a poll, and in the poll composer, for an anonymous poll in a group direct message. The other people in the group, the author of the poll included, only see the counts.',
});
const SMALL_GROUP_DESCRIPTOR = msg({
	message: 'In a small group, the count changing can give your vote away.',
	comment:
		'Tooltip on the anonymous poll icon in a small group, when the vote counts are shown while the poll is open. Others could work out how you voted from which count went up.',
});
const RESULTS_AFTER_VOTING_DESCRIPTOR = msg({
	message: 'Results show after you vote.',
	comment: 'Line on a poll whose vote counts are shown to each person once they have voted.',
});
const RESULTS_AFTER_END_DESCRIPTOR = msg({
	message: 'Results show when the poll ends.',
	comment: 'Line on a poll whose vote counts are shown to everyone once the poll has ended.',
});

export type PollPrivacy = 'public' | 'moderators' | 'anonymous';

export function getPollPrivacy(anonymous: boolean, moderatorsSeeVotes: boolean): PollPrivacy {
	if (!anonymous) return 'public';
	return moderatorsSeeVotes ? 'moderators' : 'anonymous';
}

interface PollPrivacyLineProps {
	privacy: PollPrivacy;
	groupDm: boolean;
	smallGroupWarning: boolean;
	className?: string;
}

export function PollPrivacyLine({privacy, groupDm, smallGroupWarning, className}: PollPrivacyLineProps) {
	const {i18n} = useLingui();
	if (privacy === 'public') {
		return (
			<div className={clsx(styles.line, className)} data-flx="messaging.poll-privacy-line.public">
				<EyeIcon
					weight="fill"
					className={styles.icon}
					aria-hidden={true}
					data-flx="messaging.poll-privacy-line.eye-icon"
				/>
				<span data-flx="messaging.poll-privacy-line.text">{i18n._(PUBLIC_POLL_DESCRIPTOR)}</span>
			</div>
		);
	}
	if (privacy === 'moderators') {
		return (
			<div className={clsx(styles.line, className)} data-flx="messaging.poll-privacy-line.moderators">
				<ShieldCheckIcon
					weight="fill"
					className={styles.icon}
					aria-hidden={true}
					data-flx="messaging.poll-privacy-line.shield-icon"
				/>
				<span data-flx="messaging.poll-privacy-line.text--moderators">{i18n._(ANONYMOUS_TO_MEMBERS_DESCRIPTOR)}</span>
			</div>
		);
	}
	const icon = (
		<EyeSlashIcon
			weight="fill"
			className={styles.icon}
			aria-hidden={true}
			data-flx="messaging.poll-privacy-line.eye-slash-icon"
		/>
	);
	return (
		<div className={clsx(styles.line, className)} data-flx="messaging.poll-privacy-line.anonymous">
			{smallGroupWarning ? (
				<Tooltip text={i18n._(SMALL_GROUP_DESCRIPTOR)} data-flx="messaging.poll-privacy-line.small-group-tooltip">
					<span
						className={styles.iconSlot}
						role="img"
						aria-label={i18n._(SMALL_GROUP_DESCRIPTOR)}
						data-flx="messaging.poll-privacy-line.small-group-icon"
					>
						{icon}
					</span>
				</Tooltip>
			) : (
				icon
			)}
			<span data-flx="messaging.poll-privacy-line.text--anonymous">
				{i18n._(groupDm ? ANONYMOUS_GROUP_POLL_DESCRIPTOR : ANONYMOUS_POLL_DESCRIPTOR)}
			</span>
		</div>
	);
}

interface PollResultsLineProps {
	afterEnd: boolean;
	className?: string;
}

export function PollResultsLine({afterEnd, className}: PollResultsLineProps) {
	const {i18n} = useLingui();
	return (
		<div className={clsx(styles.line, className)} data-flx="messaging.poll-results-line">
			<ChartBarIcon
				weight="fill"
				className={styles.icon}
				aria-hidden={true}
				data-flx="messaging.poll-results-line.chart-icon"
			/>
			<span data-flx="messaging.poll-results-line.text">
				{i18n._(afterEnd ? RESULTS_AFTER_END_DESCRIPTOR : RESULTS_AFTER_VOTING_DESCRIPTOR)}
			</span>
		</div>
	);
}
