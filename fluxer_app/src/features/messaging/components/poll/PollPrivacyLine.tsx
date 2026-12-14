// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/messaging/components/poll/PollPrivacyLine.module.css';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {PollResultsVisibility} from '@fluxer/constants/src/PollConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ChartBarIcon, EyeIcon, EyeSlashIcon, ShieldCheckIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';

const PUBLIC_POLL_DESCRIPTOR = msg({
	message: 'Public poll. Everyone in this channel can see how you vote.',
	comment:
		'Line on a poll, and in the poll composer, saying that everyone who can see the poll in this channel can see who voted for what.',
});
const PUBLIC_POLL_AFTER_VOTING_DESCRIPTOR = msg({
	message: 'Public poll. People in this channel who vote can see how you voted.',
	comment:
		'Line on an open poll, and in the poll composer, for a public poll whose results show to each person once they have voted. Until the poll ends only members who have voted see who voted for what, and after it ends everyone who can see the poll in this channel can.',
});
const PUBLIC_POLL_AFTER_END_DESCRIPTOR = msg({
	message: 'Public poll. Everyone in this channel will see how you voted when the poll ends.',
	comment:
		'Line on an open poll, and in the poll composer, for a public poll whose results show only once it has ended. Until then members do not see who voted for what, and after it ends everyone who can see the poll in this channel can.',
});
const PUBLIC_POLL_ENDED_DESCRIPTOR = msg({
	message: 'Public poll. Everyone in this channel can see how people voted.',
	comment:
		'Line on a public poll that has ended. Everyone who can see the poll in this channel can see who voted for what.',
});
const ANONYMOUS_TO_MEMBERS_DESCRIPTOR = msg({
	message: "Anonymous poll. Moderators can see how you vote, other members can't.",
	comment:
		'Line on a poll, and in the poll composer, for an anonymous poll in a community channel where moderators with the See votes on anonymous polls permission can see who voted. Other members only see the counts.',
});
const ANONYMOUS_TO_MEMBERS_AFTER_VOTING_DESCRIPTOR = msg({
	message: "Anonymous poll. Moderators who vote can see how you voted, other members can't.",
	comment:
		'Line on an open poll, and in the poll composer, for an anonymous poll in a community channel whose results show to each person once they have voted. Until the poll ends only moderators with the See votes on anonymous polls permission who have voted can see who voted, and after it ends all of them can. Other members only see the counts.',
});
const ANONYMOUS_TO_MEMBERS_AFTER_END_DESCRIPTOR = msg({
	message: "Anonymous poll. Moderators will see how you voted when the poll ends, other members won't.",
	comment:
		'Line on an open poll, and in the poll composer, for an anonymous poll in a community channel whose results show only once it has ended. Moderators with the See votes on anonymous polls permission can see who voted after it ends. Other members only see the counts.',
});
const ANONYMOUS_TO_MEMBERS_ENDED_DESCRIPTOR = msg({
	message: "Anonymous poll. Moderators can see how people voted, other members can't.",
	comment:
		'Line on an anonymous poll in a community channel that has ended. Moderators with the See votes on anonymous polls permission can see who voted. Other members only see the counts.',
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

type PollVotesTiming = 'now' | 'after-voting' | 'after-end' | 'ended';

function getPollVotesTiming(resultsVisibility: PollResultsVisibility, ended: boolean): PollVotesTiming {
	if (ended) return 'ended';
	if (resultsVisibility === PollResultsVisibility.AFTER_VOTING) return 'after-voting';
	return resultsVisibility === PollResultsVisibility.AFTER_END ? 'after-end' : 'now';
}

const PUBLIC_POLL_DESCRIPTORS = {
	now: PUBLIC_POLL_DESCRIPTOR,
	'after-voting': PUBLIC_POLL_AFTER_VOTING_DESCRIPTOR,
	'after-end': PUBLIC_POLL_AFTER_END_DESCRIPTOR,
	ended: PUBLIC_POLL_ENDED_DESCRIPTOR,
} as const;

const ANONYMOUS_TO_MEMBERS_DESCRIPTORS = {
	now: ANONYMOUS_TO_MEMBERS_DESCRIPTOR,
	'after-voting': ANONYMOUS_TO_MEMBERS_AFTER_VOTING_DESCRIPTOR,
	'after-end': ANONYMOUS_TO_MEMBERS_AFTER_END_DESCRIPTOR,
	ended: ANONYMOUS_TO_MEMBERS_ENDED_DESCRIPTOR,
} as const;

interface PollPrivacyLineProps {
	privacy: PollPrivacy;
	resultsVisibility: PollResultsVisibility;
	ended: boolean;
	groupDm: boolean;
	smallGroupWarning: boolean;
	className?: string;
}

export function PollPrivacyLine({
	privacy,
	resultsVisibility,
	ended,
	groupDm,
	smallGroupWarning,
	className,
}: PollPrivacyLineProps) {
	const {i18n} = useLingui();
	const timing = getPollVotesTiming(resultsVisibility, ended);
	if (privacy === 'public') {
		return (
			<div className={clsx(styles.line, className)} data-flx="messaging.poll-privacy-line.public">
				<EyeIcon
					weight="fill"
					className={styles.icon}
					aria-hidden={true}
					data-flx="messaging.poll-privacy-line.eye-icon"
				/>
				<span data-flx="messaging.poll-privacy-line.text">{i18n._(PUBLIC_POLL_DESCRIPTORS[timing])}</span>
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
				<span data-flx="messaging.poll-privacy-line.text--moderators">
					{i18n._(ANONYMOUS_TO_MEMBERS_DESCRIPTORS[timing])}
				</span>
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
