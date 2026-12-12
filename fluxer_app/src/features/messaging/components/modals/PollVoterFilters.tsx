// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type CountFilterItem,
	CountFilterList,
	ReactionEmojiIcon,
} from '@app/features/app/components/shared/MessageReactionsContent';
import type {PollVoterAnswer} from '@app/features/messaging/hooks/usePollVotersState';
import {
	POLL_ANSWER_FILTER_DESCRIPTOR,
	POLL_VOTE_COUNT_DESCRIPTOR,
	pollTextToPlaintext,
} from '@app/features/messaging/utils/PollUtils';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

interface PollVoterFiltersProps {
	answers: ReadonlyArray<PollVoterAnswer>;
	selectedAnswerId: number | null;
	onSelectAnswer: (answerId: number) => void;
	variant: 'modal' | 'sheet';
}

export const PollVoterFilters = observer(
	({answers, selectedAnswerId, onSelectAnswer, variant}: PollVoterFiltersProps) => {
		const {i18n} = useLingui();
		const items = answers.map(({answerId, answer, count}): CountFilterItem => {
			const emoji = answer.poll_media.emoji;
			return {
				key: String(answerId),
				count,
				label: pollTextToPlaintext(i18n, answer.poll_media.text),
				ariaLabel: i18n._(POLL_ANSWER_FILTER_DESCRIPTOR, {
					answer: pollTextToPlaintext(i18n, answer.poll_media.text),
					votes: i18n._(POLL_VOTE_COUNT_DESCRIPTOR, {count}),
				}),
				animated: emoji?.animated === true,
				renderIcon: emoji
					? (isHovering) => (
							<ReactionEmojiIcon
								emoji={emoji}
								isHovering={isHovering}
								data-flx="messaging.poll-voter-filters.reaction-emoji-icon"
							/>
						)
					: undefined,
			};
		});
		return (
			<CountFilterList
				items={items}
				selectedKey={selectedAnswerId === null ? null : String(selectedAnswerId)}
				onSelect={(key) => onSelectAnswer(Number(key))}
				variant={variant}
				appearance="row"
				data-flx="messaging.poll-voter-filters.count-filter-list"
			/>
		);
	},
);
