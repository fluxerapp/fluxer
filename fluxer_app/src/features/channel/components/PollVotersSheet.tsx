// SPDX-License-Identifier: AGPL-3.0-or-later

import {MessageReactionsReactorsList} from '@app/features/app/components/shared/MessageReactionsContent';
import Authentication from '@app/features/auth/state/Authentication';
import styles from '@app/features/channel/components/MessageReactionsSheet.module.css';
import {PollVoterFilters} from '@app/features/messaging/components/modals/PollVoterFilters';
import {LOADING_VOTES_DESCRIPTOR} from '@app/features/messaging/components/modals/PollVotersModal';
import {PollText} from '@app/features/messaging/components/poll/PollText';
import {usePollVotersState} from '@app/features/messaging/hooks/usePollVotersState';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import {
	POLL_NO_VOTES_YET_DESCRIPTOR,
	POLL_VOTE_COUNT_DESCRIPTOR,
	pollTextToPlaintext,
} from '@app/features/messaging/utils/PollUtils';
import {BottomSheet} from '@app/features/ui/bottom_sheet/BottomSheet';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

interface PollVotersSheetProps {
	isOpen: boolean;
	onClose: () => void;
	channelId: string;
	messageId: string;
	message?: Message | null;
	openToAnswerId?: number;
}

export const PollVotersSheet = observer(
	({isOpen, onClose, channelId, messageId, message, openToAnswerId}: PollVotersSheetProps) => {
		const {i18n} = useLingui();
		const state = usePollVotersState({
			channelId,
			messageId,
			message,
			openToAnswerId,
			isOpen,
			onMissingMessage: onClose,
		});
		if (!state.poll || !state.selectedAnswer) {
			return null;
		}
		return (
			<BottomSheet
				isOpen={isOpen}
				onClose={onClose}
				title={pollTextToPlaintext(i18n, state.poll.question.text, channelId)}
				initialSnap={2}
				snapPoints={[0, 0.4, 0.75, 1]}
				data-flx="channel.poll-voters-sheet.bottom-sheet"
			>
				<div className={styles.sheetBody} data-flx="channel.poll-voters-sheet.sheet-body">
					<div
						className={clsx(styles.filterContainer, styles.filterContainerRows)}
						data-flx="channel.poll-voters-sheet.filter-container"
					>
						<PollVoterFilters
							answers={state.answers}
							selectedAnswerId={state.selectedAnswer.answerId}
							onSelectAnswer={state.setSelectedAnswerId}
							variant="sheet"
							data-flx="channel.poll-voters-sheet.poll-voter-filters"
						/>
					</div>
					<div className={styles.listHeader} data-flx="channel.poll-voters-sheet.list-header">
						<span data-flx="channel.poll-voters-sheet.span">
							<PollText
								text={state.selectedAnswer.answer.poll_media.text}
								channelId={channelId}
								messageId={messageId}
								data-flx="channel.poll-voters-sheet.poll-text"
							/>
						</span>
						<span className={styles.countBadge} data-flx="channel.poll-voters-sheet.count-badge">
							{i18n._(POLL_VOTE_COUNT_DESCRIPTOR, {count: state.selectedAnswer.count})}
						</span>
					</div>
					<MessageReactionsReactorsList
						channelId={channelId}
						reactors={state.users}
						isLoading={state.isLoading}
						hasMore={state.hasMore}
						onLoadMore={state.loadMore}
						canManageMessages={false}
						currentUserId={Authentication.currentUserId}
						guildId={state.guildId}
						scrollerKey={state.scrollerKey}
						emptyLabel={i18n._(POLL_NO_VOTES_YET_DESCRIPTOR)}
						loadingLabel={i18n._(LOADING_VOTES_DESCRIPTOR)}
						showLoadingLabel={true}
						data-flx="channel.poll-voters-sheet.message-reactions-reactors-list"
					/>
				</div>
			</BottomSheet>
		);
	},
);
