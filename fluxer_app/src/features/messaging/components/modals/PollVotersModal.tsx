// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {MessageReactionsReactorsList} from '@app/features/app/components/shared/MessageReactionsContent';
import Authentication from '@app/features/auth/state/Authentication';
import {PollVoterFilters} from '@app/features/messaging/components/modals/PollVoterFilters';
import styles from '@app/features/messaging/components/modals/PollVotersModal.module.css';
import {usePollVotersState} from '@app/features/messaging/hooks/usePollVotersState';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import {POLL_NO_VOTES_YET_DESCRIPTOR, pollTextToPlaintext} from '@app/features/messaging/utils/PollUtils';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

export const LOADING_VOTES_DESCRIPTOR = msg({
	message: 'Loading votes',
	comment: 'Accessible label while the list of people who voted for a poll answer loads.',
});

interface PollVotersModalProps {
	channelId: string;
	messageId: string;
	message?: Message | null;
	openToAnswerId?: number;
}

export const PollVotersModal = observer(({channelId, messageId, message, openToAnswerId}: PollVotersModalProps) => {
	const {i18n} = useLingui();
	const state = usePollVotersState({
		channelId,
		messageId,
		message,
		openToAnswerId,
		isOpen: true,
		onMissingMessage: () => ModalCommands.pop(),
	});
	if (!state.poll || !state.selectedAnswer) {
		return null;
	}
	return (
		<Modal.Root
			size="medium"
			className={styles.modalRoot}
			onClose={() => ModalCommands.pop()}
			data-flx="messaging.poll-voters-modal.modal-root"
		>
			<Modal.Header
				title={pollTextToPlaintext(i18n, state.poll.question.text, channelId)}
				data-flx="messaging.poll-voters-modal.modal-header"
			/>
			<Modal.Content
				className={styles.modalContent}
				padding="none"
				overflow="hidden"
				showTrack={false}
				data-flx="messaging.poll-voters-modal.modal-content"
			>
				<div className={styles.modalLayout} data-flx="messaging.poll-voters-modal.modal-layout">
					<div className={styles.sidebar} data-flx="messaging.poll-voters-modal.sidebar">
						<PollVoterFilters
							answers={state.answers}
							selectedAnswerId={state.selectedAnswer.answerId}
							onSelectAnswer={state.setSelectedAnswerId}
							variant="modal"
							data-flx="messaging.poll-voters-modal.poll-voter-filters"
						/>
					</div>
					<div className={styles.listContainer} data-flx="messaging.poll-voters-modal.list-container">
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
							loadingLabel={i18n._(LOADING_VOTES_DESCRIPTOR)}
							emptyLabel={i18n._(POLL_NO_VOTES_YET_DESCRIPTOR)}
							data-flx="messaging.poll-voters-modal.message-reactions-reactors-list"
						/>
					</div>
				</div>
			</Modal.Content>
		</Modal.Root>
	);
});
