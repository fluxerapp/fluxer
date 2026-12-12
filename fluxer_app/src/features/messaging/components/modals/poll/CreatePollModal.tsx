// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import Channels from '@app/features/channel/state/Channels';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {PollForm} from '@app/features/messaging/components/modals/poll/PollForm';
import {usePollDraft} from '@app/features/messaging/hooks/usePollDraft';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import type {MessageCreatePoll} from '@fluxer/schema/src/domains/message/PollSchemas';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useCallback, useRef} from 'react';

const CREATE_POLL_TITLE_DESCRIPTOR = msg({
	message: 'Create a poll',
	comment: 'Title of the dialog for creating a poll.',
});
const POST_DESCRIPTOR = msg({
	message: 'Post',
	comment: 'Button that posts a new poll in the channel.',
});

interface CreatePollModalProps {
	channelId: string;
	onSubmit: (poll: MessageCreatePoll) => boolean;
}

export const CreatePollModal = observer(({channelId, onSubmit}: CreatePollModalProps) => {
	const {i18n} = useLingui();
	const draft = usePollDraft(Channels.getChannel(channelId)?.type !== ChannelTypes.DM);
	const questionRef = useRef<HTMLTextAreaElement>(null);
	const handleSubmit = useCallback(() => {
		const request = draft.buildRequest();
		if (!request || !onSubmit(request)) return;
		draft.reset();
		ModalCommands.pop();
	}, [draft, onSubmit]);
	return (
		<Modal.Root size="small" initialFocusRef={questionRef} data-flx="messaging.create-poll-modal.modal-root">
			<Modal.Header title={i18n._(CREATE_POLL_TITLE_DESCRIPTOR)} data-flx="messaging.create-poll-modal.modal-header" />
			<Modal.Content data-flx="messaging.create-poll-modal.modal-content">
				<PollForm
					channelId={channelId}
					draft={draft}
					questionRef={questionRef}
					data-flx="messaging.create-poll-modal.poll-form"
				/>
			</Modal.Content>
			<Modal.Footer data-flx="messaging.create-poll-modal.modal-footer">
				<Button
					variant="secondary"
					onClick={() => ModalCommands.pop()}
					data-flx="messaging.create-poll-modal.button.cancel"
				>
					{i18n._(CANCEL_DESCRIPTOR)}
				</Button>
				<Button variant="primary" onClick={handleSubmit} data-flx="messaging.create-poll-modal.button.submit">
					{i18n._(POST_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});
