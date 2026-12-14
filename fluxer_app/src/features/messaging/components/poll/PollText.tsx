// SPDX-License-Identifier: AGPL-3.0-or-later

import {SafeMarkdown} from '@app/features/messaging/components/markdown';
import styles from '@app/features/messaging/components/poll/PollText.module.css';
import {POLL_TEXT_MARKDOWN_CONTEXT, splitPollSubtext} from '@app/features/messaging/utils/PollUtils';
import markupStyles from '@app/features/theme/styles/Markup.module.css';
import {clsx} from 'clsx';

interface PollTextProps {
	text: string;
	channelId: string;
	messageId?: string;
	interactive?: boolean;
}

export const PollText = ({text, channelId, messageId, interactive = false}: PollTextProps) => {
	const parts = splitPollSubtext(text);
	return (
		<span
			className={clsx(markupStyles.markup, styles.text, parts.subtext && styles.subtext)}
			data-flx="messaging.poll.poll-text"
		>
			<SafeMarkdown
				content={parts.text}
				options={{
					context: POLL_TEXT_MARKDOWN_CONTEXT,
					channelId,
					messageId,
					disableInteractions: !interactive,
				}}
				data-flx="messaging.poll.poll-text.safe-markdown"
			/>
		</span>
	);
};
