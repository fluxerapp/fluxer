// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/app/App.module.css';
import {focusJumpSection} from '@app/features/accessibility/utils/JumpSections';
import {useTabKeyFocusGuard} from '@app/features/app/hooks/useTabKeyFocusGuard';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import type React from 'react';

const SKIP_TO_CONTENT_DESCRIPTOR = msg({
	message: 'Skip to content',
	comment: 'Accessible skip-link label for keyboard users.',
});
const SKIP_TO_MESSAGES_DESCRIPTOR = msg({
	message: 'Skip to messages',
	comment: 'Skip link for keyboard and screen reader users. Moves focus to the newest message in the open channel.',
});
const SKIP_TO_MESSAGE_COMPOSER_DESCRIPTOR = msg({
	message: 'Skip to message composer',
	comment: 'Skip link for keyboard and screen reader users. Moves focus to the box where you type a message.',
});

function focusMainContent(document: Document): void {
	document.getElementById('main-content')?.focus();
}

export function SkipToContentLink(): React.ReactElement {
	const {i18n} = useLingui();
	const handleSkipLinkFocus = useTabKeyFocusGuard();
	return (
		<button
			type="button"
			className={styles.skipLink}
			onFocus={handleSkipLinkFocus}
			onClick={(event) => focusMainContent(event.currentTarget.ownerDocument)}
			data-flx="app.app.app-wrapper.skip-link"
		>
			{i18n._(SKIP_TO_CONTENT_DESCRIPTOR)}
		</button>
	);
}

export function AppSkipLinks(): React.ReactElement {
	const {i18n} = useLingui();
	const handleSkipLinkFocus = useTabKeyFocusGuard();
	return (
		<>
			<button
				type="button"
				className={styles.skipLink}
				onFocus={handleSkipLinkFocus}
				onClick={(event) => {
					if (!focusJumpSection('messages')) focusMainContent(event.currentTarget.ownerDocument);
				}}
				data-flx="app.app.app-wrapper.skip-to-messages"
			>
				{i18n._(SKIP_TO_MESSAGES_DESCRIPTOR)}
			</button>
			<button
				type="button"
				className={styles.skipLink}
				onFocus={handleSkipLinkFocus}
				onClick={(event) => {
					if (!focusJumpSection('composer')) focusMainContent(event.currentTarget.ownerDocument);
				}}
				data-flx="app.app.app-wrapper.skip-to-message-composer"
			>
				{i18n._(SKIP_TO_MESSAGE_COMPOSER_DESCRIPTOR)}
			</button>
		</>
	);
}
