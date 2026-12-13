// SPDX-License-Identifier: AGPL-3.0-or-later

import i18nGlobal from '@app/app/I18n';
import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {
	dismissLinuxAppMenuEntryPrompt,
	getLinuxAppMenuEntryState,
	setLinuxAppMenuEntryEnabled,
} from '@app/features/platform/utils/LinuxAppMenuEntry';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {isDesktop, isNativeLinux} from '@app/features/ui/utils/NativeUtils';
import {msg} from '@lingui/core/macro';
import {useEffect} from 'react';

const PROMPT_DELAY_MS = 3000;

const PROMPT_TITLE_DESCRIPTOR = msg({
	message: 'Add {productName} to your app menu?',
	comment:
		'Title of the one-time prompt on Linux, shown on first launch of the AppImage or tar.gz build, asking whether to create an app menu entry. {productName} is Fluxer.',
});
const PROMPT_BODY_DESCRIPTOR = msg({
	message:
		'This also lets fluxer:// links open {productName} and lets the launcher icon show unread badges. You can change this later in settings.',
	comment:
		'Body of the one-time Linux app menu prompt. fluxer:// is the link scheme and must stay as written. {productName} is Fluxer.',
});
const PROMPT_ADD_DESCRIPTOR = msg({
	message: 'Add to app menu',
	comment: 'Primary button in the one-time Linux app menu prompt. Creates the app menu entry.',
});
const PROMPT_NOT_NOW_DESCRIPTOR = msg({
	message: 'Not now',
	comment: 'Secondary button that closes the one-time Linux app menu prompt without creating the entry.',
});

function openLinuxAppMenuEntryPrompt(): void {
	const productName = RuntimeConfig.productName;
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title={i18nGlobal._(PROMPT_TITLE_DESCRIPTOR, {productName})}
				description={i18nGlobal._(PROMPT_BODY_DESCRIPTOR, {productName})}
				primaryText={i18nGlobal._(PROMPT_ADD_DESCRIPTOR)}
				secondaryText={i18nGlobal._(PROMPT_NOT_NOW_DESCRIPTOR)}
				onPrimary={async () => {
					await setLinuxAppMenuEntryEnabled(true);
				}}
				data-flx="platform.linux-app-menu-entry-prompt-gate.confirm-modal"
			/>
		)),
	);
}

export function LinuxAppMenuEntryPromptGate(): null {
	useEffect(() => {
		if (!isDesktop() || !isNativeLinux()) return;
		const timer = window.setTimeout(async () => {
			const state = await getLinuxAppMenuEntryState();
			if (!state?.prompt) return;
			await dismissLinuxAppMenuEntryPrompt();
			openLinuxAppMenuEntryPrompt();
		}, PROMPT_DELAY_MS);
		return () => window.clearTimeout(timer);
	}, []);
	return null;
}
