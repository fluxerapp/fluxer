// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import ModalState from '@app/features/ui/state/Modal';
import {StageBadgeArt} from '@app/features/voice/components/stage/StageBadgeArt';
import tokens from '@app/features/voice/components/stage/StageTokens.module.css';
import styles from '@app/features/voice/components/stage/StageWelcomeModal.module.css';
import {
	STAGE_WELCOME_BODY_DESCRIPTOR,
	STAGE_WELCOME_CONFIRM_DESCRIPTOR,
	STAGE_WELCOME_TITLE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {HeadphonesIcon} from '@phosphor-icons/react';

const WELCOME_SEEN_KEY = 'StageWelcomeSeen';
const WELCOME_MODAL_KEY = 'stage-welcome';

function StageWelcomeModal() {
	const {i18n} = useLingui();
	const title = i18n._(STAGE_WELCOME_TITLE_DESCRIPTOR);
	return (
		<Modal.Root size="small" centered data-flx="voice.stage.stage-welcome-modal.modal-root">
			<Modal.ScreenReaderLabel text={title} data-flx="voice.stage.stage-welcome-modal.screen-reader-label" />
			<Modal.InsetCloseButton onClick={ModalCommands.pop} data-flx="voice.stage.stage-welcome-modal.close" />
			<StageBadgeArt icon={HeadphonesIcon} data-flx="voice.stage.stage-welcome-modal.badge-art" />
			<div className={styles.body} data-flx="voice.stage.stage-welcome-modal.body">
				<h2 className={styles.title} data-flx="voice.stage.stage-welcome-modal.title">
					{title}
				</h2>
				<p className={styles.text} data-flx="voice.stage.stage-welcome-modal.text">
					{i18n._(STAGE_WELCOME_BODY_DESCRIPTOR)}
				</p>
			</div>
			<Modal.Footer stretchButtons={true} data-flx="voice.stage.stage-welcome-modal.footer">
				<Button
					onClick={ModalCommands.pop}
					className={tokens.liveAction}
					data-flx="voice.stage.stage-welcome-modal.button.confirm"
				>
					{i18n._(STAGE_WELCOME_CONFIRM_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
}

export function openStageWelcomeOnce(): void {
	if (AppStorage.getItem(WELCOME_SEEN_KEY) === 'true' || ModalState.hasModal(WELCOME_MODAL_KEY)) return;
	AppStorage.setItem(WELCOME_SEEN_KEY, 'true');
	ModalCommands.pushWithKey(
		modal(() => <StageWelcomeModal data-flx="voice.stage.stage-welcome-modal.open" />),
		WELCOME_MODAL_KEY,
	);
}
