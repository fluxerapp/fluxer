// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {QuestPanel} from '@app/features/mods/quest/QuestPanel';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {FocusRingWrapper} from '@app/features/ui/components/FocusRingWrapper';
import ModalState from '@app/features/ui/state/Modal';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {SwordIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

const QUEST_MODAL_KEY = 'quest';
export const QUEST_TITLE = 'Levels and quest';

function closeQuest(): void {
	ModalCommands.popWithKey(QUEST_MODAL_KEY);
}

export function openQuest(): void {
	if (ModalState.hasModal(QUEST_MODAL_KEY)) return;
	ModalCommands.pushWithKey(
		ModalCommands.modal(() => (
			<Modal.Root size="large" centered onClose={closeQuest} data-flx="mods.quest.quest-button.modal-root">
				<Modal.Header title={QUEST_TITLE} onClose={closeQuest} data-flx="mods.quest.quest-button.modal-header" />
				<Modal.Content data-flx="mods.quest.quest-button.modal-content">
					<QuestPanel data-flx="mods.quest.quest-button.panel" />
				</Modal.Content>
			</Modal.Root>
		)),
		QUEST_MODAL_KEY,
	);
}

export const QuestButton = observer(function QuestButton({
	className,
	activeClassName,
	iconClassName,
}: {
	className: string;
	activeClassName: string;
	iconClassName: string;
}) {
	const isOpen = ModalState.hasModal(QUEST_MODAL_KEY);
	return (
		<Tooltip text={QUEST_TITLE} data-flx="mods.quest.quest-button.tooltip">
			<FocusRingWrapper focusRingOffset={-2} data-flx="mods.quest.quest-button.focus-ring">
				<button
					type="button"
					className={clsx(className, isOpen && activeClassName)}
					aria-label={QUEST_TITLE}
					aria-haspopup="dialog"
					aria-expanded={isOpen}
					onClick={openQuest}
					data-flx="mods.quest.quest-button.button"
				>
					<SwordIcon weight="fill" className={iconClassName} data-flx="mods.quest.quest-button.icon" />
				</button>
			</FocusRingWrapper>
		</Tooltip>
	);
});
