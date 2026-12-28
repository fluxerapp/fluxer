// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {CALL_GARDEN_TITLE, GardenPanel} from '@app/features/mods/garden/GardenPanel';
import styles from '@app/features/mods/garden/GardenPanel.module.css';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {FocusRingWrapper} from '@app/features/ui/components/FocusRingWrapper';
import ModalState from '@app/features/ui/state/Modal';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {PottedPlantIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

const GARDEN_MODAL_KEY = 'call-garden';

function closeGarden(): void {
	ModalCommands.popWithKey(GARDEN_MODAL_KEY);
}

export function openGarden(): void {
	if (ModalState.hasModal(GARDEN_MODAL_KEY)) return;
	ModalCommands.pushWithKey(
		ModalCommands.modal(() => (
			<Modal.Root
				size="xlarge"
				centered
				className={styles.dialog}
				onClose={closeGarden}
				data-flx="mods.garden.garden-button.modal-root"
			>
				<Modal.Header
					title={CALL_GARDEN_TITLE}
					onClose={closeGarden}
					data-flx="mods.garden.garden-button.modal-header"
				/>
				<GardenPanel data-flx="mods.garden.garden-button.panel" />
			</Modal.Root>
		)),
		GARDEN_MODAL_KEY,
	);
}

export const GardenButton = observer(function GardenButton({
	className,
	activeClassName,
	iconClassName,
}: {
	className: string;
	activeClassName: string;
	iconClassName: string;
}) {
	const isOpen = ModalState.hasModal(GARDEN_MODAL_KEY);
	return (
		<Tooltip text={CALL_GARDEN_TITLE} data-flx="mods.garden.garden-button.tooltip">
			<FocusRingWrapper focusRingOffset={-2} data-flx="mods.garden.garden-button.focus-ring">
				<button
					type="button"
					className={clsx(className, isOpen && activeClassName)}
					aria-label={CALL_GARDEN_TITLE}
					aria-haspopup="dialog"
					aria-expanded={isOpen}
					onClick={openGarden}
					data-flx="mods.garden.garden-button.button"
				>
					<PottedPlantIcon weight="fill" className={iconClassName} data-flx="mods.garden.garden-button.icon" />
				</button>
			</FocusRingWrapper>
		</Tooltip>
	);
});
