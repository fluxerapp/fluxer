// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {CALL_GARDEN_TITLE, GardenPanel} from '@app/features/mods/garden/GardenPanel';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {FocusRingWrapper} from '@app/features/ui/components/FocusRingWrapper';
import {usePopout} from '@app/features/ui/hooks/usePopout';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import ModalState from '@app/features/ui/state/Modal';
import {PottedPlantIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';

const GARDEN_MODAL_KEY = 'call-garden';

function closeGardenModal(): void {
	ModalCommands.popWithKey(GARDEN_MODAL_KEY);
}

/** The phone layout has no room for a popout above the call bar, so its menu opens this instead. */
export function openGardenModal(): void {
	if (ModalState.hasModal(GARDEN_MODAL_KEY)) return;
	ModalCommands.pushWithKey(
		ModalCommands.modal(() => (
			<Modal.Root size="small" centered data-flx="mods.garden.garden-button.modal-root">
				<Modal.Header
					title={CALL_GARDEN_TITLE}
					onClose={closeGardenModal}
					data-flx="mods.garden.garden-button.modal-header"
				/>
				<Modal.Content padding="default" data-flx="mods.garden.garden-button.modal-content">
					<GardenPanel embedded data-flx="mods.garden.garden-button.modal-panel" />
				</Modal.Content>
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
	const {isOpen, openProps} = usePopout('call-garden');
	return (
		<Popout
			{...openProps}
			position="top"
			offsetMainAxis={12}
			tooltip={CALL_GARDEN_TITLE}
			render={() => <GardenPanel data-flx="mods.garden.garden-button.panel" />}
			data-flx="mods.garden.garden-button.popout"
		>
			<FocusRingWrapper focusRingOffset={-2} data-flx="mods.garden.garden-button.focus-ring">
				<button
					type="button"
					className={clsx(className, isOpen && activeClassName)}
					aria-label={CALL_GARDEN_TITLE}
					aria-haspopup="dialog"
					aria-expanded={isOpen}
					data-flx="mods.garden.garden-button.button"
				>
					<PottedPlantIcon weight="fill" className={iconClassName} data-flx="mods.garden.garden-button.icon" />
				</button>
			</FocusRingWrapper>
		</Popout>
	);
});
