// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import ModalState from '@app/features/ui/state/Modal';
import {
	SOUNDBOARD_TITLE_DESCRIPTOR,
	SoundboardPicker,
} from '@app/features/voice/components/soundboard/SoundboardPicker';
import MediaEngine, {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {isSoundboardCallActive} from '@app/features/voice/state/SoundboardSwitch';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useEffect} from 'react';

const SOUNDBOARD_PICKER_MODAL_KEY = 'soundboard-picker';

const SoundboardPickerModal = observer(function SoundboardPickerModal() {
	const {i18n} = useLingui();
	useMediaEngineVersion();
	const inCall = isInSoundboardChannel() && isSoundboardCallActive();
	useEffect(() => {
		if (!inCall) closeSoundboardPickerModal();
	}, [inCall]);
	return (
		<Modal.Root size="small" centered data-flx="voice.soundboard-picker-modal.modal-root">
			<Modal.Header
				title={i18n._(SOUNDBOARD_TITLE_DESCRIPTOR)}
				onClose={closeSoundboardPickerModal}
				data-flx="voice.soundboard-picker-modal.modal-header"
			/>
			<Modal.Content padding="default" data-flx="voice.soundboard-picker-modal.modal-content">
				<SoundboardPicker embedded data-flx="voice.soundboard-picker-modal.picker" />
			</Modal.Content>
		</Modal.Root>
	);
});

function closeSoundboardPickerModal(): void {
	ModalCommands.popWithKey(SOUNDBOARD_PICKER_MODAL_KEY);
}

function isInSoundboardChannel(): boolean {
	const channelId = MediaEngine.channelId;
	return channelId !== null && !isStageChannelId(channelId);
}

function canOpenSoundboardPicker(): boolean {
	return isSoundboardCallActive() && MediaEngine.connected && isInSoundboardChannel();
}

export function openSoundboardPickerModal(): void {
	if (ModalState.hasModal(SOUNDBOARD_PICKER_MODAL_KEY) || !canOpenSoundboardPicker()) return;
	ModalCommands.pushWithKey(
		ModalCommands.modal(() => <SoundboardPickerModal data-flx="voice.soundboard-picker-modal.modal" />),
		SOUNDBOARD_PICKER_MODAL_KEY,
	);
}

function toggleSoundboardPickerModal(): void {
	if (ModalState.hasModal(SOUNDBOARD_PICKER_MODAL_KEY)) {
		closeSoundboardPickerModal();
		return;
	}
	openSoundboardPickerModal();
}

export function startSoundboardPickerKeybind(): () => void {
	return ComponentBus.subscribe('SOUNDBOARD_TOGGLE', toggleSoundboardPickerModal);
}
