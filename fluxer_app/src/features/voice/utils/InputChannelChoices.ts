// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {getVoiceInputChannelCount} from '@app/features/voice/utils/VoiceDeviceManager';
import {
	FLUXER_VOICE_INPUT_CHANNEL_PICKER_MIN_CHANNELS,
	type FluxerVoiceInputChannels,
} from '@fluxer/voice_client/policy';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const INPUT_CHANNELS_DESCRIPTOR = msg({
	message: 'Input channels',
	comment:
		'Label of the picker in the voice tab that chooses which channels of a multichannel microphone or audio interface are sent. Keep it concise.',
});
export const INPUT_CHANNELS_DESCRIPTION_DESCRIPTOR = msg({
	message:
		'Only these channels are sent. Other channels, like the loopback of an audio interface, stay out of your mic.',
	comment: 'Description under the input channels picker in the voice tab.',
});
const CHANNEL_1_DESCRIPTOR = msg({
	message: 'Channel 1',
	comment: 'Input channels option that sends only the first channel of the microphone. Keep it concise.',
	context: 'input-channels-option',
});
const CHANNEL_2_DESCRIPTOR = msg({
	message: 'Channel 2',
	comment: 'Input channels option that sends only the second channel of the microphone. Keep it concise.',
	context: 'input-channels-option',
});
const CHANNELS_1_AND_2_DESCRIPTOR = msg({
	message: 'Channels 1 and 2',
	comment: 'Input channels option that sends the first two channels of the microphone. Keep it concise.',
	context: 'input-channels-option',
});

export function showsInputChannelPicker(device: MediaDeviceInfo | null): boolean {
	const channels = getVoiceInputChannelCount(device);
	return channels !== null && channels >= FLUXER_VOICE_INPUT_CHANNEL_PICKER_MIN_CHANNELS;
}

export function microphoneChannelCountConstraint(
	device: MediaDeviceInfo | null,
	stereo: boolean,
	selectsChannels: boolean,
): ConstrainULong | null {
	const channels = getVoiceInputChannelCount(device);
	if (selectsChannels && channels !== null && channels >= FLUXER_VOICE_INPUT_CHANNEL_PICKER_MIN_CHANNELS) {
		return {ideal: channels};
	}
	return stereo ? {ideal: 2} : null;
}

export function inputChannelOptions(i18n: I18n): Array<ComboboxOption<FluxerVoiceInputChannels>> {
	return [
		{value: 'first', label: i18n._(CHANNEL_1_DESCRIPTOR)},
		{value: 'second', label: i18n._(CHANNEL_2_DESCRIPTOR)},
		{value: 'firstTwo', label: i18n._(CHANNELS_1_AND_2_DESCRIPTOR)},
	];
}
