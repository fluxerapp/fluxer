// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {useFormSubmit} from '@app/features/app/hooks/useFormSubmit';
import type {Channel} from '@app/features/channel/models/Channel';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {Form} from '@app/features/ui/components/form/Form';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import styles from '@app/features/voice/components/stage/StageTopicModal.module.css';
import StageChannels from '@app/features/voice/state/StageChannels';
import {
	EDIT_TOPIC_DESCRIPTOR,
	NOTIFY_EVERYONE_DESCRIPTION_DESCRIPTOR,
	NOTIFY_EVERYONE_DESCRIPTOR,
	SAVE_TOPIC_DESCRIPTOR,
	STAGE_TOPIC_LABEL_DESCRIPTOR,
	STAGE_TOPIC_PLACEHOLDER_DESCRIPTOR,
	STAGE_TOPIC_REQUIRED_DESCRIPTOR,
	STAGE_TOPIC_TOO_LONG_DESCRIPTOR,
	START_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canMentionEveryoneInStage} from '@app/features/voice/utils/StageUtils';
import {STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {Controller, useForm} from 'react-hook-form';

interface StageTopicFormInputs {
	topic: string;
	notifyEveryone: boolean;
}

function topicFromChannel(text: string | null | undefined): string {
	let topic = '';
	for (const character of (text ?? '').replace(/\s+/g, ' ').trim()) {
		if (topic.length + character.length > STAGE_LIMITS.TOPIC_MAX) break;
		topic += character;
	}
	return topic.trim();
}

interface StageTopicModalProps {
	channel: Channel;
	mode: 'start' | 'edit';
	onStarted?: () => void;
}

export const StageTopicModal = observer(function StageTopicModal({channel, mode, onStarted}: StageTopicModalProps) {
	const {i18n} = useLingui();
	const currentTopic = StageChannels.getInstance(channel.id)?.topic ?? '';
	const form = useForm<StageTopicFormInputs>({
		defaultValues: {topic: mode === 'edit' ? currentTopic : topicFromChannel(channel.topic), notifyEveryone: false},
	});
	const canNotify = mode === 'start' && canMentionEveryoneInStage(channel);
	const onSubmit = async (data: StageTopicFormInputs) => {
		const topic = data.topic.trim();
		if (mode === 'start') {
			await StageCommands.startStage(channel.id, {
				topic,
				sendStartNotification: canNotify && data.notifyEveryone,
			});
			onStarted?.();
		} else {
			await StageCommands.updateStageTopic(channel.id, topic);
		}
		ModalCommands.pop();
	};
	const {handleSubmit} = useFormSubmit({form, onSubmit, defaultErrorField: 'topic'});
	const title = i18n._(mode === 'start' ? START_STAGE_DESCRIPTOR : EDIT_TOPIC_DESCRIPTOR);
	return (
		<Modal.Root size="small" centered data-flx="voice.stage-topic-modal.modal-root">
			<Form form={form} onSubmit={handleSubmit} data-flx="voice.stage-topic-modal.form.submit">
				<Modal.Header title={title} data-flx="voice.stage-topic-modal.modal-header" />
				<Modal.Content contentClassName={styles.content} data-flx="voice.stage-topic-modal.modal-content">
					<Input
						data-flx="voice.stage-topic-modal.input.topic"
						{...form.register('topic', {
							validate: (value) => {
								const length = value.trim().length;
								if (length < STAGE_LIMITS.TOPIC_MIN) return i18n._(STAGE_TOPIC_REQUIRED_DESCRIPTOR);
								if (length > STAGE_LIMITS.TOPIC_MAX) {
									return i18n._(STAGE_TOPIC_TOO_LONG_DESCRIPTOR, {max: STAGE_LIMITS.TOPIC_MAX});
								}
								return true;
							},
						})}
						autoComplete="off"
						autoFocus={true}
						error={form.formState.errors.topic?.message}
						label={i18n._(STAGE_TOPIC_LABEL_DESCRIPTOR)}
						maxLength={STAGE_LIMITS.TOPIC_MAX}
						minLength={STAGE_LIMITS.TOPIC_MIN}
						placeholder={i18n._(STAGE_TOPIC_PLACEHOLDER_DESCRIPTOR)}
						required={true}
					/>
					{canNotify && (
						<Controller
							name="notifyEveryone"
							control={form.control}
							render={({field}) => (
								<Switch
									label={i18n._(NOTIFY_EVERYONE_DESCRIPTOR)}
									description={i18n._(NOTIFY_EVERYONE_DESCRIPTION_DESCRIPTOR)}
									value={field.value}
									onChange={field.onChange}
									data-flx="voice.stage-topic-modal.switch.notify-everyone"
								/>
							)}
							data-flx="voice.stage.stage-topic-modal.controller"
						/>
					)}
				</Modal.Content>
				<Modal.Footer data-flx="voice.stage-topic-modal.modal-footer">
					<Button onClick={ModalCommands.pop} variant="secondary" data-flx="voice.stage-topic-modal.button.cancel">
						{i18n._(CANCEL_DESCRIPTOR)}
					</Button>
					<Button
						type="submit"
						submitting={form.formState.isSubmitting}
						data-flx="voice.stage-topic-modal.button.submit"
					>
						{i18n._(mode === 'start' ? START_STAGE_DESCRIPTOR : SAVE_TOPIC_DESCRIPTOR)}
					</Button>
				</Modal.Footer>
			</Form>
		</Modal.Root>
	);
});
