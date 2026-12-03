// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {useFormSubmit} from '@app/features/app/hooks/useFormSubmit';
import Authentication from '@app/features/auth/state/Authentication';
import type {Channel} from '@app/features/channel/models/Channel';
import Guilds from '@app/features/guild/state/Guilds';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {Form} from '@app/features/ui/components/form/Form';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import styles from '@app/features/voice/components/stage/StageTopicModal.module.css';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import StageChannels from '@app/features/voice/state/StageChannels';
import {
	DISCONNECT_AND_END_DESCRIPTOR,
	EDIT_TOPIC_DESCRIPTOR,
	END_STAGE_CONFIRM_DISCONNECT_DESCRIPTOR,
	END_STAGE_CONFIRM_STAY_DESCRIPTOR,
	END_STAGE_CONFIRM_TITLE_DESCRIPTOR,
	END_STAGE_DESCRIPTOR,
	END_STAGE_TOO_BODY_DESCRIPTOR,
	END_STAGE_TOO_TITLE_DESCRIPTOR,
	JUST_DISCONNECT_DESCRIPTOR,
	NOTIFY_EVERYONE_DESCRIPTION_DESCRIPTOR,
	NOTIFY_EVERYONE_DESCRIPTOR,
	SAVE_TOPIC_DESCRIPTOR,
	STAGE_TOPIC_COUNTER_DESCRIPTOR,
	STAGE_TOPIC_LABEL_DESCRIPTOR,
	STAGE_TOPIC_PLACEHOLDER_DESCRIPTOR,
	STAGE_TOPIC_REQUIRED_DESCRIPTOR,
	STAGE_TOPIC_TOO_LONG_DESCRIPTOR,
	START_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {
	canEndStageForEveryone,
	canMentionEveryoneInStage,
	canModerateStage,
	isStageSpeakerState,
} from '@app/features/voice/utils/StageUtils';
import {isStageModerator, STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';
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

const NOTIFY_DEFAULT_MAX_MEMBERS = 50_000;

function defaultNotifyEveryone(channel: Channel): boolean {
	const saved = AppStorage.getItem(notifyKey(channel.id));
	if (saved !== null) return saved === 'true';
	return (Guilds.getGuild(channel.guildId ?? '')?.memberCount ?? 0) <= NOTIFY_DEFAULT_MAX_MEMBERS;
}

function notifyKey(channelId: string): string {
	return `StageNotifyEveryone:${channelId}`;
}

function lastTopicKey(channelId: string): string {
	return `StageLastTopic:${channelId}`;
}

interface StageTopicModalProps {
	channel: Channel;
	mode: 'start' | 'edit';
}

const StageTopicModal = observer(function StageTopicModal({channel, mode}: StageTopicModalProps) {
	const {i18n} = useLingui();
	const currentTopic = StageChannels.getInstance(channel.id)?.topic ?? '';
	const form = useForm<StageTopicFormInputs>({
		defaultValues: {
			topic:
				mode === 'edit'
					? currentTopic
					: topicFromChannel(AppStorage.getItem(lastTopicKey(channel.id)) ?? channel.topic),
			notifyEveryone: defaultNotifyEveryone(channel),
		},
	});
	const canNotify = mode === 'start' && canMentionEveryoneInStage(channel);
	const onSubmit = async (data: StageTopicFormInputs) => {
		const topic = data.topic.trim();
		AppStorage.setItem(lastTopicKey(channel.id), topic);
		if (mode === 'start') {
			if (canNotify) AppStorage.setItem(notifyKey(channel.id), String(data.notifyEveryone));
			await StageCommands.startStage(channel.id, {
				topic,
				sendStartNotification: canNotify && data.notifyEveryone,
			});
		} else {
			await StageCommands.updateStageTopic(channel.id, topic);
		}
		ModalCommands.pop();
	};
	const {handleSubmit} = useFormSubmit({form, onSubmit, defaultErrorField: 'topic'});
	const title = i18n._(mode === 'start' ? START_STAGE_DESCRIPTOR : EDIT_TOPIC_DESCRIPTOR);
	const topicLength = form.watch('topic').length;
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
						onFocus={(event) => event.currentTarget.select()}
						labelRight={
							<span className={styles.counter} data-flx="voice.stage-topic-modal.counter">
								{i18n._(STAGE_TOPIC_COUNTER_DESCRIPTOR, {count: topicLength, max: STAGE_LIMITS.TOPIC_MAX})}
							</span>
						}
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

export function openStageTopicModal(channel: Channel, mode: 'start' | 'edit'): void {
	ModalCommands.push(
		modal(() => (
			<StageTopicModal
				channel={channel}
				mode={mode}
				data-flx="voice.stage.stage-topic-modal.open-stage-topic-modal.stage-topic-modal"
			/>
		)),
	);
}

export function openEndStageConfirm(channel: Channel): void {
	ModalCommands.push(
		modal(() => (
			<EndStageConfirm
				channel={channel}
				data-flx="voice.stage.stage-topic-modal.open-end-stage-confirm.end-stage-confirm"
			/>
		)),
	);
}

const EndStageConfirm = observer(function EndStageConfirm({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const [submitting, setSubmitting] = useState(false);
	const end = async () => {
		setSubmitting(true);
		try {
			await StageCommands.endStage(channel.id, {disconnectAll: canEndStageForEveryone(channel)});
			ModalCommands.pop();
		} catch (error) {
			StageCommands.showStageActionError(error);
			setSubmitting(false);
		}
	};
	return (
		<Modal.Root
			size="small"
			centered
			className={styles.confirm}
			data-flx="voice.stage.stage-topic-modal.end-stage-confirm.modal-root"
		>
			<Modal.Header
				title={i18n._(END_STAGE_CONFIRM_TITLE_DESCRIPTOR)}
				data-flx="voice.stage.stage-topic-modal.end-stage-confirm.modal-header"
			/>
			<Modal.Content data-flx="voice.stage.stage-topic-modal.end-stage-confirm.modal-content">
				<Modal.ContentLayout data-flx="voice.stage.stage-topic-modal.end-stage-confirm.modal-content-layout">
					<Modal.Description data-flx="voice.stage.stage-topic-modal.end-stage-confirm.modal-description">
						{i18n._(
							canEndStageForEveryone(channel)
								? END_STAGE_CONFIRM_DISCONNECT_DESCRIPTOR
								: END_STAGE_CONFIRM_STAY_DESCRIPTOR,
						)}
					</Modal.Description>
				</Modal.ContentLayout>
			</Modal.Content>
			<Modal.Footer data-flx="voice.stage.stage-topic-modal.end-stage-confirm.modal-footer">
				<Button
					onClick={ModalCommands.pop}
					variant="secondary"
					data-flx="voice.stage.stage-topic-modal.end-stage-confirm.button.cancel"
				>
					{i18n._(CANCEL_DESCRIPTOR)}
				</Button>
				<Button
					variant="danger"
					submitting={submitting}
					onClick={() => void end()}
					data-flx="voice.stage.stage-topic-modal.end-stage-confirm.button.end"
				>
					{i18n._(END_STAGE_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});

function isLastStageModeratorOnStage(channel: Channel, userId: string): boolean {
	if (!StageChannels.isLive(channel.id) || !canModerateStage(channel)) return false;
	const record = channel.toJSON();
	let self = false;
	for (const voiceState of Object.values(VoiceRuntime.getAllVoiceStatesInChannel(channel.guildId ?? '', channel.id))) {
		if (!voiceState.user_id || !isStageSpeakerState(voiceState)) continue;
		if (voiceState.user_id === userId) {
			self = true;
			continue;
		}
		if (isStageModerator(PermissionUtils.computePermissions(voiceState.user_id, record))) return false;
	}
	return self;
}

export function leaveStageOrConfirm(channel: Channel, leave: () => Promise<void>): void {
	const userId = Authentication.currentUserId;
	if (!userId || !isLastStageModeratorOnStage(channel, userId)) {
		void leave();
		return;
	}
	ModalCommands.push(
		modal(() => (
			<LastModeratorLeaveConfirm
				channel={channel}
				leave={leave}
				data-flx="voice.stage.stage-topic-modal.open-last-moderator-leave-confirm.confirm"
			/>
		)),
	);
}

const LastModeratorLeaveConfirm = observer(function LastModeratorLeaveConfirm({
	channel,
	leave,
}: {
	channel: Channel;
	leave: () => Promise<void>;
}) {
	const {i18n} = useLingui();
	const [submitting, setSubmitting] = useState(false);
	const leaveOnly = () => {
		ModalCommands.pop();
		void leave();
	};
	const leaveAndEnd = async () => {
		setSubmitting(true);
		try {
			await StageCommands.endStage(channel.id, {disconnectAll: canEndStageForEveryone(channel)});
			ModalCommands.pop();
			await leave();
		} catch (error) {
			StageCommands.showStageActionError(error);
			setSubmitting(false);
		}
	};
	return (
		<Modal.Root
			size="small"
			centered
			className={styles.confirm}
			data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.modal-root"
		>
			<Modal.Header
				title={i18n._(END_STAGE_TOO_TITLE_DESCRIPTOR)}
				data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.modal-header"
			/>
			<Modal.Content data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.modal-content">
				<Modal.ContentLayout data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.modal-content-layout">
					<Modal.Description data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.modal-description">
						{i18n._(END_STAGE_TOO_BODY_DESCRIPTOR)}
					</Modal.Description>
				</Modal.ContentLayout>
			</Modal.Content>
			<Modal.Footer data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.modal-footer">
				<Button
					onClick={leaveOnly}
					variant="secondary"
					disabled={submitting}
					data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.button.leave"
				>
					{i18n._(JUST_DISCONNECT_DESCRIPTOR)}
				</Button>
				<Button
					variant="danger"
					submitting={submitting}
					onClick={() => void leaveAndEnd()}
					data-flx="voice.stage.stage-topic-modal.last-moderator-leave-confirm.button.end"
				>
					{i18n._(DISCONNECT_AND_END_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});
