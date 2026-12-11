// SPDX-License-Identifier: AGPL-3.0-or-later

import {ReactionEmojiIcon} from '@app/features/app/components/shared/MessageReactionsContent';
import Channels from '@app/features/channel/state/Channels';
import {EmojiPickerPopout} from '@app/features/emoji/components/popouts/EmojiPickerPopout';
import type {FlatEmoji} from '@app/features/emoji/types/EmojiTypes';
import {ExpressionPickerSheet} from '@app/features/expressions/components/modals/ExpressionPickerSheet';
import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import styles from '@app/features/messaging/components/modals/poll/PollForm.module.css';
import type {PollDraft, PollDraftAnswer} from '@app/features/messaging/hooks/usePollDraft';
import {toReactionEmoji} from '@app/features/messaging/utils/ReactionUtils';
import {Button} from '@app/features/ui/button/Button';
import {Combobox, type ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {Input, Textarea} from '@app/features/ui/components/form/FormInput';
import {SwitchGroup, SwitchGroupItem} from '@app/features/ui/components/SwitchGroup';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PlusIcon, SmileyIcon, TrashIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useCallback, useId, useState} from 'react';

const QUESTION_DESCRIPTOR = msg({
	message: 'Question',
	comment: 'Label of the question field when creating a poll.',
});
const QUESTION_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'What do you want to ask?',
	comment: 'Placeholder of the question field when creating a poll.',
});
const ANSWERS_DESCRIPTOR = msg({
	message: 'Answers',
	comment: 'Label of the answer fields when creating a poll.',
});
const ANSWER_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Answer {number}',
	comment: 'Placeholder of one answer field when creating a poll. {number} is the position of the answer.',
});
const ADD_ANSWER_DESCRIPTOR = msg({
	message: 'Add answer',
	comment: 'Button that adds another answer field when creating a poll.',
});
const REMOVE_ANSWER_DESCRIPTOR = msg({
	message: 'Remove answer {number}',
	comment: 'Accessible label of the button that removes an answer field. {number} is the position of the answer.',
});
const ADD_EMOJI_DESCRIPTOR = msg({
	message: 'Add emoji',
	comment: 'Button that picks an emoji for a poll answer.',
});
const CHANGE_EMOJI_DESCRIPTOR = msg({
	message: 'Change emoji',
	comment: 'Button that picks a different emoji for a poll answer.',
});
const REMOVE_EMOJI_DESCRIPTOR = msg({
	message: 'Remove emoji',
	comment: 'Button that removes the emoji from a poll answer.',
});
const DURATION_DESCRIPTOR = msg({
	message: 'Duration',
	comment: 'Label of the field that sets how long a poll stays open.',
});
const ALLOW_MULTIPLE_ANSWERS_DESCRIPTOR = msg({
	message: 'Allow multiple answers',
	comment: 'Switch that lets voters pick more than one answer on a poll.',
});
const ANONYMOUS_VOTING_DESCRIPTOR = msg({
	message: 'Anonymous voting',
	comment:
		'Switch that makes a poll anonymous. In a community only members with the permission to see votes on anonymous polls can see who voted. In a group chat nobody can.',
});
const QUESTION_REQUIRED_DESCRIPTOR = msg({
	message: 'Enter a question.',
	comment: 'Error shown when someone tries to post a poll without a question.',
});
const ANSWER_REQUIRED_DESCRIPTOR = msg({
	message: 'Add at least one answer.',
	comment: 'Error shown when someone tries to post a poll without any answers.',
});
const HOURS_DESCRIPTOR = msg({
	message: '{count, plural, one {# hour} other {# hours}}',
	comment: 'Poll duration option.',
});
const DAYS_DESCRIPTOR = msg({
	message: '{count, plural, one {# day} other {# days}}',
	comment: 'Poll duration option.',
});
const WEEKS_DESCRIPTOR = msg({
	message: '{count, plural, one {# week} other {# weeks}}',
	comment: 'Poll duration option.',
});

export function durationToLabel(i18n: I18n, hours: number): string {
	if (hours % 168 === 0) return i18n._(WEEKS_DESCRIPTOR, {count: hours / 168});
	if (hours % 24 === 0) return i18n._(DAYS_DESCRIPTOR, {count: hours / 24});
	return i18n._(HOURS_DESCRIPTOR, {count: hours});
}

interface PollAnswerFieldProps {
	channelId: string;
	answer: PollDraftAnswer;
	position: number;
	maxLength: number;
	canRemove: boolean;
	onChange: (patch: Partial<Omit<PollDraftAnswer, 'key'>>) => void;
	onRemove: () => void;
}

const PollAnswerField = observer(
	({channelId, answer, position, maxLength, canRemove, onChange, onRemove}: PollAnswerFieldProps) => {
		const {i18n} = useLingui();
		const [sheetOpen, setSheetOpen] = useState(false);
		const isMobile = MobileLayout.isMobileLayout();
		const numberFormat = getCachedNumberFormat(getFormattingLocale());
		const handleEmojiSelect = useCallback(
			(emoji: FlatEmoji) => {
				onChange({emoji: toReactionEmoji(emoji)});
				setSheetOpen(false);
			},
			[onChange],
		);
		const emojiLabel = i18n._(answer.emoji ? CHANGE_EMOJI_DESCRIPTOR : ADD_EMOJI_DESCRIPTOR);
		const emojiButton = (
			<FocusRing offset={-2} data-flx="messaging.poll-form.poll-answer-field.emoji-focus-ring">
				<button
					type="button"
					className={styles.emojiButton}
					aria-label={emojiLabel}
					onClick={isMobile ? () => setSheetOpen(true) : undefined}
					data-flx="messaging.poll-form.poll-answer-field.emoji-button"
				>
					{answer.emoji ? (
						<ReactionEmojiIcon
							emoji={answer.emoji}
							isHovering={false}
							data-flx="messaging.poll-form.poll-answer-field.reaction-emoji-icon"
						/>
					) : (
						<SmileyIcon weight="fill" data-flx="messaging.poll-form.poll-answer-field.smiley-icon" />
					)}
				</button>
			</FocusRing>
		);
		const emojiSlot = (
			<div className={styles.emojiSlot} data-flx="messaging.poll-form.poll-answer-field.emoji-slot">
				{isMobile ? (
					emojiButton
				) : (
					<Popout
						render={({onClose}) => (
							<EmojiPickerPopout
								channelId={channelId}
								handleSelect={handleEmojiSelect}
								onClose={onClose}
								data-flx="messaging.poll-form.poll-answer-field.emoji-picker-popout"
							/>
						)}
						position="bottom-start"
						uniqueId={`poll-answer-emoji-${answer.key}`}
						animationType="none"
						data-flx="messaging.poll-form.poll-answer-field.popout"
					>
						{emojiButton}
					</Popout>
				)}
				{answer.emoji && (
					<FocusRing offset={-2} data-flx="messaging.poll-form.poll-answer-field.clear-focus-ring">
						<button
							type="button"
							className={styles.clearEmojiButton}
							aria-label={i18n._(REMOVE_EMOJI_DESCRIPTOR)}
							onClick={() => onChange({emoji: null})}
							data-flx="messaging.poll-form.poll-answer-field.clear-emoji-button.change"
						>
							<XIcon weight="bold" data-flx="messaging.poll-form.poll-answer-field.x-icon" />
						</button>
					</FocusRing>
				)}
			</div>
		);
		return (
			<div className={styles.answerRow} data-flx="messaging.poll-form.poll-answer-field.answer-row">
				<div className={styles.answerInput} data-flx="messaging.poll-form.poll-answer-field.answer-input">
					<Input
						value={answer.text}
						maxLength={maxLength}
						placeholder={i18n._(ANSWER_PLACEHOLDER_DESCRIPTOR, {number: position})}
						aria-label={i18n._(ANSWER_PLACEHOLDER_DESCRIPTOR, {number: position})}
						onChange={(event) => onChange({text: event.target.value})}
						leftElement={emojiSlot}
						rightElement={
							<span
								className={styles.counter}
								aria-hidden={true}
								data-flx="messaging.poll-form.poll-answer-field.counter"
							>
								{numberFormat.format(answer.text.length)}/{numberFormat.format(maxLength)}
							</span>
						}
						data-flx="messaging.poll-form.poll-answer-field.input.change"
					/>
				</div>
				{canRemove && (
					<FocusRing offset={-2} data-flx="messaging.poll-form.poll-answer-field.remove-focus-ring">
						<button
							type="button"
							className={styles.removeButton}
							aria-label={i18n._(REMOVE_ANSWER_DESCRIPTOR, {number: position})}
							onClick={onRemove}
							data-flx="messaging.poll-form.poll-answer-field.remove-button.remove"
						>
							<TrashIcon weight="fill" data-flx="messaging.poll-form.poll-answer-field.trash-icon" />
						</button>
					</FocusRing>
				)}
				{isMobile && (
					<ExpressionPickerSheet
						isOpen={sheetOpen}
						onClose={() => setSheetOpen(false)}
						channelId={channelId}
						onEmojiSelect={handleEmojiSelect}
						visibleTabs={['emojis']}
						data-flx="messaging.poll-form.poll-answer-field.expression-picker-sheet"
					/>
				)}
			</div>
		);
	},
);

interface PollFormProps {
	channelId: string;
	draft: PollDraft;
	questionRef?: React.Ref<HTMLTextAreaElement>;
}

export const PollForm = observer(({channelId, draft, questionRef}: PollFormProps) => {
	const {i18n} = useLingui();
	const answersLabelId = useId();
	const canBeAnonymous = Channels.getChannel(channelId)?.type !== ChannelTypes.DM;
	const durationOptions: Array<ComboboxOption<number>> = draft.durationOptions.map((hours) => ({
		value: hours,
		label: durationToLabel(i18n, hours),
	}));
	return (
		<div className={styles.form} data-flx="messaging.poll-form.form">
			<Textarea
				ref={questionRef}
				label={i18n._(QUESTION_DESCRIPTOR)}
				value={draft.question}
				placeholder={i18n._(QUESTION_PLACEHOLDER_DESCRIPTOR)}
				maxLength={draft.limits.questionLength}
				minRows={1}
				maxRows={4}
				showCharacterCount={true}
				error={draft.errors.has('question') ? i18n._(QUESTION_REQUIRED_DESCRIPTOR) : undefined}
				onChange={(event) => draft.setQuestion(event.target.value)}
				data-flx="messaging.poll-form.textarea.change"
			/>
			<div
				className={styles.answers}
				role="group"
				aria-labelledby={answersLabelId}
				data-flx="messaging.poll-form.answers"
			>
				<span id={answersLabelId} className={styles.sectionLabel} data-flx="messaging.poll-form.section-label">
					{i18n._(ANSWERS_DESCRIPTOR)}
				</span>
				{draft.answers.map((answer, index) => (
					<PollAnswerField
						key={answer.key}
						channelId={channelId}
						answer={answer}
						position={index + 1}
						maxLength={draft.limits.answerLength}
						canRemove={draft.answers.length > 1}
						onChange={(patch) => draft.updateAnswer(answer.key, patch)}
						onRemove={() => draft.removeAnswer(answer.key)}
						data-flx="messaging.poll-form.poll-answer-field"
					/>
				))}
				{draft.errors.has('answers') && (
					<span className={styles.error} role="alert" data-flx="messaging.poll-form.error">
						{i18n._(ANSWER_REQUIRED_DESCRIPTOR)}
					</span>
				)}
				{draft.answers.length < draft.limits.answers && (
					<div className={styles.addAnswer} data-flx="messaging.poll-form.add-answer">
						<Button
							variant="secondary"
							small
							leftIcon={<PlusIcon weight="bold" data-flx="messaging.poll-form.plus-icon" />}
							onClick={draft.addAnswer}
							data-flx="messaging.poll-form.button.add-answer"
						>
							{i18n._(ADD_ANSWER_DESCRIPTOR)}
						</Button>
					</div>
				)}
			</div>
			<Combobox<number>
				label={i18n._(DURATION_DESCRIPTOR)}
				value={draft.duration}
				options={durationOptions}
				onChange={draft.setDuration}
				isSearchable={false}
				data-flx="messaging.poll-form.combobox.set-duration"
			/>
			<SwitchGroup data-flx="messaging.poll-form.switch-group">
				<SwitchGroupItem
					label={i18n._(ALLOW_MULTIPLE_ANSWERS_DESCRIPTOR)}
					value={draft.allowMultiselect}
					onChange={draft.setAllowMultiselect}
					data-flx="messaging.poll-form.switch-group-item.set-allow-multiselect"
				/>
				{canBeAnonymous && (
					<SwitchGroupItem
						label={i18n._(ANONYMOUS_VOTING_DESCRIPTOR)}
						value={draft.anonymousVoting}
						onChange={draft.setAnonymousVoting}
						data-flx="messaging.poll-form.switch-group-item.set-anonymous-voting"
					/>
				)}
			</SwitchGroup>
		</div>
	);
});
