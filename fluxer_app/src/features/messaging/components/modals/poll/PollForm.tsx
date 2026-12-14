// SPDX-License-Identifier: AGPL-3.0-or-later

import {ReactionEmojiIcon} from '@app/features/app/components/shared/MessageReactionsContent';
import {EmojiPickerPopout} from '@app/features/emoji/components/popouts/EmojiPickerPopout';
import type {FlatEmoji} from '@app/features/emoji/types/EmojiTypes';
import {ExpressionPickerSheet} from '@app/features/expressions/components/modals/ExpressionPickerSheet';
import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import {getEmojiWireText} from '@app/features/lexical/composer/ComposerInsertion';
import styles from '@app/features/messaging/components/modals/poll/PollForm.module.css';
import {getPollPrivacy, PollPrivacyLine} from '@app/features/messaging/components/poll/PollPrivacyLine';
import type {PollDraft, PollDraftAnswer} from '@app/features/messaging/hooks/usePollDraft';
import {
	channelLetsModeratorsSeeVotes,
	isGroupDmChannel,
	isSmallGroupChannel,
} from '@app/features/messaging/utils/PollUtils';
import {toReactionEmoji} from '@app/features/messaging/utils/ReactionUtils';
import {Accordion} from '@app/features/ui/accordion/Accordion';
import {Button} from '@app/features/ui/button/Button';
import {Combobox, type ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {Input, Textarea} from '@app/features/ui/components/form/FormInput';
import {SwitchGroup, SwitchGroupItem} from '@app/features/ui/components/SwitchGroup';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import {RadioGroup, type RadioOption} from '@app/features/ui/radio_group/RadioGroup';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {PollResultsVisibility} from '@fluxer/constants/src/PollConstants';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PlusIcon, SmileyIcon, TrashIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {type ReactNode, type RefObject, useCallback, useId, useState} from 'react';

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
const VOTES_DESCRIPTOR = msg({
	message: 'Votes',
	comment: 'Label of the choice between public and anonymous votes when creating a poll.',
});
const PUBLIC_VOTES_DESCRIPTOR = msg({
	message: 'Public',
	comment: 'Option when creating a poll. Everyone who can see the poll can see who voted for each answer.',
});
const ANONYMOUS_VOTES_DESCRIPTOR = msg({
	message: 'Anonymous',
	comment: 'Option when creating a poll. Other members only see the vote counts, not who voted for which answer.',
});
const SHOW_RESULTS_DESCRIPTOR = msg({
	message: 'Show results',
	comment: 'Label of the choice of when the vote counts of a poll are shown, when creating a poll.',
});
const RESULTS_ALWAYS_DESCRIPTOR = msg({
	message: 'Always',
	comment: 'Option when creating a poll. The vote counts are shown at any time.',
});
const RESULTS_ALWAYS_HINT_DESCRIPTOR = msg({
	message: 'Everyone can see the counts while the poll is open.',
	comment: 'Hint under the Always option of Show results when creating a poll.',
});
const RESULTS_AFTER_VOTING_DESCRIPTOR = msg({
	message: 'After voting',
	comment: 'Option when creating a poll. Each person sees the vote counts once they have voted.',
});
const RESULTS_AFTER_VOTING_HINT_DESCRIPTOR = msg({
	message: 'People see the counts once they vote.',
	comment: 'Hint under the After voting option of Show results when creating a poll.',
});
const RESULTS_AFTER_END_DESCRIPTOR = msg({
	message: 'When the poll ends',
	comment: 'Option when creating a poll. The vote counts are shown once the poll has ended.',
});
const RESULTS_AFTER_END_HINT_DESCRIPTOR = msg({
	message: 'Counts stay hidden until the poll ends.',
	comment: 'Hint under the When the poll ends option of Show results when creating a poll.',
});
const SETTINGS_FIXED_DESCRIPTOR = msg({
	message: "You can't change these after posting.",
	comment: 'Small note at the bottom of the poll creation form. The poll settings are fixed once the poll is posted.',
});
const MORE_OPTIONS_DESCRIPTOR = msg({
	message: 'More options',
	comment: 'Title of the collapsed section with the less common poll settings, such as when results are shown.',
});
const RESULTS_SUMMARY_ALWAYS_DESCRIPTOR = msg({
	message: 'Results always shown',
	comment: 'Summary next to More options when creating a poll. The vote counts are shown at any time.',
});
const RESULTS_SUMMARY_AFTER_VOTING_DESCRIPTOR = msg({
	message: 'Results shown after voting',
	comment: 'Summary next to More options when creating a poll. Each person sees the vote counts once they have voted.',
});
const RESULTS_SUMMARY_AFTER_END_DESCRIPTOR = msg({
	message: 'Results shown when the poll ends',
	comment: 'Summary next to More options when creating a poll. The vote counts are shown once the poll has ended.',
});
const SUMMARY_WITH_MULTIPLE_ANSWERS_DESCRIPTOR = msg({
	message: '{results}, multiple answers allowed',
	comment:
		'Summary next to More options when creating a poll that allows more than one answer. {results} is a summary such as "Results shown when the poll ends".',
});
const ADD_EMOJI_TO_QUESTION_DESCRIPTOR = msg({
	message: 'Add emoji to question',
	comment: 'Button next to the poll question field that inserts an emoji into the question.',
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

interface PollEmojiPickerProps {
	channelId: string;
	uniqueId: string;
	label: string;
	onSelect: (emoji: FlatEmoji) => void;
	children: ReactNode;
}

const PollEmojiPicker = observer(({channelId, uniqueId, label, onSelect, children}: PollEmojiPickerProps) => {
	const [sheetOpen, setSheetOpen] = useState(false);
	const isMobile = MobileLayout.isMobileLayout();
	const handleSelect = useCallback(
		(emoji: FlatEmoji) => {
			onSelect(emoji);
			setSheetOpen(false);
		},
		[onSelect],
	);
	const button = (
		<FocusRing offset={-2} data-flx="messaging.poll-form.poll-emoji-picker.focus-ring">
			<button
				type="button"
				className={styles.emojiButton}
				aria-label={label}
				onClick={isMobile ? () => setSheetOpen(true) : undefined}
				data-flx="messaging.poll-form.poll-emoji-picker.button"
			>
				{children}
			</button>
		</FocusRing>
	);
	if (isMobile) {
		return (
			<>
				{button}
				<ExpressionPickerSheet
					isOpen={sheetOpen}
					onClose={() => setSheetOpen(false)}
					channelId={channelId}
					onEmojiSelect={handleSelect}
					visibleTabs={['emojis']}
					data-flx="messaging.poll-form.poll-emoji-picker.expression-picker-sheet"
				/>
			</>
		);
	}
	return (
		<Popout
			render={({onClose}) => (
				<EmojiPickerPopout
					channelId={channelId}
					handleSelect={handleSelect}
					onClose={onClose}
					data-flx="messaging.poll-form.poll-emoji-picker.emoji-picker-popout"
				/>
			)}
			position="bottom-start"
			uniqueId={uniqueId}
			data-flx="messaging.poll-form.poll-emoji-picker.popout"
		>
			{button}
		</Popout>
	);
});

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
		const numberFormat = getCachedNumberFormat(getFormattingLocale());
		const handleEmojiSelect = useCallback((emoji: FlatEmoji) => onChange({emoji: toReactionEmoji(emoji)}), [onChange]);
		const emojiSlot = (
			<div className={styles.emojiSlot} data-flx="messaging.poll-form.poll-answer-field.emoji-slot">
				<PollEmojiPicker
					channelId={channelId}
					uniqueId={`poll-answer-emoji-${answer.key}`}
					label={i18n._(answer.emoji ? CHANGE_EMOJI_DESCRIPTOR : ADD_EMOJI_DESCRIPTOR)}
					onSelect={handleEmojiSelect}
					data-flx="messaging.poll-form.poll-answer-field.poll-emoji-picker"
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
				</PollEmojiPicker>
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
			</div>
		);
	},
);

const RESULTS_SUMMARY_DESCRIPTORS: Readonly<Record<PollResultsVisibility, MessageDescriptor>> = {
	[PollResultsVisibility.ALWAYS]: RESULTS_SUMMARY_ALWAYS_DESCRIPTOR,
	[PollResultsVisibility.AFTER_VOTING]: RESULTS_SUMMARY_AFTER_VOTING_DESCRIPTOR,
	[PollResultsVisibility.AFTER_END]: RESULTS_SUMMARY_AFTER_END_DESCRIPTOR,
};

function insertAtSelection(field: HTMLTextAreaElement | null, value: string, text: string): string {
	if (!field) return value + text;
	const start = field.selectionStart ?? value.length;
	const end = field.selectionEnd ?? value.length;
	return value.slice(0, start) + text + value.slice(end);
}

interface PollFormProps {
	channelId: string;
	draft: PollDraft;
	questionRef: RefObject<HTMLTextAreaElement | null>;
}

export const PollForm = observer(({channelId, draft, questionRef}: PollFormProps) => {
	const {i18n} = useLingui();
	const answersLabelId = useId();
	const moreOptionsId = useId();
	const votesOptions: ReadonlyArray<RadioOption<boolean>> = [
		{value: false, name: i18n._(PUBLIC_VOTES_DESCRIPTOR)},
		{value: true, name: i18n._(ANONYMOUS_VOTES_DESCRIPTOR)},
	];
	const resultsOptions: ReadonlyArray<RadioOption<PollResultsVisibility>> = [
		{
			value: PollResultsVisibility.ALWAYS,
			name: i18n._(RESULTS_ALWAYS_DESCRIPTOR),
			desc: i18n._(RESULTS_ALWAYS_HINT_DESCRIPTOR),
		},
		{
			value: PollResultsVisibility.AFTER_VOTING,
			name: i18n._(RESULTS_AFTER_VOTING_DESCRIPTOR),
			desc: i18n._(RESULTS_AFTER_VOTING_HINT_DESCRIPTOR),
		},
		{
			value: PollResultsVisibility.AFTER_END,
			name: i18n._(RESULTS_AFTER_END_DESCRIPTOR),
			desc: i18n._(RESULTS_AFTER_END_HINT_DESCRIPTOR),
		},
	];
	const privacy = getPollPrivacy(draft.anonymousVoting, channelLetsModeratorsSeeVotes(channelId));
	const smallGroupWarning =
		privacy === 'anonymous' &&
		draft.resultsVisibility === PollResultsVisibility.ALWAYS &&
		isSmallGroupChannel(channelId);
	const resultsSummary = i18n._(RESULTS_SUMMARY_DESCRIPTORS[draft.resultsVisibility]);
	const moreOptionsSummary = draft.allowMultiselect
		? i18n._(SUMMARY_WITH_MULTIPLE_ANSWERS_DESCRIPTOR, {results: resultsSummary})
		: resultsSummary;
	const durationOptions: Array<ComboboxOption<number>> = draft.durationOptions.map((hours) => ({
		value: hours,
		label: durationToLabel(i18n, hours),
	}));
	const insertQuestionEmoji = useCallback(
		(emoji: FlatEmoji) => {
			const next = insertAtSelection(questionRef.current, draft.question, getEmojiWireText(emoji));
			if (next.length <= draft.limits.questionLength) draft.setQuestion(next);
		},
		[draft, questionRef],
	);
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
				actionButton={
					<PollEmojiPicker
						channelId={channelId}
						uniqueId="poll-question-emoji"
						label={i18n._(ADD_EMOJI_TO_QUESTION_DESCRIPTOR)}
						onSelect={insertQuestionEmoji}
						data-flx="messaging.poll-form.question-emoji-picker"
					>
						<SmileyIcon weight="fill" data-flx="messaging.poll-form.question-smiley-icon" />
					</PollEmojiPicker>
				}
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
			<div className={styles.answers} data-flx="messaging.poll-form.votes">
				{draft.canBeAnonymous && (
					<>
						<span className={styles.sectionLabel} aria-hidden={true} data-flx="messaging.poll-form.votes-label">
							{i18n._(VOTES_DESCRIPTOR)}
						</span>
						<RadioGroup
							options={votesOptions}
							value={draft.anonymousVoting}
							onChange={draft.setAnonymousVoting}
							aria-label={i18n._(VOTES_DESCRIPTOR)}
							data-flx="messaging.poll-form.votes-radio-group"
						/>
					</>
				)}
				<PollPrivacyLine
					privacy={privacy}
					resultsVisibility={draft.resultsVisibility}
					ended={false}
					groupDm={isGroupDmChannel(channelId)}
					smallGroupWarning={smallGroupWarning}
					className={styles.privacyLine}
					data-flx="messaging.poll-form.poll-privacy-line"
				/>
			</div>
			<Accordion
				id={`poll-more-options-${moreOptionsId}`}
				title={i18n._(MORE_OPTIONS_DESCRIPTOR)}
				description={moreOptionsSummary}
				compact={true}
				className={styles.moreOptions}
				data-flx="messaging.poll-form.more-options"
			>
				<div className={styles.settings} data-flx="messaging.poll-form.settings">
					<div className={styles.answers} data-flx="messaging.poll-form.results">
						<span className={styles.sectionLabel} aria-hidden={true} data-flx="messaging.poll-form.results-label">
							{i18n._(SHOW_RESULTS_DESCRIPTOR)}
						</span>
						<RadioGroup
							options={resultsOptions}
							value={draft.resultsVisibility}
							onChange={draft.setResultsVisibility}
							aria-label={i18n._(SHOW_RESULTS_DESCRIPTOR)}
							data-flx="messaging.poll-form.results-radio-group"
						/>
					</div>
					<SwitchGroup data-flx="messaging.poll-form.switch-group">
						<SwitchGroupItem
							label={i18n._(ALLOW_MULTIPLE_ANSWERS_DESCRIPTOR)}
							value={draft.allowMultiselect}
							onChange={draft.setAllowMultiselect}
							data-flx="messaging.poll-form.switch-group-item.set-allow-multiselect"
						/>
					</SwitchGroup>
				</div>
			</Accordion>
			<span className={styles.settingsNote} data-flx="messaging.poll-form.settings-note">
				{i18n._(SETTINGS_FIXED_DESCRIPTOR)}
			</span>
		</div>
	);
});
