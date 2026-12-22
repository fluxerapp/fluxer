// SPDX-License-Identifier: AGPL-3.0-or-later

import {Limits} from '@app/features/app/utils/UserLimits';
import type {ReactionEmoji} from '@app/features/messaging/utils/ReactionUtils';
import {POLL_DEFAULT_DURATION_HOURS, PollLayoutTypes, PollResultsVisibility} from '@fluxer/constants/src/PollConstants';
import type {MessageCreatePoll} from '@fluxer/schema/src/domains/message/PollSchemas';
import {useCallback, useMemo, useRef, useState} from 'react';

const INITIAL_ANSWER_COUNT = 2;
export const POLL_DURATION_PRESETS_HOURS: ReadonlyArray<number> = [1, 4, 8, 24, 72, 168];

export interface PollDraftAnswer {
	key: number;
	text: string;
	emoji: ReactionEmoji | null;
}

export type PollDraftError = 'question' | 'answers';

function toRequestEmoji(
	emoji: ReactionEmoji,
): NonNullable<MessageCreatePoll['answers'][number]['poll_media']['emoji']> {
	if (emoji.id) return {id: emoji.id, name: emoji.name, animated: emoji.animated === true};
	return {name: emoji.name};
}

export function usePollDraft(canBeAnonymous: boolean) {
	const limits = useMemo(() => Limits.getPollLimits(), []);
	const nextKey = useRef(INITIAL_ANSWER_COUNT);
	const createAnswers = useCallback((): Array<PollDraftAnswer> => {
		const answers = Array.from({length: INITIAL_ANSWER_COUNT}, (_, index) => ({
			key: nextKey.current + index,
			text: '',
			emoji: null,
		}));
		nextKey.current += INITIAL_ANSWER_COUNT;
		return answers;
	}, []);
	const durationOptions = useMemo(
		() => POLL_DURATION_PRESETS_HOURS.filter((hours) => hours <= limits.durationHours),
		[limits.durationHours],
	);
	const defaultDuration = durationOptions.includes(POLL_DEFAULT_DURATION_HOURS)
		? POLL_DEFAULT_DURATION_HOURS
		: (durationOptions.at(-1) ?? 1);
	const [question, setQuestionState] = useState('');
	const [answers, setAnswers] = useState<Array<PollDraftAnswer>>(createAnswers);
	const [duration, setDuration] = useState(defaultDuration);
	const [allowMultiselect, setAllowMultiselect] = useState(false);
	const [anonymousVoting, setAnonymousVoting] = useState(false);
	const [resultsVisibilityChoice, setResultsVisibilityChoice] = useState<PollResultsVisibility | null>(null);
	const [errors, setErrors] = useState<ReadonlySet<PollDraftError>>(new Set());

	const clearError = useCallback((error: PollDraftError) => {
		setErrors((current) => {
			if (!current.has(error)) return current;
			const next = new Set(current);
			next.delete(error);
			return next;
		});
	}, []);
	const setQuestion = useCallback(
		(text: string) => {
			setQuestionState(text);
			clearError('question');
		},
		[clearError],
	);
	const effectiveAnonymous = canBeAnonymous && anonymousVoting;
	const resultsVisibility =
		resultsVisibilityChoice ?? (effectiveAnonymous ? PollResultsVisibility.AFTER_END : PollResultsVisibility.ALWAYS);
	const updateAnswer = useCallback(
		(key: number, patch: Partial<Omit<PollDraftAnswer, 'key'>>) => {
			setAnswers((current) => current.map((answer) => (answer.key === key ? {...answer, ...patch} : answer)));
			if (patch.text !== undefined) clearError('answers');
		},
		[clearError],
	);
	const addAnswer = useCallback(() => {
		setAnswers((current) => {
			if (current.length >= limits.answers) return current;
			const key = nextKey.current;
			nextKey.current += 1;
			return [...current, {key, text: '', emoji: null}];
		});
	}, [limits.answers]);
	const removeAnswer = useCallback((key: number) => {
		setAnswers((current) => (current.length <= 1 ? current : current.filter((answer) => answer.key !== key)));
	}, []);
	const reset = useCallback(() => {
		setQuestionState('');
		setAnswers(createAnswers());
		setDuration(defaultDuration);
		setAllowMultiselect(false);
		setAnonymousVoting(false);
		setResultsVisibilityChoice(null);
		setErrors(new Set());
	}, [createAnswers, defaultDuration]);
	const buildRequest = useCallback((): MessageCreatePoll | null => {
		const trimmedQuestion = question.trim();
		const filled = answers
			.map((answer) => ({...answer, text: answer.text.trim()}))
			.filter((answer) => answer.text.length > 0);
		const nextErrors = new Set<PollDraftError>();
		if (trimmedQuestion.length === 0) nextErrors.add('question');
		if (filled.length === 0) nextErrors.add('answers');
		setErrors(nextErrors);
		if (nextErrors.size > 0) return null;
		return {
			question: {text: trimmedQuestion},
			answers: filled.map((answer) => ({
				poll_media: {text: answer.text, ...(answer.emoji ? {emoji: toRequestEmoji(answer.emoji)} : {})},
			})),
			duration,
			allow_multiselect: allowMultiselect,
			anonymous_voting: effectiveAnonymous,
			results_visibility: resultsVisibility,
			layout_type: PollLayoutTypes.DEFAULT,
		};
	}, [allowMultiselect, answers, duration, effectiveAnonymous, question, resultsVisibility]);

	return {
		limits,
		durationOptions,
		question,
		setQuestion,
		answers,
		updateAnswer,
		addAnswer,
		removeAnswer,
		duration,
		setDuration,
		allowMultiselect,
		setAllowMultiselect,
		canBeAnonymous,
		anonymousVoting: effectiveAnonymous,
		setAnonymousVoting,
		resultsVisibility,
		setResultsVisibility: setResultsVisibilityChoice,
		errors,
		buildRequest,
		reset,
	};
}

export type PollDraft = ReturnType<typeof usePollDraft>;
