// SPDX-License-Identifier: AGPL-3.0-or-later

import {assign, initialTransition, type SnapshotFrom, setup} from 'xstate';

export interface CompactVoiceCallPresentationInput {
	readonly audioOnly?: boolean;
	readonly fillHeight?: boolean;
	readonly showAvatarFallback?: boolean;
	readonly hasRenderableCallMedia?: boolean;
	readonly contentHeight?: number | null;
}

const COMPACT_SHORT_CONTENT_HEIGHT = 280;

interface CompactVoiceCallPresentationMachineContext {
	audioOnly: boolean;
	fillHeight: boolean;
	showAvatarFallback: boolean;
	hasRenderableCallMedia: boolean;
	contentHeight: number | null;
}

type CompactVoiceCallPresentationMachineEvent = {
	type: 'presentation.update';
	input: CompactVoiceCallPresentationInput;
};

type CompactVoiceCallPresentationStateValue =
	| 'compactShortCallLayout'
	| 'compactCallLayout'
	| 'fullHeightCallLayout'
	| 'avatarFallback'
	| 'empty';

export interface CompactVoiceCallPresentationModel {
	readonly stateValue: CompactVoiceCallPresentationStateValue;
	readonly shouldRenderCallLayout: boolean;
	readonly useFullHeightCallLayout: boolean;
	readonly useShortCallLayout: boolean;
	readonly shouldShowAvatarFallback: boolean;
	readonly shouldForceFloatingHudVisible: boolean;
}

function normalizeCompactVoiceCallPresentationInput(
	input: CompactVoiceCallPresentationInput,
): CompactVoiceCallPresentationMachineContext {
	return {
		audioOnly: input.audioOnly ?? false,
		fillHeight: input.fillHeight ?? false,
		showAvatarFallback: input.showAvatarFallback ?? true,
		hasRenderableCallMedia: input.hasRenderableCallMedia ?? false,
		contentHeight: input.contentHeight ?? null,
	};
}

function shouldRenderCallLayout(context: CompactVoiceCallPresentationMachineContext): boolean {
	return !context.audioOnly && (context.hasRenderableCallMedia || context.fillHeight);
}

function shouldUseShortCallLayout(context: CompactVoiceCallPresentationMachineContext): boolean {
	const {contentHeight} = context;
	return (
		contentHeight !== null &&
		contentHeight > 0 &&
		contentHeight < COMPACT_SHORT_CONTENT_HEIGHT &&
		shouldRenderCallLayout(context)
	);
}

function shouldUseFullHeightCallLayout(context: CompactVoiceCallPresentationMachineContext): boolean {
	return context.fillHeight && shouldRenderCallLayout(context);
}

function shouldShowAvatarFallback(context: CompactVoiceCallPresentationMachineContext): boolean {
	return context.showAvatarFallback && !shouldRenderCallLayout(context);
}

const compactVoiceCallPresentationStateMachine = setup({
	types: {} as {
		context: CompactVoiceCallPresentationMachineContext;
		events: CompactVoiceCallPresentationMachineEvent;
		input: CompactVoiceCallPresentationInput;
	},
	guards: {
		usesShortCallLayout: ({context}) => shouldUseShortCallLayout(context),
		usesFullHeightCallLayout: ({context}) => shouldUseFullHeightCallLayout(context),
		usesCompactCallLayout: ({context}) => shouldRenderCallLayout(context),
		showsAvatarFallback: ({context}) => shouldShowAvatarFallback(context),
	},
	actions: {
		applyInput: assign(({event}) => normalizeCompactVoiceCallPresentationInput(event.input)),
	},
}).createMachine({
	id: 'compactVoiceCallPresentation',
	context: ({input}) => normalizeCompactVoiceCallPresentationInput(input),
	initial: 'routing',
	states: {
		routing: {
			always: [
				{guard: 'usesShortCallLayout', target: 'compactShortCallLayout'},
				{guard: 'usesFullHeightCallLayout', target: 'fullHeightCallLayout'},
				{guard: 'usesCompactCallLayout', target: 'compactCallLayout'},
				{guard: 'showsAvatarFallback', target: 'avatarFallback'},
				{target: 'empty'},
			],
		},
		compactShortCallLayout: {
			on: {
				'presentation.update': {target: 'routing', actions: 'applyInput'},
			},
		},
		fullHeightCallLayout: {
			on: {
				'presentation.update': {target: 'routing', actions: 'applyInput'},
			},
		},
		compactCallLayout: {
			on: {
				'presentation.update': {target: 'routing', actions: 'applyInput'},
			},
		},
		avatarFallback: {
			on: {
				'presentation.update': {target: 'routing', actions: 'applyInput'},
			},
		},
		empty: {
			on: {
				'presentation.update': {target: 'routing', actions: 'applyInput'},
			},
		},
	},
});

type CompactVoiceCallPresentationMachineSnapshot = SnapshotFrom<typeof compactVoiceCallPresentationStateMachine>;

function createCompactVoiceCallPresentationSnapshot(
	input: CompactVoiceCallPresentationInput,
): CompactVoiceCallPresentationMachineSnapshot {
	return initialTransition(compactVoiceCallPresentationStateMachine, input)[0];
}

function getCompactVoiceCallPresentationStateValue(
	snapshot: CompactVoiceCallPresentationMachineSnapshot,
): CompactVoiceCallPresentationStateValue {
	if (snapshot.value === 'compactShortCallLayout') return 'compactShortCallLayout';
	if (snapshot.value === 'fullHeightCallLayout') return 'fullHeightCallLayout';
	if (snapshot.value === 'compactCallLayout') return 'compactCallLayout';
	if (snapshot.value === 'avatarFallback') return 'avatarFallback';
	return 'empty';
}

function selectCompactVoiceCallPresentationModel(
	snapshot: CompactVoiceCallPresentationMachineSnapshot,
): CompactVoiceCallPresentationModel {
	const stateValue = getCompactVoiceCallPresentationStateValue(snapshot);
	const shouldRenderResolvedCallLayout =
		stateValue === 'compactShortCallLayout' ||
		stateValue === 'compactCallLayout' ||
		stateValue === 'fullHeightCallLayout';
	const shouldShowResolvedAvatarFallback = stateValue === 'avatarFallback';
	return {
		stateValue,
		shouldRenderCallLayout: shouldRenderResolvedCallLayout,
		useFullHeightCallLayout: stateValue === 'fullHeightCallLayout',
		useShortCallLayout: stateValue === 'compactShortCallLayout',
		shouldShowAvatarFallback: shouldShowResolvedAvatarFallback,
		shouldForceFloatingHudVisible: !snapshot.context.fillHeight,
	};
}

export function resolveCompactVoiceCallPresentationModel(
	input: CompactVoiceCallPresentationInput,
): CompactVoiceCallPresentationModel {
	return selectCompactVoiceCallPresentationModel(createCompactVoiceCallPresentationSnapshot(input));
}
