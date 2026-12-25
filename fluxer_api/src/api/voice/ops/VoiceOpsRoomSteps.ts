// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceStageDrainStep} from '@app/api/voice/FluxerVoiceStageTreeStore';
import type {VoiceOpsRoomStep} from '@fluxer/constants/src/VoiceOpsConstants';

export type VoiceOpsRoomJobKind = 'move' | 'span';

const VOICE_OPS_ROOM_EVENTS = [
	'start',
	'abort',
	'prepared',
	'prepare_failed',
	'targets_exhausted',
	'span_ready',
	'link_failed',
	'promoted',
	'hand_home_skipped',
	'hand_home_failed',
	'participants_done',
	'span_kept',
	'legacy_done',
	'deadline',
	'released',
	'unlinked',
	'abort_done',
	'abort_failed',
] as const;
export type VoiceOpsRoomEvent = (typeof VOICE_OPS_ROOM_EVENTS)[number];

type VoiceOpsRoomTimeout = 'none' | 'fixed' | 'job_deadline' | 'tombstone_lifetime';

interface VoiceOpsRoomStepSpec {
	step: VoiceOpsRoomStep;
	terminal: boolean;
	timeout: VoiceOpsRoomTimeout;
	timeoutMs: number | null;
	onTimeout: VoiceOpsRoomEvent | null;
}

const VOICE_RESUME_WINDOW_MS = 60_000;
const VOICE_MOVE_TOMBSTONE_EXTRA_MS = 10_000;
const VOICE_MOVE_TOMBSTONE_MS = VOICE_RESUME_WINDOW_MS + VOICE_MOVE_TOMBSTONE_EXTRA_MS;

export const VOICE_OPS_RESERVE_TARGETS_MAX = 3;
export const VOICE_OPS_HAND_HOME_ATTEMPTS_MAX = 3;
const RESERVING_MS = 5_000;
const LINKING_MS = 10_000;
export const VOICE_OPS_HANDING_HOME_MS = 10_000;
const MOVING_MS = 120_000;
const UNLINKING_MS = 5_000;
const VOICE_OPS_ABORTING_MS = MOVING_MS + UNLINKING_MS;

const VOICE_OPS_ROOM_STEP_SPECS: ReadonlyArray<VoiceOpsRoomStepSpec> = [
	{step: 'planned', terminal: false, timeout: 'none', timeoutMs: null, onTimeout: null},
	{step: 'reserving', terminal: false, timeout: 'fixed', timeoutMs: RESERVING_MS, onTimeout: 'prepare_failed'},
	{step: 'linking', terminal: false, timeout: 'fixed', timeoutMs: LINKING_MS, onTimeout: 'link_failed'},
	{
		step: 'handing_home',
		terminal: false,
		timeout: 'fixed',
		timeoutMs: VOICE_OPS_HANDING_HOME_MS,
		onTimeout: 'hand_home_failed',
	},
	{step: 'moving', terminal: false, timeout: 'fixed', timeoutMs: MOVING_MS, onTimeout: 'participants_done'},
	{step: 'legacy', terminal: false, timeout: 'job_deadline', timeoutMs: null, onTimeout: 'deadline'},
	{step: 'releasing', terminal: false, timeout: 'tombstone_lifetime', timeoutMs: null, onTimeout: 'released'},
	{step: 'unlinking', terminal: false, timeout: 'fixed', timeoutMs: UNLINKING_MS, onTimeout: 'unlinked'},
	{step: 'done', terminal: true, timeout: 'none', timeoutMs: null, onTimeout: null},
	{step: 'aborting', terminal: false, timeout: 'fixed', timeoutMs: VOICE_OPS_ABORTING_MS, onTimeout: 'abort_failed'},
	{step: 'aborted', terminal: true, timeout: 'none', timeoutMs: null, onTimeout: null},
	{step: 'failed', terminal: true, timeout: 'none', timeoutMs: null, onTimeout: null},
];

const SPEC_BY_STEP = new Map(VOICE_OPS_ROOM_STEP_SPECS.map((spec) => [spec.step, spec]));

interface VoiceOpsRoomTransition {
	kind: VoiceOpsRoomJobKind;
	from: VoiceOpsRoomStep;
	event: VoiceOpsRoomEvent;
	to: VoiceOpsRoomStep;
}

const SHARED: ReadonlyArray<[VoiceOpsRoomStep, VoiceOpsRoomEvent, VoiceOpsRoomStep]> = [
	['planned', 'start', 'reserving'],
	['planned', 'abort', 'aborted'],
	['reserving', 'prepared', 'linking'],
	['reserving', 'prepare_failed', 'reserving'],
	['reserving', 'targets_exhausted', 'failed'],
	['reserving', 'abort', 'aborting'],
	['linking', 'span_ready', 'handing_home'],
	['linking', 'link_failed', 'aborting'],
	['linking', 'abort', 'aborting'],
	['handing_home', 'promoted', 'moving'],
	['handing_home', 'hand_home_skipped', 'moving'],
	['handing_home', 'hand_home_failed', 'moving'],
	['handing_home', 'abort', 'aborting'],
];

const MOVE_ONLY: ReadonlyArray<[VoiceOpsRoomStep, VoiceOpsRoomEvent, VoiceOpsRoomStep]> = [
	['moving', 'participants_done', 'legacy'],
	['moving', 'abort', 'aborting'],
	['legacy', 'legacy_done', 'releasing'],
	['legacy', 'deadline', 'releasing'],
	['legacy', 'abort', 'aborting'],
	['releasing', 'released', 'unlinking'],
	['releasing', 'abort', 'aborting'],
	['unlinking', 'unlinked', 'done'],
	['unlinking', 'abort', 'aborting'],
	['aborting', 'abort_done', 'aborted'],
	['aborting', 'abort_failed', 'failed'],
];

const SPAN_ONLY: ReadonlyArray<[VoiceOpsRoomStep, VoiceOpsRoomEvent, VoiceOpsRoomStep]> = [
	['moving', 'participants_done', 'legacy'],
	['moving', 'span_kept', 'done'],
	['moving', 'abort', 'aborting'],
	['legacy', 'legacy_done', 'done'],
	['legacy', 'deadline', 'done'],
	['legacy', 'abort', 'aborting'],
	['releasing', 'abort', 'aborting'],
	['unlinking', 'abort', 'aborting'],
	['aborting', 'abort_done', 'aborted'],
	['aborting', 'abort_failed', 'failed'],
];

function rows(
	kind: VoiceOpsRoomJobKind,
	table: ReadonlyArray<[VoiceOpsRoomStep, VoiceOpsRoomEvent, VoiceOpsRoomStep]>,
): Array<VoiceOpsRoomTransition> {
	return table.map(([from, event, to]) => ({kind, from, event, to}));
}

const VOICE_OPS_ROOM_TRANSITIONS: ReadonlyArray<VoiceOpsRoomTransition> = [
	...rows('move', SHARED),
	...rows('move', MOVE_ONLY),
	...rows('span', SHARED),
	...rows('span', SPAN_ONLY),
];

const TRANSITION_INDEX = new Map(
	VOICE_OPS_ROOM_TRANSITIONS.map((transition) => [
		`${transition.kind}\u0000${transition.from}\u0000${transition.event}`,
		transition.to,
	]),
);

function voiceOpsRoomStepSpec(step: VoiceOpsRoomStep): VoiceOpsRoomStepSpec {
	const spec = SPEC_BY_STEP.get(step);
	if (spec === undefined) throw new Error(`unknown room step ${step}`);
	return spec;
}

export function nextVoiceOpsRoomStep(
	kind: VoiceOpsRoomJobKind,
	step: VoiceOpsRoomStep,
	event: VoiceOpsRoomEvent,
): VoiceOpsRoomStep | null {
	return TRANSITION_INDEX.get(`${kind}\u0000${step}\u0000${event}`) ?? null;
}

export function voiceOpsRoomTimeoutEvent(step: VoiceOpsRoomStep): VoiceOpsRoomEvent | null {
	return voiceOpsRoomStepSpec(step).onTimeout;
}

export function voiceOpsRoomStepDeadlineMs(
	step: VoiceOpsRoomStep,
	enteredAtMs: number,
	jobDeadlineMs: number | null,
): number | null {
	const spec = voiceOpsRoomStepSpec(step);
	switch (spec.timeout) {
		case 'fixed':
			return enteredAtMs + spec.timeoutMs!;
		case 'job_deadline':
			return jobDeadlineMs;
		case 'tombstone_lifetime':
			return enteredAtMs + VOICE_MOVE_TOMBSTONE_MS;
		case 'none':
			return null;
	}
}

export function isTerminalVoiceOpsRoomStep(step: VoiceOpsRoomStep): boolean {
	return voiceOpsRoomStepSpec(step).terminal;
}

export type VoiceOpsStageDrainKind = 'node' | 'root';

const VOICE_OPS_STAGE_EVENTS = [
	'root_attached',
	'root_lost',
	'rerooted',
	'speakers_moved',
	'children_moved',
	'children_left',
	'listeners_moved',
	'deadline',
	'detached',
	'released',
] as const;
export type VoiceOpsStageEvent = (typeof VOICE_OPS_STAGE_EVENTS)[number];

export type VoiceOpsStageStep = VoiceStageDrainStep | 'done' | 'failed';

export const VOICE_OPS_STAGE_ATTACH_CONFIRM_MS = 10_000;
export const VOICE_OPS_STAGE_STEP_MS = 120_000;
const VOICE_OPS_STAGE_DEADLINE_GRACE_MS = 30_000;

const STAGE_SHARED: ReadonlyArray<[VoiceOpsStageStep, VoiceOpsStageEvent, VoiceOpsStageStep]> = [
	['reparenting', 'children_moved', 'listeners'],
	['reparenting', 'deadline', 'releasing'],
	['detaching', 'detached', 'done'],
	['detaching', 'children_left', 'reparenting'],
	['detaching', 'deadline', 'releasing'],
	['releasing', 'released', 'failed'],
];

const STAGE_NODE_ONLY: ReadonlyArray<[VoiceOpsStageStep, VoiceOpsStageEvent, VoiceOpsStageStep]> = [
	['listeners', 'listeners_moved', 'speakers'],
	['listeners', 'deadline', 'speakers'],
	['speakers', 'speakers_moved', 'detaching'],
	['speakers', 'deadline', 'detaching'],
];

const STAGE_ROOT_ONLY: ReadonlyArray<[VoiceOpsStageStep, VoiceOpsStageEvent, VoiceOpsStageStep]> = [
	['attaching_root', 'root_attached', 'rerooting'],
	['attaching_root', 'deadline', 'releasing'],
	['rerooting', 'rerooted', 'speakers'],
	['rerooting', 'root_lost', 'attaching_root'],
	['rerooting', 'deadline', 'releasing'],
	['speakers', 'speakers_moved', 'reparenting'],
	['speakers', 'deadline', 'reparenting'],
	['listeners', 'listeners_moved', 'detaching'],
	['listeners', 'deadline', 'detaching'],
];

interface VoiceOpsStageTransition {
	kind: VoiceOpsStageDrainKind;
	from: VoiceOpsStageStep;
	event: VoiceOpsStageEvent;
	to: VoiceOpsStageStep;
}

const VOICE_OPS_STAGE_TRANSITIONS: ReadonlyArray<VoiceOpsStageTransition> = [
	...STAGE_SHARED.map(([from, event, to]) => ({kind: 'node' as const, from, event, to})),
	...STAGE_NODE_ONLY.map(([from, event, to]) => ({kind: 'node' as const, from, event, to})),
	...STAGE_SHARED.map(([from, event, to]) => ({kind: 'root' as const, from, event, to})),
	...STAGE_ROOT_ONLY.map(([from, event, to]) => ({kind: 'root' as const, from, event, to})),
];

const STAGE_TRANSITION_INDEX = new Map(
	VOICE_OPS_STAGE_TRANSITIONS.map((transition) => [
		`${transition.kind}\u0000${transition.from}\u0000${transition.event}`,
		transition.to,
	]),
);

export function voiceOpsStageFirstStep(kind: VoiceOpsStageDrainKind): VoiceStageDrainStep {
	return kind === 'root' ? 'attaching_root' : 'reparenting';
}

export function nextVoiceOpsStageStep(
	kind: VoiceOpsStageDrainKind,
	step: VoiceOpsStageStep,
	event: VoiceOpsStageEvent,
): VoiceOpsStageStep | null {
	return STAGE_TRANSITION_INDEX.get(`${kind}\u0000${step}\u0000${event}`) ?? null;
}

const VOICE_OPS_STAGE_DRAIN_MAX_MS =
	VOICE_OPS_STAGE_STEP_MS * new Set(VOICE_OPS_STAGE_TRANSITIONS.map((transition) => transition.from)).size +
	VOICE_OPS_STAGE_DEADLINE_GRACE_MS;

export function voiceOpsStageDrainDeadlineMs(startedAt: number, jobDeadlineAt: number | null): number {
	const bound = startedAt + VOICE_OPS_STAGE_DRAIN_MAX_MS;
	return jobDeadlineAt === null ? bound : Math.min(bound, jobDeadlineAt + VOICE_OPS_STAGE_DEADLINE_GRACE_MS);
}
