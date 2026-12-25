// SPDX-License-Identifier: AGPL-3.0-or-later

import {assign, initialTransition, type SnapshotFrom, setup, transition} from 'xstate';

type VoiceConnectionDisconnectReason = 'user' | 'error' | 'server';
export type VoiceConnectionLocalDisconnectReason =
	| VoiceConnectionDisconnectReason
	| 'channelMove'
	| 'abort'
	| 'replaced'
	| null;
export type VoiceConnectionFailureReason =
	| 'connectTimeout'
	| 'gatewayTimeout'
	| 'transport'
	| 'audibleTimeout'
	| 'engine'
	| 'refused'
	| 'mediaUnreachable'
	| 'engineUnavailable'
	| 'engineStopped'
	| 'transportLost'
	| null;

export type VoiceConnectionInPlaceFailure =
	| 'transport'
	| 'audibleTimeout'
	| 'engine'
	| 'refused'
	| 'mediaUnreachable'
	| 'engineUnavailable'
	| 'engineStopped'
	| 'transportLost';
export type VoiceConnectionReconnectKind = 'signal' | 'media';

export const VoiceEngineConnectionState = Object.freeze({
	Disconnected: 'disconnected',
	Connecting: 'connecting',
	Connected: 'connected',
	Reconnecting: 'reconnecting',
	SignalReconnecting: 'signalReconnecting',
	Failed: 'failed',
});

export type VoiceEngineConnectionState = (typeof VoiceEngineConnectionState)[keyof typeof VoiceEngineConnectionState];

export function asVoiceEngineConnectionState(value: unknown): VoiceEngineConnectionState {
	switch (value) {
		case VoiceEngineConnectionState.Connecting:
			return VoiceEngineConnectionState.Connecting;
		case VoiceEngineConnectionState.Connected:
			return VoiceEngineConnectionState.Connected;
		case VoiceEngineConnectionState.Reconnecting:
			return VoiceEngineConnectionState.Reconnecting;
		case VoiceEngineConnectionState.SignalReconnecting:
			return VoiceEngineConnectionState.SignalReconnecting;
		case VoiceEngineConnectionState.Failed:
			return VoiceEngineConnectionState.Failed;
		default:
			return VoiceEngineConnectionState.Disconnected;
	}
}

export interface VoiceConnectionServerUpdatePayload {
	token: string | null;
	endpoint: string | null;
	connection_id: string | null;
	guild_id?: string | null;
	channel_id?: string | null;
	e2ee_key?: string | null;
	room?: string | null;
}

interface VoiceConnectionHotSwapContext {
	pendingRoom: unknown | null;
	previousRoom: unknown | null;
	inProgress: boolean;
	abortRequested: boolean;
	queuedOperationCount: number;
}

interface VoiceConnectionMachineContext {
	room: unknown | null;
	guildId: string | null;
	channelId: string | null;
	connecting: boolean;
	connected: boolean;
	reconnecting: boolean;
	voiceServerEndpoint: string | null;
	voiceServerRoom: string | null;
	connectionId: string | null;
	connectionAttemptId: number;
	attemptLive: boolean;
	attemptStartedAt: number;
	reconnectKind: VoiceConnectionReconnectKind | null;
	signalDownSince: number | null;
	voiceServerTimeoutScheduled: boolean;
	localDisconnectReason: VoiceConnectionLocalDisconnectReason;
	failureReason: VoiceConnectionFailureReason;
	failedGuildId: string | null;
	failedChannelId: string | null;
	expectedRecovery: boolean;
	adoptingServerMove: boolean;
	hotSwap: VoiceConnectionHotSwapContext;
}

export type VoiceConnectionEvent =
	| {type: 'connection.start'; guildId: string | null; channelId: string; at: number}
	| {type: 'connection.recoverExpectation'; guildId: string | null; channelId: string; adopt: boolean; at: number}
	| {
			type: 'voiceServer.accepted';
			guildId: string | null;
			channelId: string;
			endpoint: string | null;
			room?: string | null;
			connectionId: string | null;
			isChannelMove: boolean;
			adopt?: boolean;
			at: number;
	  }
	| {type: 'voiceServer.timeout'; guildId: string | null; channelId: string}
	| {type: 'voiceServer.lost'}
	| {type: 'connection.roomReady'; room: unknown; attemptId: number}
	| {type: 'connection.failed'; reason: 'error'}
	| {type: 'connection.recover'; guildId: string | null; channelId: string; at: number}
	| {
			type: 'attempt.fail';
			attemptId: number;
			guildId: string | null;
			channelId: string;
			reason: VoiceConnectionInPlaceFailure;
	  }
	| {type: 'attempt.invalidate'}
	| {type: 'connection.connected'}
	| {type: 'connection.disconnected'; reason: VoiceConnectionDisconnectReason}
	| {type: 'connection.reconnecting'; kind: VoiceConnectionReconnectKind; at: number}
	| {type: 'connection.signalReconnecting'; at: number}
	| {type: 'connection.reconnected'}
	| {type: 'connection.disconnectForChannelMove'; adopt?: boolean}
	| {type: 'connection.updateChannel'; channelId: string}
	| {type: 'connection.acceptServerChannelChange'; channelId: string}
	| {type: 'connection.abort'}
	| {type: 'connection.reset'}
	| {type: 'connection.cleanup'}
	| {type: 'hotSwap.start'; pendingRoom: unknown; previousRoom: unknown}
	| {
			type: 'hotSwap.complete';
			room: unknown;
			endpoint: string | null;
			voiceServerRoom?: string | null;
			connectionId: string | null;
	  }
	| {type: 'hotSwap.abort'}
	| {type: 'hotSwap.reset'}
	| {type: 'hotSwap.queueOperation'}
	| {type: 'hotSwap.drainQueue'}
	| {type: 'hotSwap.clearQueue'};

export interface VoiceConnectionRejoinTarget {
	readonly guildId: string | null;
	readonly channelId: string;
}

export type VoiceConnectionServerUpdateDecision =
	| {
			type: 'recover';
			guildId: string | null;
			channelId: string;
			attemptId: number;
	  }
	| {
			type: 'ignore';
			reason: 'guild-or-channel-mismatch' | 'stale-channel-update' | 'stale-attempt';
			expectedGuildId: string | null;
			incomingGuildId: string | null;
			expectedChannelId: string | null;
			incomingChannelId: string | null;
			attemptId: number;
	  }
	| {
			type: 'accept';
			attemptId: number;
			guildId: string | null;
			resolvedChannelId: string;
			incomingChannelId: string | null;
			endpoint: string | null;
			token: string | null;
			connectionId: string | null;
			isChannelMove: boolean;
			isRegionChange: boolean;
			currentRoom: unknown | null;
			currentEndpoint: string | null;
	  };

const initialHotSwapContext: VoiceConnectionHotSwapContext = {
	pendingRoom: null,
	previousRoom: null,
	inProgress: false,
	abortRequested: false,
	queuedOperationCount: 0,
};

const initialVoiceConnectionContext: VoiceConnectionMachineContext = {
	room: null,
	guildId: null,
	channelId: null,
	connecting: false,
	connected: false,
	reconnecting: false,
	voiceServerEndpoint: null,
	voiceServerRoom: null,
	connectionId: null,
	connectionAttemptId: 0,
	attemptLive: true,
	attemptStartedAt: 0,
	reconnectKind: null,
	signalDownSince: null,
	voiceServerTimeoutScheduled: false,
	localDisconnectReason: null,
	failureReason: null,
	failedGuildId: null,
	failedChannelId: null,
	expectedRecovery: false,
	adoptingServerMove: false,
	hotSwap: initialHotSwapContext,
};

function startConnection(
	context: VoiceConnectionMachineContext,
	guildId: string | null,
	channelId: string,
	expectedRecovery: boolean,
	at: number,
	adopt = false,
): VoiceConnectionMachineContext {
	const adopting = adopt && context.adoptingServerMove && context.connected;
	return {
		...context,
		guildId,
		channelId,
		connecting: true,
		connected: adopting,
		reconnecting: false,
		connectionId: null,
		connectionAttemptId: context.connectionAttemptId + 1,
		attemptLive: true,
		attemptStartedAt: at,
		reconnectKind: null,
		signalDownSince: null,
		voiceServerTimeoutScheduled: true,
		localDisconnectReason: null,
		failureReason: null,
		failedGuildId: null,
		failedChannelId: null,
		expectedRecovery,
		adoptingServerMove: adopting,
	};
}

function disconnectConnection(
	context: VoiceConnectionMachineContext,
	reason: VoiceConnectionDisconnectReason,
): VoiceConnectionMachineContext {
	const connectionAttemptId = context.connectionAttemptId;
	const connectionId = reason === 'user' ? null : context.connectionId;
	return {
		...initialVoiceConnectionContext,
		connectionAttemptId,
		attemptLive: context.attemptLive,
		attemptStartedAt: context.attemptStartedAt,
		connectionId,
		localDisconnectReason: reason,
		expectedRecovery: reason !== 'user',
	};
}

function failConnection(
	context: VoiceConnectionMachineContext,
	failureReason: NonNullable<VoiceConnectionFailureReason>,
	target: {guildId: string | null; channelId: string | null} = context,
): VoiceConnectionMachineContext {
	return {
		...initialVoiceConnectionContext,
		connectionAttemptId: context.connectionAttemptId,
		attemptLive: context.attemptLive,
		attemptStartedAt: context.attemptStartedAt,
		connectionId: context.connectionId,
		localDisconnectReason: 'error',
		failureReason,
		failedGuildId: target.guildId,
		failedChannelId: target.channelId,
		expectedRecovery: false,
	};
}

function abortConnection(context: VoiceConnectionMachineContext): VoiceConnectionMachineContext {
	return {
		...initialVoiceConnectionContext,
		connectionAttemptId: context.connectionAttemptId,
		attemptLive: context.attemptLive,
		attemptStartedAt: context.attemptStartedAt,
		localDisconnectReason: 'abort',
		expectedRecovery: false,
	};
}

function disconnectForChannelMove(
	context: VoiceConnectionMachineContext,
	adopt: boolean,
): VoiceConnectionMachineContext {
	const adopting = adopt && context.connected;
	return {
		...initialVoiceConnectionContext,
		connectionAttemptId: context.connectionAttemptId,
		attemptLive: context.attemptLive,
		attemptStartedAt: context.attemptStartedAt,
		connectionId: context.connectionId,
		connected: adopting,
		localDisconnectReason: 'channelMove',
		expectedRecovery: true,
		adoptingServerMove: adopting,
	};
}

function loseVoiceServer(context: VoiceConnectionMachineContext): VoiceConnectionMachineContext {
	return {
		...context,
		room: null,
		connecting: true,
		connected: false,
		adoptingServerMove: false,
		reconnecting: false,
		reconnectKind: null,
		signalDownSince: null,
		voiceServerEndpoint: null,
		voiceServerRoom: null,
		expectedRecovery: true,
		hotSwap: initialHotSwapContext,
	};
}

function resetConnection(context: VoiceConnectionMachineContext): VoiceConnectionMachineContext {
	return {
		...initialVoiceConnectionContext,
		connectionAttemptId: context.connectionAttemptId,
		attemptLive: context.attemptLive,
		attemptStartedAt: context.attemptStartedAt,
	};
}

function clearHotSwap(context: VoiceConnectionMachineContext, abortRequested: boolean): VoiceConnectionMachineContext {
	return {
		...context,
		hotSwap: {
			...initialHotSwapContext,
			abortRequested,
		},
	};
}

const voiceConnectionStateMachine = setup({
	types: {} as {
		context: VoiceConnectionMachineContext;
		events: VoiceConnectionEvent;
	},
	guards: {
		isLatestRoomAttempt: ({context, event}) =>
			event.type === 'connection.roomReady' && event.attemptId === context.connectionAttemptId,
		isCurrentFailingAttempt: ({context, event}) =>
			event.type === 'attempt.fail' && event.attemptId === context.connectionAttemptId,
		shouldApplyVoiceServerTimeout: ({context, event}) =>
			event.type === 'voiceServer.timeout' && shouldApplyVoiceServerTimeout(context, event.guildId, event.channelId),
		isErrorDisconnect: ({event}) => event.type === 'connection.disconnected' && event.reason === 'error',
	},
	actions: {
		start: assign(({context, event}) =>
			event.type === 'connection.start'
				? startConnection(context, event.guildId, event.channelId, false, event.at)
				: context,
		),
		recoverExpectation: assign(({context, event}) =>
			event.type === 'connection.recoverExpectation'
				? startConnection(context, event.guildId, event.channelId, true, event.at, event.adopt === true)
				: context,
		),
		acceptVoiceServer: assign(({context, event}) => {
			if (event.type !== 'voiceServer.accepted') return context;
			const adopting = event.adopt === true && context.adoptingServerMove && context.connected;
			return {
				...context,
				room: null,
				connecting: true,
				connected: adopting,
				adoptingServerMove: adopting,
				reconnecting: false,
				guildId: event.guildId,
				channelId: event.channelId,
				voiceServerEndpoint: event.endpoint,
				voiceServerRoom: event.room ?? null,
				connectionId: event.connectionId ?? context.connectionId,
				attemptStartedAt: context.connecting ? context.attemptStartedAt : event.at,
				reconnectKind: null,
				signalDownSince: null,
				voiceServerTimeoutScheduled: false,
				localDisconnectReason: context.connected && !adopting ? ('replaced' as const) : null,
			};
		}),
		timeout: assign(({context}) => failConnection(context, 'connectTimeout')),
		failTransport: assign(({context}) => failConnection(context, 'transport')),
		failAttempt: assign(({context, event}) =>
			event.type === 'attempt.fail'
				? failConnection(context, event.reason, {guildId: event.guildId, channelId: event.channelId})
				: context,
		),
		invalidateAttempt: assign(({context}) => ({...context, attemptLive: false})),
		recover: assign(({context, event}) =>
			event.type === 'connection.recover'
				? startConnection(context, event.guildId, event.channelId, false, event.at)
				: context,
		),
		roomReady: assign(({context, event}) =>
			event.type === 'connection.roomReady' ? {...context, room: event.room} : context,
		),
		connected: assign(({context}) => ({
			...context,
			adoptingServerMove: false,
			connected: true,
			connecting: false,
			reconnecting: false,
			reconnectKind: null,
			signalDownSince: null,
			voiceServerTimeoutScheduled: false,
			localDisconnectReason: null,
			expectedRecovery: false,
		})),
		disconnected: assign(({context, event}) =>
			event.type === 'connection.disconnected' ? disconnectConnection(context, event.reason) : context,
		),
		reconnecting: assign(({context, event}) => {
			if (event.type !== 'connection.reconnecting') return context;
			return {
				...context,
				connecting: true,
				connected: false,
				adoptingServerMove: false,
				reconnecting: true,
				expectedRecovery: true,
				reconnectKind: event.kind,
				signalDownSince: event.kind === 'signal' ? (context.signalDownSince ?? event.at) : null,
			};
		}),
		signalReconnecting: assign(({context, event}) =>
			event.type === 'connection.signalReconnecting'
				? {...context, reconnectKind: 'signal' as const, signalDownSince: context.signalDownSince ?? event.at}
				: context,
		),
		reconnected: assign(({context}) => ({
			...context,
			connecting: false,
			connected: true,
			reconnecting: false,
			expectedRecovery: false,
			reconnectKind: null,
			signalDownSince: null,
		})),
		disconnectForChannelMove: assign(({context, event}) =>
			disconnectForChannelMove(context, event.type === 'connection.disconnectForChannelMove' && event.adopt === true),
		),
		loseVoiceServer: assign(({context}) => loseVoiceServer(context)),
		updateChannel: assign(({context, event}) =>
			event.type === 'connection.updateChannel'
				? {
						...context,
						channelId: event.channelId,
						connected: false,
						adoptingServerMove: false,
						connecting: true,
						reconnecting: false,
						room: null,
						expectedRecovery: true,
					}
				: context,
		),
		acceptServerChannelChange: assign(({context, event}) =>
			event.type === 'connection.acceptServerChannelChange' ? {...context, channelId: event.channelId} : context,
		),
		abort: assign(({context}) => abortConnection(context)),
		reset: assign(({context}) => resetConnection(context)),
		cleanup: assign(({context}) => ({
			...initialVoiceConnectionContext,
			connectionAttemptId: context.connectionAttemptId,
			attemptLive: context.attemptLive,
			attemptStartedAt: context.attemptStartedAt,
		})),
		startHotSwap: assign(({context, event}) =>
			event.type === 'hotSwap.start'
				? {
						...context,
						hotSwap: {
							pendingRoom: event.pendingRoom,
							previousRoom: event.previousRoom,
							inProgress: true,
							abortRequested: false,
							queuedOperationCount: 0,
						},
					}
				: context,
		),
		completeHotSwap: assign(({context, event}) => {
			if (event.type !== 'hotSwap.complete') return context;
			if (!context.hotSwap.inProgress) return context;
			const restoreConnected = context.reconnecting;
			return {
				...context,
				room: event.room,
				connected: restoreConnected ? true : context.connected,
				connecting: restoreConnected ? false : context.connecting,
				reconnecting: restoreConnected ? false : context.reconnecting,
				reconnectKind: restoreConnected ? null : context.reconnectKind,
				signalDownSince: restoreConnected ? null : context.signalDownSince,
				voiceServerEndpoint: event.endpoint,
				voiceServerRoom: event.voiceServerRoom ?? null,
				connectionId: event.connectionId ?? context.connectionId,
				hotSwap: {
					...initialHotSwapContext,
					queuedOperationCount: context.hotSwap.queuedOperationCount,
				},
			};
		}),
		abortHotSwap: assign(({context}) => clearHotSwap(context, true)),
		resetHotSwap: assign(({context}) => clearHotSwap(context, false)),
		queueHotSwapOperation: assign(({context}) => ({
			...context,
			hotSwap: {
				...context.hotSwap,
				queuedOperationCount: context.hotSwap.inProgress
					? context.hotSwap.queuedOperationCount + 1
					: context.hotSwap.queuedOperationCount,
			},
		})),
		clearHotSwapQueue: assign(({context}) => ({
			...context,
			hotSwap: {
				...context.hotSwap,
				queuedOperationCount: 0,
			},
		})),
	},
}).createMachine({
	id: 'voiceConnection',
	context: () => initialVoiceConnectionContext,
	initial: 'disconnected',
	states: {
		disconnected: {
			on: {
				'connection.start': {target: 'connecting', actions: 'start'},
				'connection.recoverExpectation': {target: 'connecting', actions: 'recoverExpectation'},
				'voiceServer.accepted': [
					{target: 'channelMove', guard: ({event}) => event.isChannelMove, actions: 'acceptVoiceServer'},
					{target: 'connecting', actions: 'acceptVoiceServer'},
				],
				'connection.disconnected': {actions: 'disconnected'},
				'connection.updateChannel': {target: 'connecting', actions: 'updateChannel'},
				'attempt.fail': {target: 'failed', guard: 'isCurrentFailingAttempt', actions: 'failAttempt'},
				'connection.cleanup': {actions: 'cleanup'},
				'connection.reset': {actions: 'reset'},
				'connection.abort': {actions: 'abort'},
			},
		},
		connecting: {
			on: {
				'voiceServer.lost': {target: 'connecting', actions: 'loseVoiceServer'},
				'connection.start': {actions: 'start'},
				'connection.recoverExpectation': {actions: 'recoverExpectation'},
				'voiceServer.accepted': [
					{target: 'channelMove', guard: ({event}) => event.isChannelMove, actions: 'acceptVoiceServer'},
					{actions: 'acceptVoiceServer'},
				],
				'voiceServer.timeout': {target: 'failed', guard: 'shouldApplyVoiceServerTimeout', actions: 'timeout'},
				'attempt.fail': {target: 'failed', guard: 'isCurrentFailingAttempt', actions: 'failAttempt'},
				'connection.roomReady': {guard: 'isLatestRoomAttempt', actions: 'roomReady'},
				'connection.failed': {target: 'failed', actions: 'failTransport'},
				'connection.connected': {target: 'connected', actions: 'connected'},
				'connection.reconnecting': {target: 'reconnecting', actions: 'reconnecting'},
				'connection.reconnected': {target: 'connected', actions: 'reconnected'},
				'connection.disconnected': [
					{target: 'failed', guard: 'isErrorDisconnect', actions: 'failTransport'},
					{target: 'disconnected', actions: 'disconnected'},
				],
				'connection.disconnectForChannelMove': {target: 'channelMove', actions: 'disconnectForChannelMove'},
				'connection.updateChannel': {actions: 'updateChannel'},
				'connection.abort': {target: 'disconnected', actions: 'abort'},
				'connection.reset': {target: 'disconnected', actions: 'reset'},
				'connection.cleanup': {target: 'disconnected', actions: 'cleanup'},
			},
		},
		connected: {
			on: {
				'voiceServer.lost': {target: 'connecting', actions: 'loseVoiceServer'},
				'connection.start': {target: 'connecting', actions: 'start'},
				'connection.recoverExpectation': {target: 'connecting', actions: 'recoverExpectation'},
				'voiceServer.accepted': [
					{target: 'channelMove', guard: ({event}) => event.isChannelMove, actions: 'acceptVoiceServer'},
					{target: 'connecting', actions: 'acceptVoiceServer'},
				],
				'connection.roomReady': {guard: 'isLatestRoomAttempt', actions: 'roomReady'},
				'connection.reconnecting': {target: 'reconnecting', actions: 'reconnecting'},
				'connection.signalReconnecting': {actions: 'signalReconnecting'},
				'connection.reconnected': {actions: 'reconnected'},
				'attempt.fail': {target: 'failed', guard: 'isCurrentFailingAttempt', actions: 'failAttempt'},
				'connection.disconnected': {target: 'disconnected', actions: 'disconnected'},
				'connection.disconnectForChannelMove': {target: 'channelMove', actions: 'disconnectForChannelMove'},
				'connection.acceptServerChannelChange': {actions: 'acceptServerChannelChange'},
				'connection.updateChannel': {target: 'connecting', actions: 'updateChannel'},
				'connection.abort': {target: 'disconnected', actions: 'abort'},
				'connection.reset': {target: 'disconnected', actions: 'reset'},
				'connection.cleanup': {target: 'disconnected', actions: 'cleanup'},
			},
		},
		reconnecting: {
			on: {
				'voiceServer.lost': {target: 'connecting', actions: 'loseVoiceServer'},
				'hotSwap.complete': {
					target: 'connected',
					guard: ({context}) => context.hotSwap.inProgress,
					actions: 'completeHotSwap',
				},
				'connection.reconnected': {target: 'connected', actions: 'reconnected'},
				'connection.connected': {target: 'connected', actions: 'connected'},
				'attempt.fail': {target: 'failed', guard: 'isCurrentFailingAttempt', actions: 'failAttempt'},
				'connection.disconnected': {target: 'disconnected', actions: 'disconnected'},
				'connection.start': {target: 'connecting', actions: 'start'},
				'connection.recoverExpectation': {target: 'connecting', actions: 'recoverExpectation'},
				'voiceServer.accepted': [
					{target: 'channelMove', guard: ({event}) => event.isChannelMove, actions: 'acceptVoiceServer'},
					{target: 'connecting', actions: 'acceptVoiceServer'},
				],
				'connection.abort': {target: 'disconnected', actions: 'abort'},
				'connection.reset': {target: 'disconnected', actions: 'reset'},
				'connection.cleanup': {target: 'disconnected', actions: 'cleanup'},
			},
		},
		channelMove: {
			on: {
				'voiceServer.lost': {target: 'connecting', actions: 'loseVoiceServer'},
				'connection.start': {target: 'connecting', actions: 'start'},
				'connection.recoverExpectation': {target: 'connecting', actions: 'recoverExpectation'},
				'voiceServer.accepted': {actions: 'acceptVoiceServer'},
				'connection.roomReady': {guard: 'isLatestRoomAttempt', actions: 'roomReady'},
				'connection.connected': {target: 'connected', actions: 'connected'},
				'connection.failed': {target: 'failed', actions: 'failTransport'},
				'attempt.fail': {target: 'failed', guard: 'isCurrentFailingAttempt', actions: 'failAttempt'},
				'connection.disconnected': [
					{target: 'failed', guard: 'isErrorDisconnect', actions: 'failTransport'},
					{target: 'disconnected', actions: 'disconnected'},
				],
				'connection.abort': {target: 'disconnected', actions: 'abort'},
				'connection.reset': {target: 'disconnected', actions: 'reset'},
				'connection.cleanup': {target: 'disconnected', actions: 'cleanup'},
			},
		},
		failed: {
			on: {
				'connection.start': {target: 'connecting', actions: 'start'},
				'connection.recover': {target: 'connecting', actions: 'recover'},
				'attempt.fail': {guard: 'isCurrentFailingAttempt', actions: 'failAttempt'},
				'connection.recoverExpectation': {target: 'connecting', actions: 'recoverExpectation'},
				'voiceServer.accepted': [
					{target: 'channelMove', guard: ({event}) => event.isChannelMove, actions: 'acceptVoiceServer'},
					{target: 'connecting', actions: 'acceptVoiceServer'},
				],
				'connection.disconnected': [{guard: 'isErrorDisconnect'}, {target: 'disconnected', actions: 'disconnected'}],
				'connection.abort': {target: 'disconnected', actions: 'abort'},
				'connection.reset': {target: 'disconnected', actions: 'reset'},
				'connection.cleanup': {target: 'disconnected', actions: 'cleanup'},
			},
		},
	},
	on: {
		'attempt.invalidate': {actions: 'invalidateAttempt'},
		'hotSwap.start': {actions: 'startHotSwap'},
		'hotSwap.complete': {actions: 'completeHotSwap'},
		'hotSwap.abort': {actions: 'abortHotSwap'},
		'hotSwap.reset': {actions: 'resetHotSwap'},
		'hotSwap.queueOperation': {actions: 'queueHotSwapOperation'},
		'hotSwap.drainQueue': {actions: 'clearHotSwapQueue'},
		'hotSwap.clearQueue': {actions: 'clearHotSwapQueue'},
	},
});

export type VoiceConnectionSnapshot = SnapshotFrom<typeof voiceConnectionStateMachine>;

export function createVoiceConnectionSnapshot(): VoiceConnectionSnapshot {
	return initialTransition(voiceConnectionStateMachine)[0];
}

export function transitionVoiceConnectionSnapshot(
	snapshot: VoiceConnectionSnapshot,
	event: VoiceConnectionEvent,
): VoiceConnectionSnapshot {
	return transition(voiceConnectionStateMachine, snapshot, event)[0] as VoiceConnectionSnapshot;
}

export function isLatestVoiceConnectionAttempt(snapshot: VoiceConnectionSnapshot, attemptId: number): boolean {
	return snapshot.context.connectionAttemptId === attemptId;
}

export function isLiveVoiceConnectionAttempt(snapshot: VoiceConnectionSnapshot, attemptId: number): boolean {
	return snapshot.context.attemptLive && snapshot.context.connectionAttemptId === attemptId;
}

export function holdsConnectingVoiceServerGrant(
	snapshot: VoiceConnectionSnapshot,
	roomAttemptId: number | null,
): boolean {
	const {context} = snapshot;
	if (!context.attemptLive || !context.connecting || context.connected) return false;
	if (context.reconnecting) return context.room !== null;
	return roomAttemptId !== null && context.connectionAttemptId === roomAttemptId;
}

export function isVoiceConnectionFailed(snapshot: VoiceConnectionSnapshot): boolean {
	return snapshot.value === 'failed';
}

export function isVoiceConnectionInChannelMove(snapshot: VoiceConnectionSnapshot): boolean {
	return snapshot.value === 'channelMove';
}

export function getVoiceConnectionFailedTarget(
	snapshot: VoiceConnectionSnapshot,
): {guildId: string | null; channelId: string} | null {
	const {failedChannelId, failedGuildId} = snapshot.context;
	if (!failedChannelId) return null;
	return {guildId: failedGuildId, channelId: failedChannelId};
}

function shouldApplyVoiceServerTimeout(
	context: VoiceConnectionMachineContext,
	guildId: string | null,
	channelId: string,
): boolean {
	return context.guildId === guildId && context.channelId === channelId && !context.connected;
}

function recoversRejoin(
	context: VoiceConnectionMachineContext,
	guildId: string | null,
	incomingChannelId: string | null,
	rejoin: VoiceConnectionRejoinTarget | null,
): rejoin is VoiceConnectionRejoinTarget {
	return (
		rejoin !== null &&
		context.channelId === null &&
		!context.connected &&
		!context.connecting &&
		rejoin.guildId === guildId &&
		rejoin.channelId === incomingChannelId
	);
}

export function selectVoiceConnectionServerUpdateDecision(
	snapshot: VoiceConnectionSnapshot,
	raw: VoiceConnectionServerUpdatePayload,
	attemptId = snapshot.context.connectionAttemptId,
	rejoin: VoiceConnectionRejoinTarget | null = null,
): VoiceConnectionServerUpdateDecision {
	const context = snapshot.context;
	const guildId = raw.guild_id ?? null;
	const endpoint = raw.endpoint ?? null;
	const token = raw.token ?? null;
	const connectionId = raw.connection_id ?? null;
	const incomingChannelId = raw.channel_id ?? null;
	const expectedGuildId = context.guildId;
	const expectedChannelId = context.channelId;
	if (recoversRejoin(context, guildId, incomingChannelId, rejoin)) {
		return {type: 'recover', guildId, channelId: rejoin.channelId, attemptId};
	}
	if (expectedGuildId !== guildId || expectedChannelId == null) {
		return {
			type: 'ignore',
			reason: 'guild-or-channel-mismatch',
			expectedGuildId,
			incomingGuildId: guildId,
			expectedChannelId,
			incomingChannelId,
			attemptId,
		};
	}
	const isChannelMove = !!(incomingChannelId && incomingChannelId !== expectedChannelId);
	if (isChannelMove && !context.connected) {
		return {
			type: 'ignore',
			reason: 'stale-channel-update',
			expectedGuildId,
			incomingGuildId: guildId,
			expectedChannelId,
			incomingChannelId,
			attemptId,
		};
	}
	if (!isLatestVoiceConnectionAttempt(snapshot, attemptId)) {
		return {
			type: 'ignore',
			reason: 'stale-attempt',
			expectedGuildId,
			incomingGuildId: guildId,
			expectedChannelId,
			incomingChannelId,
			attemptId,
		};
	}
	const incomingRoom = raw.room ?? null;
	const isRoomChange = !!incomingRoom && !!context.voiceServerRoom && incomingRoom !== context.voiceServerRoom;
	const isRegionChange =
		context.connected &&
		!!context.room &&
		!isChannelMove &&
		!!endpoint &&
		!!token &&
		!!context.voiceServerEndpoint &&
		(endpoint !== context.voiceServerEndpoint || isRoomChange) &&
		!raw.e2ee_key;
	return {
		type: 'accept',
		attemptId,
		guildId,
		resolvedChannelId: incomingChannelId ?? expectedChannelId,
		incomingChannelId,
		endpoint,
		token,
		connectionId,
		isChannelMove,
		isRegionChange,
		currentRoom: context.room,
		currentEndpoint: context.voiceServerEndpoint,
	};
}

export type VoiceConnectionSettledServerUpdateDecision = Exclude<
	VoiceConnectionServerUpdateDecision,
	{type: 'recover'}
>;

export function settleVoiceConnectionServerUpdateDecision(
	snapshot: VoiceConnectionSnapshot,
	raw: VoiceConnectionServerUpdatePayload,
	rejoin: VoiceConnectionRejoinTarget | null,
	recover: (guildId: string | null, channelId: string) => VoiceConnectionSnapshot,
): VoiceConnectionSettledServerUpdateDecision {
	const decision = selectVoiceConnectionServerUpdateDecision(snapshot, raw, undefined, rejoin);
	if (decision.type !== 'recover') return decision;
	const recovered = selectVoiceConnectionServerUpdateDecision(recover(decision.guildId, decision.channelId), raw);
	if (recovered.type === 'recover') {
		throw new Error('settleVoiceConnectionServerUpdateDecision: a recovered expectation is decided without a rejoin');
	}
	return recovered;
}
