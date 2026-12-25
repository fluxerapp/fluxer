// SPDX-License-Identifier: AGPL-3.0-or-later

import {FluxerVoiceClientOsSchema} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';
import {createNamedStringLiteralUnion, createStringType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const VERSION_PATTERN = /^[\x21-\x7e]{1,64}$/u;

const NATIVE_SESSION_UNAVAILABLE: ReadonlySet<string> = new Set([
	'host_refused',
	'host_timeout',
	'host_failed',
	'capabilities_invalid',
	'dave_unavailable',
	'engine_stopped',
]);

const NATIVE_STOP_UNAVAILABLE: ReadonlySet<string> = new Set(['host_failed', 'engine_stopped']);

const FluxerVoiceReportEngine = createNamedStringLiteralUnion(
	[
		['native', 'native', 'The desktop native voice engine'],
		['web', 'web', 'The in-page web voice engine'],
	],
	'The voice engine that ran the session',
);

const FluxerVoiceReportNativeUnavailable = createNamedStringLiteralUnion(
	[
		['old_shell', 'old_shell', 'The desktop app is too old for the native engine'],
		['probe_failed', 'probe_failed', 'The desktop app could not load the native engine'],
		['not_granted', 'not_granted', 'The join grant did not put this session in the native cohort'],
		['host_refused', 'host_refused', 'The desktop app refused to start the native voice host'],
		['host_timeout', 'host_timeout', 'The native voice host did not become ready in time'],
		['host_failed', 'host_failed', 'The native voice host failed to start'],
		['capabilities_invalid', 'capabilities_invalid', 'The native voice host reported invalid capabilities'],
		['dave_unavailable', 'dave_unavailable', 'The native voice host has no end-to-end encryption'],
		['engine_stopped', 'engine_stopped', 'A native voice host stopped after it was ready'],
	],
	'Why the native engine was not used, or stopped during the session',
);

const FluxerVoiceReportNativeStop = createNamedStringLiteralUnion(
	[
		['port_closed', 'port_closed', 'The port to the voice host closed'],
		['host_exited', 'host_exited', 'The voice host process exited'],
		['host_failed', 'host_failed', 'The voice host reported a failure'],
		['message_error', 'message_error', 'A message from the voice host could not be read'],
		['connect_rejected', 'connect_rejected', 'The voice host rejected the media connection'],
		['host_unavailable', 'host_unavailable', 'No voice host could be opened for the media connection'],
		['event_overflow', 'event_overflow', 'The voice host sent more events than the page could take'],
		['command_overflow', 'command_overflow', 'The page queued more commands than the voice host could take'],
	],
	'How the native voice host stopped',
);

const FluxerVoiceReportHostExit = createNamedStringLiteralUnion(
	[
		['clean', 'clean', 'The voice host exited cleanly'],
		['uncaught', 'uncaught', 'The voice host exited on an uncaught error'],
		['load_failed', 'load_failed', 'The voice host could not load the native engine'],
		['abnormal', 'abnormal', 'The voice host exited with any other code, such as a crash'],
	],
	'Class of the voice host exit code',
);

const FluxerVoiceReportOutcome = createNamedStringLiteralUnion(
	[
		['ended', 'ended', 'The session ended without a failure'],
		['media_unreachable', 'media_unreachable', 'The media server could not be reached'],
		['csp_blocked', 'csp_blocked', 'The page security policy blocked the media connection'],
		['dave_control', 'dave_control', 'End-to-end encryption could not be set up'],
		['removed', 'removed', 'The session was removed by the server'],
		['over_limit', 'over_limit', 'The server removed the session for sending above its limits'],
		['token_rejected', 'token_rejected', 'The media server rejected the join token'],
		['server_shutdown', 'server_shutdown', 'The media server shut down'],
		['chunk_load_failed', 'chunk_load_failed', 'The voice client code could not be loaded'],
		['transport_lost', 'transport_lost', 'The connection to the media server was lost'],
		['channel_full', 'channel_full', 'The channel was full'],
		['engine_unavailable', 'engine_unavailable', 'The voice engine was unavailable'],
		['voice_engine_stopped', 'voice_engine_stopped', 'The native voice engine stopped during the session'],
		['session_expired', 'session_expired', 'The gateway session ended and the call grace ran out'],
		['media_stalled', 'media_stalled', 'Call audio stopped arriving and the call was rejoined'],
	],
	'How the session ended',
);

const VersionType = z.string().regex(VERSION_PATTERN);

const QoeFigure = (low: number, high: number, description: string) =>
	z.number().min(low).max(high).nullable().describe(description);

export const VoiceFluxerVoiceOutcomeReportQoe = z
	.object({
		mouth_to_ear_p50_ms: QoeFigure(0, 60_000, 'Median estimated mouth-to-ear delay of remote audio, in milliseconds'),
		mouth_to_ear_p95_ms: QoeFigure(
			0,
			60_000,
			'95th percentile estimated mouth-to-ear delay of remote audio, in milliseconds',
		),
		concealment_ratio: QoeFigure(0, 1, 'Concealed over played remote audio samples, silence excluded'),
		interruptions_per_minute: QoeFigure(0, 100_000, 'Remote audio gaps of 150 ms or more per minute of played audio'),
		freezes_per_minute: QoeFigure(0, 100_000, 'Remote video freezes per minute of rendered video'),
		harmonic_fps: QoeFigure(0, 1_000, 'Harmonic frame rate of all rendered remote video'),
		av_offset_p50_ms: QoeFigure(
			-500,
			500,
			'Median audio and video offset of remote video, in milliseconds, positive when audio leads',
		),
		av_out_of_sync_ratio: QoeFigure(0, 1, 'Share of audio and video offset readings people would notice'),
	})
	.describe('How smooth the call was, with no content, identifiers or per-user levels');

export const VoiceFluxerVoiceOutcomeReportRequest = z
	.object({
		connection_id: createStringType(1, 128).describe(
			'The voice connection the report is about, as its join grant named it. It is checked once against the grants of the caller and is not kept with the counts',
		),
		engine: FluxerVoiceReportEngine,
		native_unavailable: FluxerVoiceReportNativeUnavailable.nullable().describe(
			'For the web engine, why the native engine was not used. For the native engine, what stopped it during the session. Null when nothing did',
		),
		native_stop: FluxerVoiceReportNativeStop.nullable().describe(
			'How the native voice host stopped, null when no ready host stopped',
		),
		host_exit: FluxerVoiceReportHostExit.nullable().describe(
			'Class of the voice host exit code, null unless the voice host exited',
		),
		outcome: FluxerVoiceReportOutcome,
		os: FluxerVoiceClientOsSchema.describe('Operating system of the client'),
		app_version: VersionType.describe('Build version of the app'),
		desktop_version: VersionType.nullable().describe('Version of the desktop app, null outside the desktop app'),
		qoe: VoiceFluxerVoiceOutcomeReportQoe.nullable()
			.optional()
			.describe('Per-call smoothness summary, null when no media was measured'),
	})
	.refine(
		(report) =>
			report.engine === 'web' ||
			report.native_unavailable === null ||
			NATIVE_SESSION_UNAVAILABLE.has(report.native_unavailable),
		{message: 'A native session cannot name a reason that prevents native selection', path: ['native_unavailable']},
	)
	.refine(
		(report) =>
			report.native_stop === null ||
			(report.native_unavailable !== null && NATIVE_STOP_UNAVAILABLE.has(report.native_unavailable)),
		{message: 'A native stop needs host_failed or engine_stopped', path: ['native_stop']},
	)
	.refine((report) => report.host_exit === null || report.native_stop === 'host_exited', {
		message: 'A host exit class needs a host_exited stop',
		path: ['host_exit'],
	});

export type VoiceFluxerVoiceOutcomeReportRequest = z.infer<typeof VoiceFluxerVoiceOutcomeReportRequest>;
