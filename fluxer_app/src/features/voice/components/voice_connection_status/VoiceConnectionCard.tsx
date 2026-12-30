// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	formatMilliseconds,
	formatPacketLossPercent,
	LATENCY_GRAPH_DESCRIPTOR,
	useCrossfadeLayers,
} from '@app/features/voice/components/voice_connection_status/shared';
import type {
	VoiceConnectionPanelFailure,
	VoiceConnectionQuality,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {VOICE_CONNECTION_FAILURE_ADVICE} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import styles from '@app/features/voice/components/voice_connection_status/VoiceDetailsPopout.module.css';
import {
	VOICE_CALL_PING_HISTORY_LENGTH,
	type VoiceCallDiagnostics,
} from '@app/features/voice/utils/VoiceCallDiagnosticsModel';
import {voiceRegionDisplayName} from '@app/features/voice/utils/VoiceRegionDisplay';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {WarningCircleIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';

const CONNECTION_DESCRIPTOR = msg({
	message: 'Connection',
	comment:
		'Section heading in the voice connection details popout. Shows ping, packet loss and jitter for the current call.',
});
const PING_DESCRIPTOR = msg({
	message: 'Ping',
	comment: 'Label in the voice connection details popout. The value below it is the latest round trip time.',
});
const AVERAGE_DESCRIPTOR = msg({
	message: 'Average',
	comment:
		'Label in the voice connection details popout. The value below it is the average round trip time of the call. Keep it short.',
});
const PACKET_LOSS_DESCRIPTOR = msg({
	message: 'Packet loss',
	comment: 'Label in the voice connection details popout. The value below it is the share of incoming audio lost.',
});
const JITTER_DESCRIPTOR = msg({
	message: 'Jitter',
	comment:
		'Label in the voice connection details popout. The value below it is how much the arrival time of incoming audio varies.',
});

const JITTER_WARN_MS = 30;
const SPARK_WIDTH = 160;
const SPARK_HEIGHT = 40;
const SPARK_INSET = 3;
const SPARK_MIN_SCALE_MS = 100;
const SPARK_SCALE_STEP_MS = 50;

function sparkPoints(historyMs: ReadonlyArray<number>): Array<{x: number; y: number}> {
	const samples = historyMs.slice(-VOICE_CALL_PING_HISTORY_LENGTH);
	const peak = samples.reduce((max, value) => (Number.isFinite(value) && value > max ? value : max), 0);
	const scale = Math.max(SPARK_MIN_SCALE_MS, Math.ceil((peak + 10) / SPARK_SCALE_STEP_MS) * SPARK_SCALE_STEP_MS);
	const firstSlot = VOICE_CALL_PING_HISTORY_LENGTH - samples.length;
	const usable = SPARK_HEIGHT - SPARK_INSET * 2;
	return samples.map((value, index) => ({
		x: ((firstSlot + index) / (VOICE_CALL_PING_HISTORY_LENGTH - 1)) * SPARK_WIDTH,
		y: SPARK_INSET + usable * (1 - Math.min(Math.max(value, 0), scale) / scale),
	}));
}

function Sparkline({historyMs, i18n}: {historyMs: ReadonlyArray<number>; i18n: I18n}) {
	const points = sparkPoints(historyMs);
	const first = points[0];
	const last = points.at(-1);
	const line = points.map((point) => `${point.x},${point.y}`).join(' ');
	return (
		<svg
			viewBox={`0 0 ${SPARK_WIDTH} ${SPARK_HEIGHT}`}
			preserveAspectRatio="none"
			className={styles.spark}
			role="img"
			aria-label={i18n._(LATENCY_GRAPH_DESCRIPTOR)}
			data-flx="voice.voice-connection-card.sparkline"
		>
			<line
				x1={0}
				y1={SPARK_HEIGHT - 0.5}
				x2={SPARK_WIDTH}
				y2={SPARK_HEIGHT - 0.5}
				className={styles.sparkBase}
				data-flx="voice.voice-connection-card.spark-base"
			/>
			{first !== undefined && last !== undefined && points.length > 1 && (
				<>
					<polygon
						points={`${first.x},${SPARK_HEIGHT} ${line} ${last.x},${SPARK_HEIGHT}`}
						className={styles.sparkArea}
						data-flx="voice.voice-connection-card.spark-area"
					/>
					<polyline points={line} className={styles.sparkLine} data-flx="voice.voice-connection-card.spark-line" />
				</>
			)}
		</svg>
	);
}

function FadeText({fadeKey, text}: {fadeKey: string; text: string}) {
	const layers = useCrossfadeLayers(fadeKey, text);
	return layers.map((layer) => (
		<span
			key={layer.key}
			className={styles.fadeLayer}
			data-active={layer.active || undefined}
			aria-hidden={!layer.active || undefined}
			data-flx="voice.voice-connection-card.fade-layer"
		>
			{layer.value}
		</span>
	));
}

function Stat({
	label,
	value,
	warn = false,
	kind,
	fadeKey,
}: {
	label: string;
	value: string | null;
	warn?: boolean;
	kind: string;
	fadeKey?: string;
}) {
	return (
		<div className={styles.stat} data-flx={`voice.voice-connection-card.stat.${kind}`}>
			<dt className={styles.statLabel} data-flx="voice.voice-connection-card.stat-label">
				{label}
			</dt>
			<dd
				className={clsx(styles.statValue, value === null && styles.statUnknown)}
				data-warn={warn || undefined}
				aria-busy={value === null || undefined}
				data-flx="voice.voice-connection-card.stat-value"
			>
				{fadeKey === undefined ? (
					(value ?? '\u2026')
				) : (
					<FadeText fadeKey={fadeKey} text={value ?? '\u2026'} data-flx="voice.voice-connection-card.stat-fade" />
				)}
			</dd>
		</div>
	);
}

function reading(value: number | null): number | null {
	return value !== null && Number.isFinite(value) && value > 0 ? value : null;
}

function regionText(region: VoiceCallDiagnostics['region']): string | null {
	if (region.active === null) return null;
	return region.activeName ?? voiceRegionDisplayName(region.active, []);
}

interface ConnectionReadings {
	readonly pingMs: number | null;
	readonly averageMs: number | null;
	readonly lossPercent: number | null;
	readonly jitterMs: number | null;
	readonly historyMs: ReadonlyArray<number>;
	readonly lossWarn: boolean;
}

const NO_READINGS: ConnectionReadings = {
	pingMs: null,
	averageMs: null,
	lossPercent: null,
	jitterMs: null,
	historyMs: [],
	lossWarn: false,
};

interface VoiceConnectionCardProps {
	readonly call: VoiceCallDiagnostics;
	readonly live: boolean;
	readonly directLabel: string | null;
	readonly quality: VoiceConnectionQuality | null;
	readonly failure: VoiceConnectionPanelFailure | null;
	readonly i18n: I18n;
	readonly failureAction: React.ReactNode;
}

export function VoiceConnectionCard({
	call,
	live,
	directLabel,
	quality,
	failure,
	i18n,
	failureAction,
}: VoiceConnectionCardProps) {
	const locale = i18n.locale;
	const failed = failure !== null;
	const current: ConnectionReadings = {
		pingMs: live ? reading(quality?.pingMs ?? call.ping.currentMs) : null,
		averageMs: live ? reading(call.ping.averageMs) : null,
		lossPercent: live ? (quality?.lossPercent ?? call.audio.packetLossPercent) : null,
		jitterMs: live ? call.audio.jitterMs : null,
		historyMs: live ? call.ping.historyMs : [],
		lossWarn: quality !== null && quality.level <= 2 && quality.cause === 'loss',
	};
	const readingLayers = useCrossfadeLayers(failed ? 'failed' : 'live', current);
	const {
		pingMs,
		averageMs,
		lossPercent: loss,
		jitterMs: jitter,
		historyMs,
		lossWarn,
	} = readingLayers.find((layer) => layer.key === 'live')?.value ?? NO_READINGS;
	const meta = directLabel ?? regionText(call.region);
	const levelKey = `${pingMs === null ? 'none' : 'live'}.${quality?.level ?? ''}`;
	return (
		<section className={clsx(styles.card, styles.connectionCard)} data-flx="voice.voice-connection-card.card">
			<div className={styles.cardHead} data-flx="voice.voice-connection-card.head">
				<h3 className={styles.cardTitle} data-flx="voice.voice-connection-card.title">
					{i18n._(CONNECTION_DESCRIPTOR)}
				</h3>
				{meta !== null && (
					<bdi className={styles.cardMeta} data-flx="voice.voice-connection-card.region">
						{meta}
					</bdi>
				)}
			</div>
			<div className={styles.connectionBody} data-flx="voice.voice-connection-card.body">
				<div
					className={styles.connectionLayer}
					data-active={!failed || undefined}
					inert={failed}
					data-flx="voice.voice-connection-card.live-layer"
				>
					<div className={styles.pingRow} data-flx="voice.voice-connection-card.ping-row">
						<div className={styles.pingValue} data-flx="voice.voice-connection-card.ping-value">
							<span
								className={clsx(styles.pingNumber, pingMs === null && styles.statUnknown)}
								data-flx="voice.voice-connection-card.ping-number"
							>
								<FadeText
									fadeKey={levelKey}
									text={pingMs === null ? '\u2026' : formatMilliseconds(pingMs, locale)}
									data-flx="voice.voice-connection-card.ping-fade"
								/>
							</span>
							<span className={styles.pingLabel} data-flx="voice.voice-connection-card.ping-label">
								{i18n._(PING_DESCRIPTOR)}
							</span>
						</div>
						<Sparkline historyMs={historyMs} i18n={i18n} data-flx="voice.voice-connection-card.ping-spark" />
					</div>
					<dl className={styles.stats} data-flx="voice.voice-connection-card.stats">
						<Stat
							label={i18n._(AVERAGE_DESCRIPTOR)}
							value={averageMs === null ? null : formatMilliseconds(averageMs, locale)}
							kind="average"
							data-flx="voice.voice-connection-card.stat-average"
						/>
						<Stat
							label={i18n._(PACKET_LOSS_DESCRIPTOR)}
							value={loss === null ? null : formatPacketLossPercent(loss, locale)}
							warn={lossWarn}
							kind="loss"
							fadeKey={levelKey}
							data-flx="voice.voice-connection-card.stat-loss"
						/>
						<Stat
							label={i18n._(JITTER_DESCRIPTOR)}
							value={jitter === null ? null : formatMilliseconds(jitter, locale)}
							warn={jitter !== null && jitter >= JITTER_WARN_MS}
							kind="jitter"
							data-flx="voice.voice-connection-card.stat-jitter"
						/>
					</dl>
				</div>
				<div
					className={clsx(styles.connectionLayer, styles.failureCallout)}
					data-active={failed || undefined}
					inert={!failed}
					data-flx="voice.voice-connection-card.failure-layer"
				>
					<div className={styles.failureMessage} data-flx="voice.voice-connection-card.failure-message">
						<WarningCircleIcon
							weight="fill"
							className={styles.failureIcon}
							data-flx="voice.voice-connection-card.failure-icon"
						/>
						<p className={styles.failureText} data-flx="voice.voice-connection-card.failure-text">
							<FadeText
								fadeKey={failure ?? ''}
								text={failure === null ? '' : i18n._(VOICE_CONNECTION_FAILURE_ADVICE[failure])}
								data-flx="voice.voice-connection-card.failure-fade"
							/>
						</p>
					</div>
					{failureAction}
				</div>
			</div>
		</section>
	);
}
