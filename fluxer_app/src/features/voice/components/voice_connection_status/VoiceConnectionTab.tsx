// SPDX-License-Identifier: AGPL-3.0-or-later

import {COPIED_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import {Button} from '@app/features/ui/button/Button';
import {useTextOverflow} from '@app/features/ui/hooks/useTextOverflow';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {
	formatMilliseconds,
	formatPacketLossPercent,
	LATENCY_GRAPH_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/shared';
import styles from '@app/features/voice/components/voice_connection_status/VoiceDetailsPopout.module.css';
import {FRAME_RATE_DESCRIPTOR} from '@app/features/voice/components/voice_connection_status/VoiceQualityTab';
import {
	VOICE_CALL_PING_HISTORY_LENGTH,
	type VoiceCallDiagnostics,
	type VoiceCallQoe,
} from '@app/features/voice/utils/VoiceCallDiagnosticsModel';
import {voiceRegionDisplayName} from '@app/features/voice/utils/VoiceRegionDisplay';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {clsx} from 'clsx';
import type React from 'react';
import {useEffect, useRef, useState} from 'react';

const PING_DESCRIPTOR = msg({
	message: 'Ping',
	comment: 'Label in the voice connection details popout. The value below it is the latest round trip time.',
});
const AVERAGE_PING_DESCRIPTOR = msg({
	message: 'Average ping',
	comment: 'Label in the voice connection details popout. The value below it is the average round trip time.',
});
const PACKET_LOSS_DESCRIPTOR = msg({
	message: 'Packet loss',
	comment: 'Label in the voice connection details popout. The value below it is the share of incoming audio lost.',
});
const REGION_DESCRIPTOR = msg({
	message: 'Region',
	comment: 'Label in the voice connection details popout. The value below it is the voice region the call uses.',
});
const AUDIO_DELAY_DESCRIPTOR = msg({
	message: 'Audio delay',
	comment:
		'Label in the voice connection details popout. The value below it is the estimated time from when someone speaks to when you hear them.',
});
const AUDIO_DROPOUTS_DESCRIPTOR = msg({
	message: 'Audio dropouts',
	comment:
		'Label in the voice connection details popout. The value below it is the share of incoming speech that had to be filled in because audio arrived late or was lost.',
});
const VIDEO_FREEZES_DESCRIPTOR = msg({
	message: 'Video freezes',
	comment:
		'Label in the voice connection details popout. The value below it is how many times incoming video stopped moving during the call.',
});
const VIDEO_FRAME_RATE_DESCRIPTOR = msg({
	message: 'Video frame rate',
	comment:
		'Label in the voice connection details popout. The value below it is the number of incoming video frames shown per second, lowered by stutters.',
});
const COPY_VOICE_DIAGNOSTICS_DESCRIPTOR = msg({
	message: 'Copy voice diagnostics',
	comment:
		'Button in the voice connection details popout. Copies every connection detail as JSON for a bug report or support request.',
});

const NOT_AVAILABLE_DESCRIPTOR = msg({
	message: 'Not available',
	comment:
		'Value in the voice connection details popout when the call is connected but this detail is not known, for example packet loss while nobody else is talking.',
});
const NO_PING_DATA_DESCRIPTOR = msg({
	message: 'No ping data yet',
	comment: 'Shown inside the empty ping graph in the voice connection details popout before the first ping arrives.',
});

const COPIED_FEEDBACK_MS = 2000;
const CHART_SCALES_MS = [100, 150, 200, 300, 400, 500, 600, 800, 1000, 1500, 2000, 3000, 5000];
const CHART_HEADROOM = 1.15;

type StatState = 'pending' | 'unavailable';

function voiceLatencyChartScaleMs(historyMs: ReadonlyArray<number>): number {
	const peak = historyMs.reduce((max, value) => (Number.isFinite(value) && value > max ? value : max), 0);
	const target = peak * CHART_HEADROOM;
	return CHART_SCALES_MS.find((scale) => scale >= target) ?? Math.ceil(target / 1000) * 1000;
}

function voiceLatencyChartPoints(historyMs: ReadonlyArray<number>, scale: number): Array<{x: number; y: number}> {
	const samples = historyMs.slice(-VOICE_CALL_PING_HISTORY_LENGTH);
	const firstSlot = VOICE_CALL_PING_HISTORY_LENGTH - samples.length;
	return samples.map((value, index) => ({
		x: ((firstSlot + index) / (VOICE_CALL_PING_HISTORY_LENGTH - 1)) * 100,
		y: 100 - (Math.min(Math.max(value, 0), scale) / scale) * 100,
	}));
}

function LatencyChart({historyMs, i18n}: {historyMs: ReadonlyArray<number>; i18n: I18n}) {
	const scale = voiceLatencyChartScaleMs(historyMs);
	const points = voiceLatencyChartPoints(historyMs, scale);
	const last = points.at(-1);
	const ticks = [scale, scale / 2, 0];
	return (
		<div
			className={styles.chart}
			role="img"
			aria-label={i18n._(LATENCY_GRAPH_DESCRIPTOR)}
			dir="ltr"
			data-flx="voice.voice-connection-tab.chart"
		>
			<div className={styles.chartAxis} aria-hidden="true" data-flx="voice.voice-connection-tab.chart-axis">
				{ticks.map((value) => (
					<span key={value} className={styles.chartTick} data-flx="voice.voice-connection-tab.chart-tick">
						{formatMilliseconds(value, i18n.locale)}
					</span>
				))}
			</div>
			<div className={styles.chartPlot} data-flx="voice.voice-connection-tab.chart-plot">
				<svg
					viewBox="0 0 100 100"
					preserveAspectRatio="none"
					className={styles.chartSvg}
					aria-hidden="true"
					data-flx="voice.voice-connection-tab.chart-svg"
				>
					{ticks.map((value, index) => (
						<line
							key={value}
							x1={0}
							y1={index * 50}
							x2={100}
							y2={index * 50}
							className={styles.chartGridLine}
							data-flx="voice.voice-connection-tab.chart-grid-line"
						/>
					))}
					{points.length > 1 && (
						<polyline
							points={points.map((point) => `${point.x},${point.y}`).join(' ')}
							className={styles.chartLine}
							data-flx="voice.voice-connection-tab.chart-line"
						/>
					)}
				</svg>
				{last !== undefined && (
					<span
						className={styles.chartPoint}
						style={{left: `${last.x}%`, top: `${last.y}%`}}
						data-flx="voice.voice-connection-tab.chart-point"
					/>
				)}
				{last === undefined && (
					<span className={styles.chartEmpty} data-flx="voice.voice-connection-tab.chart-empty">
						{i18n._(NO_PING_DATA_DESCRIPTOR)}
					</span>
				)}
			</div>
		</div>
	);
}

function StatCell({
	label,
	value,
	kind,
	emptyState,
	i18n,
}: {
	label: string;
	value: string | null;
	kind: string;
	emptyState: StatState;
	i18n: I18n;
}) {
	const valueRef = useRef<HTMLElement | null>(null);
	const valueOverflowing = useTextOverflow(valueRef, {content: value ?? ''});
	let body: React.ReactNode;
	if (value !== null) {
		body = (
			<Tooltip text={valueOverflowing ? value : ''} data-flx="voice.voice-connection-tab.stat-value-tooltip">
				<dd className={styles.statValue} data-flx="voice.voice-connection-tab.stat-value">
					<bdi ref={valueRef} data-flx="voice.voice-connection-tab.stat-value-text">
						{value}
					</bdi>
				</dd>
			</Tooltip>
		);
	} else if (emptyState === 'pending') {
		body = (
			<dd className={styles.statValue} aria-busy="true" data-flx="voice.voice-connection-tab.stat-value.pending">
				<span className={styles.statSkeleton} aria-hidden="true" data-flx="voice.voice-connection-tab.stat-skeleton" />
			</dd>
		);
	} else {
		body = (
			<dd
				className={clsx(styles.statValue, styles.statUnknown)}
				data-flx="voice.voice-connection-tab.stat-value.unavailable"
			>
				{i18n._(NOT_AVAILABLE_DESCRIPTOR)}
			</dd>
		);
	}
	return (
		<div className={styles.stat} data-flx={`voice.voice-connection-tab.stat.${kind}`}>
			<dt className={styles.statLabel} data-flx="voice.voice-connection-tab.stat-label">
				{label}
			</dt>
			{body}
		</div>
	);
}

function wholeNumber(value: number, locale: string): string {
	return getCachedNumberFormat(locale, {maximumFractionDigits: 0}).format(value);
}

function QoeStats({qoe, i18n, emptyState}: {qoe: VoiceCallQoe; i18n: I18n; emptyState: StatState}) {
	const locale = i18n.locale;
	const video = qoe.videoReceive;
	return (
		<dl className={styles.stats} data-flx="voice.voice-connection-tab.qoe-stats">
			<StatCell
				label={i18n._(AUDIO_DELAY_DESCRIPTOR)}
				value={qoe.mouthToEarMs === null ? null : formatMilliseconds(qoe.mouthToEarMs, locale)}
				emptyState={emptyState}
				i18n={i18n}
				kind="audio-delay"
				data-flx="voice.voice-connection-tab.stat-cell.audio-delay"
			/>
			<StatCell
				label={i18n._(AUDIO_DROPOUTS_DESCRIPTOR)}
				value={
					qoe.audio.concealmentPercent === null ? null : formatPacketLossPercent(qoe.audio.concealmentPercent, locale)
				}
				emptyState={emptyState}
				i18n={i18n}
				kind="audio-dropouts"
				data-flx="voice.voice-connection-tab.stat-cell.audio-dropouts"
			/>
			{video.streams > 0 && (
				<StatCell
					label={i18n._(VIDEO_FREEZES_DESCRIPTOR)}
					value={wholeNumber(video.freezeCount, locale)}
					emptyState={emptyState}
					i18n={i18n}
					kind="video-freezes"
					data-flx="voice.voice-connection-tab.stat-cell.video-freezes"
				/>
			)}
			{video.streams > 0 && (
				<StatCell
					label={i18n._(VIDEO_FRAME_RATE_DESCRIPTOR)}
					value={
						video.harmonicFps === null
							? null
							: i18n._(FRAME_RATE_DESCRIPTOR, {frameRate: wholeNumber(video.harmonicFps, locale)})
					}
					emptyState={emptyState}
					i18n={i18n}
					kind="video-frame-rate"
					data-flx="voice.voice-connection-tab.stat-cell.video-frame-rate"
				/>
			)}
		</dl>
	);
}

function regionCellText(region: VoiceCallDiagnostics['region']): string | null {
	if (region.active === null) return null;
	return region.activeName ?? voiceRegionDisplayName(region.active, []);
}

function CopyDiagnosticsButton({i18n, onCopy}: {i18n: I18n; onCopy: () => Promise<void>}) {
	const [copied, setCopied] = useState(false);
	const [copying, setCopying] = useState(false);
	const resetRef = useRef<number | null>(null);
	useEffect(
		() => () => {
			if (resetRef.current !== null) window.clearTimeout(resetRef.current);
		},
		[],
	);
	const handleCopy = () => {
		if (copying) return;
		setCopying(true);
		onCopy().then(
			() => {
				setCopying(false);
				setCopied(true);
				if (resetRef.current !== null) window.clearTimeout(resetRef.current);
				resetRef.current = window.setTimeout(() => setCopied(false), COPIED_FEEDBACK_MS);
			},
			() => setCopying(false),
		);
	};
	return (
		<Button
			variant="secondary"
			compact
			fitContainer
			submitting={copying}
			onClick={handleCopy}
			data-flx="voice.voice-connection-tab.button.copy-voice-diagnostics"
		>
			<span className={styles.stackedLabel} data-flx="voice.voice-connection-tab.copy-label">
				<span
					className={copied ? styles.stackedHidden : undefined}
					aria-hidden={copied}
					data-flx="voice.voice-connection-tab.copy-label.idle"
				>
					{i18n._(COPY_VOICE_DIAGNOSTICS_DESCRIPTOR)}
				</span>
				<span
					className={copied ? undefined : styles.stackedHidden}
					aria-hidden={!copied}
					data-flx="voice.voice-connection-tab.copy-label.copied"
				>
					{i18n._(COPIED_DESCRIPTOR)}
				</span>
			</span>
		</Button>
	);
}

interface VoiceConnectionTabProps {
	call: VoiceCallDiagnostics;
	i18n: I18n;
	onCopyDiagnostics: () => Promise<void>;
}

export function VoiceConnectionTab({call, i18n, onCopyDiagnostics}: VoiceConnectionTabProps) {
	const locale = i18n.locale;
	const emptyState: StatState =
		call.state === 'connecting' || call.state === 'reconnecting' ? 'pending' : 'unavailable';
	return (
		<>
			<LatencyChart historyMs={call.ping.historyMs} i18n={i18n} data-flx="voice.voice-connection-tab.latency-chart" />
			<dl className={styles.stats} data-flx="voice.voice-connection-tab.stats">
				<StatCell
					label={i18n._(PING_DESCRIPTOR)}
					value={call.ping.currentMs === null ? null : formatMilliseconds(call.ping.currentMs, locale)}
					emptyState={emptyState}
					i18n={i18n}
					kind="ping"
					data-flx="voice.voice-connection-tab.stat-cell.ping"
				/>
				<StatCell
					label={i18n._(AVERAGE_PING_DESCRIPTOR)}
					value={call.ping.averageMs === null ? null : formatMilliseconds(call.ping.averageMs, locale)}
					emptyState={emptyState}
					i18n={i18n}
					kind="average-ping"
					data-flx="voice.voice-connection-tab.stat-cell.average-ping"
				/>
				<StatCell
					label={i18n._(PACKET_LOSS_DESCRIPTOR)}
					value={
						call.audio.packetLossPercent === null ? null : formatPacketLossPercent(call.audio.packetLossPercent, locale)
					}
					emptyState={emptyState}
					i18n={i18n}
					kind="packet-loss"
					data-flx="voice.voice-connection-tab.stat-cell.packet-loss"
				/>
				<StatCell
					label={i18n._(REGION_DESCRIPTOR)}
					value={regionCellText(call.region)}
					emptyState={emptyState}
					i18n={i18n}
					kind="region"
					data-flx="voice.voice-connection-tab.stat-cell.region"
				/>
			</dl>
			{call.qoe !== null && (
				<QoeStats qoe={call.qoe} i18n={i18n} emptyState={emptyState} data-flx="voice.voice-connection-tab.qoe" />
			)}
			<CopyDiagnosticsButton
				i18n={i18n}
				onCopy={onCopyDiagnostics}
				data-flx="voice.voice-connection-tab.copy-diagnostics-button"
			/>
		</>
	);
}
