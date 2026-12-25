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
import {
	VOICE_CALL_PING_HISTORY_LENGTH,
	type VoiceCallDiagnostics,
	type VoiceCallQoe,
} from '@app/features/voice/utils/VoiceCallDiagnosticsModel';
import {voiceRegionDisplayName} from '@app/features/voice/utils/VoiceRegionDisplay';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {clsx} from 'clsx';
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

const COPIED_FEEDBACK_MS = 2000;
const CHART_WIDTH = 296;
const CHART_HEIGHT = 104;
const CHART_PADDING = {top: 8, right: 4, bottom: 8, left: 44};
const CHART_GRAPH_WIDTH = CHART_WIDTH - CHART_PADDING.left - CHART_PADDING.right;
const CHART_GRAPH_HEIGHT = CHART_HEIGHT - CHART_PADDING.top - CHART_PADDING.bottom;
const CHART_GRID_LINES = 4;
const CHART_MIN_SCALE_MS = 100;
const CHART_SCALE_STEP_MS = 50;

function voiceLatencyChartScaleMs(historyMs: ReadonlyArray<number>): number {
	const peak = historyMs.reduce((max, value) => (Number.isFinite(value) && value > max ? value : max), 0);
	return Math.max(CHART_MIN_SCALE_MS, Math.ceil((peak + 10) / CHART_SCALE_STEP_MS) * CHART_SCALE_STEP_MS);
}

function voiceLatencyChartPoints(historyMs: ReadonlyArray<number>): Array<{x: number; y: number}> {
	const scale = voiceLatencyChartScaleMs(historyMs);
	const samples = historyMs.slice(-VOICE_CALL_PING_HISTORY_LENGTH);
	const firstSlot = VOICE_CALL_PING_HISTORY_LENGTH - samples.length;
	return samples.map((value, index) => ({
		x: CHART_PADDING.left + ((firstSlot + index) / (VOICE_CALL_PING_HISTORY_LENGTH - 1)) * CHART_GRAPH_WIDTH,
		y: CHART_PADDING.top + CHART_GRAPH_HEIGHT - (Math.min(Math.max(value, 0), scale) / scale) * CHART_GRAPH_HEIGHT,
	}));
}

function LatencyChart({historyMs, i18n}: {historyMs: ReadonlyArray<number>; i18n: I18n}) {
	const scale = voiceLatencyChartScaleMs(historyMs);
	const points = voiceLatencyChartPoints(historyMs);
	const last = points.at(-1);
	return (
		<svg
			viewBox={`0 0 ${CHART_WIDTH} ${CHART_HEIGHT}`}
			className={styles.chart}
			role="img"
			aria-label={i18n._(LATENCY_GRAPH_DESCRIPTOR)}
			data-flx="voice.voice-connection-tab.chart"
		>
			{Array.from({length: CHART_GRID_LINES + 1}, (_, index) => {
				const value = (scale / CHART_GRID_LINES) * index;
				const y = CHART_PADDING.top + CHART_GRAPH_HEIGHT - (value / scale) * CHART_GRAPH_HEIGHT;
				return (
					<g key={index} data-flx="voice.voice-connection-tab.chart-grid-row">
						<line
							x1={CHART_PADDING.left}
							y1={y}
							x2={CHART_WIDTH - CHART_PADDING.right}
							y2={y}
							className={styles.chartGridLine}
							data-flx="voice.voice-connection-tab.chart-grid-line"
						/>
						<text
							x={CHART_PADDING.left - 6}
							y={y}
							className={styles.chartGridText}
							data-flx="voice.voice-connection-tab.chart-grid-text"
						>
							{formatMilliseconds(value, i18n.locale)}
						</text>
					</g>
				);
			})}
			{points.length > 1 && (
				<polyline
					points={points.map((point) => `${point.x},${point.y}`).join(' ')}
					className={styles.chartLine}
					data-flx="voice.voice-connection-tab.chart-line"
				/>
			)}
			{last !== undefined && (
				<circle
					cx={last.x}
					cy={last.y}
					r="2.5"
					className={styles.chartPoint}
					data-flx="voice.voice-connection-tab.chart-point"
				/>
			)}
		</svg>
	);
}

function StatCell({label, value, kind}: {label: string; value: string | null; kind: string}) {
	const valueRef = useRef<HTMLElement | null>(null);
	const valueOverflowing = useTextOverflow(valueRef, {content: value ?? ''});
	return (
		<div className={styles.stat} data-flx={`voice.voice-connection-tab.stat.${kind}`}>
			<dt className={styles.statLabel} data-flx="voice.voice-connection-tab.stat-label">
				{label}
			</dt>
			{value === null ? (
				<dd
					className={clsx(styles.statValue, styles.statUnknown)}
					aria-busy="true"
					data-flx="voice.voice-connection-tab.stat-value.unknown"
				>
					<span aria-hidden="true" data-flx="voice.voice-connection-tab.stat-value-glyph">
						…
					</span>
				</dd>
			) : (
				<Tooltip text={valueOverflowing ? value : ''} data-flx="voice.voice-connection-tab.stat-value-tooltip">
					<dd ref={valueRef} className={styles.statValue} data-flx="voice.voice-connection-tab.stat-value">
						{value}
					</dd>
				</Tooltip>
			)}
		</div>
	);
}

function wholeNumber(value: number, locale: string): string {
	return getCachedNumberFormat(locale, {maximumFractionDigits: 0}).format(value);
}

function QoeStats({qoe, i18n}: {qoe: VoiceCallQoe; i18n: I18n}) {
	const locale = i18n.locale;
	const video = qoe.videoReceive;
	return (
		<dl className={styles.stats} data-flx="voice.voice-connection-tab.qoe-stats">
			<StatCell
				label={i18n._(AUDIO_DELAY_DESCRIPTOR)}
				value={qoe.mouthToEarMs === null ? null : formatMilliseconds(qoe.mouthToEarMs, locale)}
				kind="audio-delay"
				data-flx="voice.voice-connection-tab.stat-cell.audio-delay"
			/>
			<StatCell
				label={i18n._(AUDIO_DROPOUTS_DESCRIPTOR)}
				value={
					qoe.audio.concealmentPercent === null ? null : formatPacketLossPercent(qoe.audio.concealmentPercent, locale)
				}
				kind="audio-dropouts"
				data-flx="voice.voice-connection-tab.stat-cell.audio-dropouts"
			/>
			{video.streams > 0 && (
				<StatCell
					label={i18n._(VIDEO_FREEZES_DESCRIPTOR)}
					value={wholeNumber(video.freezeCount, locale)}
					kind="video-freezes"
					data-flx="voice.voice-connection-tab.stat-cell.video-freezes"
				/>
			)}
			{video.streams > 0 && (
				<StatCell
					label={i18n._(VIDEO_FRAME_RATE_DESCRIPTOR)}
					value={video.harmonicFps === null ? null : wholeNumber(video.harmonicFps, locale)}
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
	return (
		<>
			<LatencyChart historyMs={call.ping.historyMs} i18n={i18n} data-flx="voice.voice-connection-tab.latency-chart" />
			<dl className={styles.stats} data-flx="voice.voice-connection-tab.stats">
				<StatCell
					label={i18n._(PING_DESCRIPTOR)}
					value={call.ping.currentMs === null ? null : formatMilliseconds(call.ping.currentMs, locale)}
					kind="ping"
					data-flx="voice.voice-connection-tab.stat-cell.ping"
				/>
				<StatCell
					label={i18n._(AVERAGE_PING_DESCRIPTOR)}
					value={call.ping.averageMs === null ? null : formatMilliseconds(call.ping.averageMs, locale)}
					kind="average-ping"
					data-flx="voice.voice-connection-tab.stat-cell.average-ping"
				/>
				<StatCell
					label={i18n._(PACKET_LOSS_DESCRIPTOR)}
					value={
						call.audio.packetLossPercent === null ? null : formatPacketLossPercent(call.audio.packetLossPercent, locale)
					}
					kind="packet-loss"
					data-flx="voice.voice-connection-tab.stat-cell.packet-loss"
				/>
				<StatCell
					label={i18n._(REGION_DESCRIPTOR)}
					value={regionCellText(call.region)}
					kind="region"
					data-flx="voice.voice-connection-tab.stat-cell.region"
				/>
			</dl>
			{call.qoe !== null && <QoeStats qoe={call.qoe} i18n={i18n} data-flx="voice.voice-connection-tab.qoe" />}
			<CopyDiagnosticsButton
				i18n={i18n}
				onCopy={onCopyDiagnostics}
				data-flx="voice.voice-connection-tab.copy-diagnostics-button"
			/>
		</>
	);
}
