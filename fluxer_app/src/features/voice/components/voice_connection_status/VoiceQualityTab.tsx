// SPDX-License-Identifier: AGPL-3.0-or-later

import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import {getPremiumProductName} from '@app/features/premium/utils/PremiumUtils';
import {useTextOverflow} from '@app/features/ui/hooks/useTextOverflow';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import styles from '@app/features/voice/components/voice_connection_status/VoiceDetailsPopout.module.css';
import type {
	FluxerVoiceQualityLimits,
	FluxerVoiceSentVideo,
	FluxerVoiceSourceQuality,
	VoiceQosReason,
	VoiceQosTier,
} from '@fluxer/voice_client/livekit';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useRef} from 'react';

const WIDE_ASPECT_WIDTH = 16;
const WIDE_ASPECT_HEIGHT = 9;
const MEGABIT = 1_000_000;
const KILOBIT = 1_000;

export const QUALITY_TAB_DESCRIPTOR = msg({
	message: 'Quality',
	comment:
		'Tab in the voice connection details popout. Shows the video and audio quality the voice service allows and what this device sends.',
});
const ALLOWED_DESCRIPTOR = msg({
	message: 'Allowed',
	comment:
		'Column heading in the Quality tab of the voice connection details popout. The most the voice service allows.',
});
const SENDING_DESCRIPTOR = msg({
	message: 'Sending',
	comment:
		'Column heading in the Quality tab of the voice connection details popout. What this device sends right now.',
});
const SCREEN_SHARE_DESCRIPTOR = msg({
	message: 'Screen share',
	comment: 'Row label in the Quality tab of the voice connection details popout.',
});
const CAMERA_DESCRIPTOR = msg({
	message: 'Camera',
	comment: 'Row label in the Quality tab of the voice connection details popout.',
});
const REASON_DESCRIPTOR = msg({
	message: 'Limited by',
	comment:
		'Label in the Quality tab of the voice connection details popout. The value below it shows what set the current quality limit.',
});
const PLAN_DESCRIPTOR = msg({
	message: 'Quality level',
	comment:
		'Label in the Quality tab of the voice connection details popout. The value below it is the quality level this call has, such as Standard or the name of the paid plan.',
});
const MICROPHONE_DESCRIPTOR = msg({
	message: 'Microphone',
	comment:
		'Label in the Quality tab of the voice connection details popout. The value below it is the most audio bitrate the voice service allows for the microphone.',
});
const OFF_DESCRIPTOR = msg({
	message: 'Off',
	comment: 'Value in the Quality tab of the voice connection details popout when a video source may not be sent.',
});
const NOT_SENDING_DESCRIPTOR = msg({
	message: 'Not sending',
	comment:
		'Value in the Quality tab of the voice connection details popout when this device sends no video for a source.',
});
const NO_LIMIT_DESCRIPTOR = msg({
	message: 'Nothing',
	comment:
		'Value of the Limited by row in the Quality tab of the voice connection details popout when no quality limit applies.',
});
const NOT_REPORTED_DESCRIPTOR = msg({
	message: 'Not reported',
	comment:
		'Value in the Quality tab of the voice connection details popout when the voice server does not report this detail.',
});
const FRAME_RATE_DESCRIPTOR = msg({
	message: '{frameRate} FPS',
	comment:
		'Frame rate in the Quality tab of the voice connection details popout. FPS is a technical token and frameRate is a whole number.',
});
const RESOLUTION_DESCRIPTOR = msg({
	message: '{width} × {height}',
	comment: 'Video size in pixels in the Quality tab of the voice connection details popout, such as 1920 × 1080.',
});

const REASON_DESCRIPTORS: Record<VoiceQosReason, MessageDescriptor> = {
	entitlement: msg({
		message: 'Your plan',
		comment: 'Value of the Limited by row in the voice connection details popout.',
	}),
	channel: msg({
		message: 'Channel settings',
		comment: 'Value of the Limited by row in the voice connection details popout.',
	}),
	community: msg({
		message: 'Community settings',
		comment: 'Value of the Limited by row in the voice connection details popout.',
	}),
	staff: msg({
		message: 'Fluxer staff',
		comment: 'Value of the Limited by row in the voice connection details popout.',
	}),
	node_busy: msg({
		message: 'Busy voice service',
		comment: 'Value of the Limited by row in the voice connection details popout.',
	}),
	network: msg({
		message: 'Your connection',
		comment: 'Value of the Limited by row in the voice connection details popout.',
	}),
	over_limit: msg({
		message: 'Sending over the limit',
		comment: 'Value of the Limited by row in the voice connection details popout.',
	}),
	restored: NO_LIMIT_DESCRIPTOR,
};

const TIER_DESCRIPTORS: Record<Exclude<VoiceQosTier, 'premium'>, MessageDescriptor> = {
	standard: msg({
		message: 'Standard',
		comment:
			'Value of the Quality level row in the voice connection details popout for accounts without the paid plan.',
	}),
	guild_perk: msg({
		message: 'Community perk',
		comment:
			'Value of the Quality level row in the voice connection details popout when the community gives everyone in it better quality.',
	}),
	staff: msg({
		message: 'Set by Fluxer staff',
		comment: 'Value of the Quality level row in the voice connection details popout.',
	}),
};

function formatBitrate(i18n: I18n, bitrateBps: number): string {
	const megabits = bitrateBps >= MEGABIT;
	const value = megabits ? bitrateBps / MEGABIT : bitrateBps / KILOBIT;
	const unit = megabits ? 'megabit-per-second' : 'kilobit-per-second';
	try {
		return getCachedNumberFormat(i18n.locale, {
			style: 'unit',
			unit,
			unitDisplay: 'short',
			maximumFractionDigits: megabits ? 1 : 0,
		}).format(value);
	} catch {
		return `${getCachedNumberFormat(i18n.locale, {maximumFractionDigits: megabits ? 1 : 0}).format(value)} ${megabits ? 'Mbps' : 'kbps'}`;
	}
}

function formatInteger(i18n: I18n, value: number): string {
	return getCachedNumberFormat(i18n.locale, {maximumFractionDigits: 0, useGrouping: false}).format(value);
}

function allowedSize(source: FluxerVoiceSourceQuality): {readonly width: number; readonly height: number} | null {
	if (source.maxLongEdge !== null) {
		const width = source.maxLongEdge;
		const height = Math.round((width * WIDE_ASPECT_HEIGHT) / WIDE_ASPECT_WIDTH);
		return source.maxPixels === null || width * height <= source.maxPixels
			? {width, height}
			: pixelSize(source.maxPixels);
	}
	return source.maxPixels === null ? null : pixelSize(source.maxPixels);
}

function pixelSize(pixels: number): {readonly width: number; readonly height: number} {
	const height = Math.round(Math.sqrt((pixels * WIDE_ASPECT_HEIGHT) / WIDE_ASPECT_WIDTH));
	return {width: Math.round((height * WIDE_ASPECT_WIDTH) / WIDE_ASPECT_HEIGHT), height};
}

export function voiceQualityAllowedLines(i18n: I18n, source: FluxerVoiceSourceQuality | null): [string, string] {
	if (source === null) {
		return [i18n._(NOT_REPORTED_DESCRIPTOR), ''];
	}
	if (!source.active) {
		return [i18n._(OFF_DESCRIPTOR), ''];
	}
	const size = allowedSize(source);
	return [
		size === null
			? i18n._(NOT_REPORTED_DESCRIPTOR)
			: i18n._(RESOLUTION_DESCRIPTOR, {
					width: formatInteger(i18n, size.width),
					height: formatInteger(i18n, size.height),
				}),
		`${i18n._(FRAME_RATE_DESCRIPTOR, {frameRate: formatInteger(i18n, source.maxFramerate)})}, ${formatBitrate(i18n, source.maxBitrateBps)}`,
	];
}

export function voiceQualitySentLines(i18n: I18n, sent: FluxerVoiceSentVideo | null): [string, string] {
	if (sent === null) {
		return [i18n._(NOT_SENDING_DESCRIPTOR), ''];
	}
	return [
		i18n._(RESOLUTION_DESCRIPTOR, {width: formatInteger(i18n, sent.width), height: formatInteger(i18n, sent.height)}),
		`${i18n._(FRAME_RATE_DESCRIPTOR, {frameRate: formatInteger(i18n, sent.framerate)})}, ${formatBitrate(i18n, sent.bitrateBps)}`,
	];
}

function TwoLines({lines, kind}: {lines: [string, string]; kind: string}) {
	const primaryRef = useRef<HTMLSpanElement | null>(null);
	const secondaryRef = useRef<HTMLSpanElement | null>(null);
	const primaryOverflowing = useTextOverflow(primaryRef, {content: lines[0]});
	const secondaryOverflowing = useTextOverflow(secondaryRef, {content: lines[1]});
	return (
		<Tooltip
			text={primaryOverflowing || secondaryOverflowing ? lines.join(' ').trim() : ''}
			data-flx={`voice.voice-quality-tab.cell-tooltip.${kind}`}
		>
			<td className={styles.qualityCell} data-flx={`voice.voice-quality-tab.cell.${kind}`}>
				<span ref={primaryRef} className={styles.qualityPrimary} data-flx="voice.voice-quality-tab.cell-primary">
					{lines[0]}
				</span>
				<span ref={secondaryRef} className={styles.qualitySecondary} data-flx="voice.voice-quality-tab.cell-secondary">
					{lines[1] === '' ? ' ' : lines[1]}
				</span>
			</td>
		</Tooltip>
	);
}

function SourceRow({
	i18n,
	label,
	source,
	kind,
}: {
	i18n: I18n;
	label: MessageDescriptor;
	source: FluxerVoiceSourceQuality | null;
	kind: string;
}) {
	return (
		<tr data-flx={`voice.voice-quality-tab.row.${kind}`}>
			<th scope="row" className={styles.qualityRowLabel} data-flx="voice.voice-quality-tab.row-label">
				{i18n._(label)}
			</th>
			<TwoLines
				lines={voiceQualityAllowedLines(i18n, source)}
				kind={`${kind}.allowed`}
				data-flx="voice.voice-connection-status.voice-quality-tab.source-row.two-lines"
			/>
			<TwoLines
				lines={voiceQualitySentLines(i18n, source?.sent ?? null)}
				kind={`${kind}.sent`}
				data-flx="voice.voice-connection-status.voice-quality-tab.source-row.two-lines--2"
			/>
		</tr>
	);
}

function DetailCell({label, value, kind}: {label: string; value: string; kind: string}) {
	const valueRef = useRef<HTMLElement | null>(null);
	const valueOverflowing = useTextOverflow(valueRef, {content: value});
	return (
		<div className={styles.stat} data-flx={`voice.voice-quality-tab.detail.${kind}`}>
			<dt className={styles.statLabel} data-flx="voice.voice-quality-tab.detail-label">
				{label}
			</dt>
			<Tooltip text={valueOverflowing ? value : ''} data-flx="voice.voice-quality-tab.detail-value-tooltip">
				<dd ref={valueRef} className={styles.qualityDetailValue} data-flx="voice.voice-quality-tab.detail-value">
					{value}
				</dd>
			</Tooltip>
		</div>
	);
}

export function voiceQualityReasonText(i18n: I18n, limits: FluxerVoiceQualityLimits): string {
	if (!limits.negotiated) return i18n._(NOT_REPORTED_DESCRIPTOR);
	return i18n._(limits.reason === null ? NO_LIMIT_DESCRIPTOR : REASON_DESCRIPTORS[limits.reason]);
}

export function voiceQualityTierText(i18n: I18n, limits: FluxerVoiceQualityLimits): string {
	if (limits.tier === null) return i18n._(NOT_REPORTED_DESCRIPTOR);
	if (limits.tier === 'premium') return getPremiumProductName();
	return i18n._(TIER_DESCRIPTORS[limits.tier]);
}

interface VoiceQualityTabProps {
	limits: FluxerVoiceQualityLimits;
	i18n: I18n;
}

export function VoiceQualityTab({limits, i18n}: VoiceQualityTabProps) {
	return (
		<>
			<table className={styles.qualityTable} data-flx="voice.voice-quality-tab.table">
				<thead data-flx="voice.voice-connection-status.voice-quality-tab.thead">
					<tr data-flx="voice.voice-quality-tab.head">
						<td data-flx="voice.voice-quality-tab.head-blank" />
						<th scope="col" className={styles.qualityColumn} data-flx="voice.voice-quality-tab.head.allowed">
							{i18n._(ALLOWED_DESCRIPTOR)}
						</th>
						<th scope="col" className={styles.qualityColumn} data-flx="voice.voice-quality-tab.head.sending">
							{i18n._(SENDING_DESCRIPTOR)}
						</th>
					</tr>
				</thead>
				<tbody data-flx="voice.voice-connection-status.voice-quality-tab.tbody">
					<SourceRow
						i18n={i18n}
						label={SCREEN_SHARE_DESCRIPTOR}
						source={limits.screen}
						kind="screen"
						data-flx="voice.voice-connection-status.voice-quality-tab.source-row"
					/>
					<SourceRow
						i18n={i18n}
						label={CAMERA_DESCRIPTOR}
						source={limits.camera}
						kind="camera"
						data-flx="voice.voice-connection-status.voice-quality-tab.source-row--2"
					/>
				</tbody>
			</table>
			<dl className={styles.stats} data-flx="voice.voice-quality-tab.details">
				<DetailCell
					label={i18n._(REASON_DESCRIPTOR)}
					value={voiceQualityReasonText(i18n, limits)}
					kind="reason"
					data-flx="voice.voice-connection-status.voice-quality-tab.detail-cell"
				/>
				<DetailCell
					label={i18n._(PLAN_DESCRIPTOR)}
					value={voiceQualityTierText(i18n, limits)}
					kind="tier"
					data-flx="voice.voice-connection-status.voice-quality-tab.detail-cell--2"
				/>
				<DetailCell
					label={i18n._(MICROPHONE_DESCRIPTOR)}
					value={
						limits.micMaxBitrateBps === null
							? i18n._(NOT_REPORTED_DESCRIPTOR)
							: formatBitrate(i18n, limits.micMaxBitrateBps)
					}
					kind="microphone"
					data-flx="voice.voice-connection-status.voice-quality-tab.detail-cell--3"
				/>
			</dl>
		</>
	);
}
