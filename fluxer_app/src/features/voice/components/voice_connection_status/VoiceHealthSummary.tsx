// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	formatPacketLossPercent,
	useCrossfadeLayers,
} from '@app/features/voice/components/voice_connection_status/shared';
import {QualityTile, selectTone} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanel';
import type {
	VoiceConnectionPanelView,
	VoiceConnectionQuality,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionPanelModel';
import {
	VOICE_CONNECTION_CONNECTED_DESCRIPTOR,
	VOICE_CONNECTION_CONNECTING_DESCRIPTOR,
	VOICE_CONNECTION_FAILURE_LINES,
	VOICE_CONNECTION_FAILURE_TITLES,
	VOICE_CONNECTION_MOVING_DESCRIPTOR,
	VOICE_CONNECTION_QUALITY_TITLES,
	VOICE_CONNECTION_RECONNECTING_DESCRIPTOR,
	VOICE_CONNECTION_SECURING_DESCRIPTOR,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import styles from '@app/features/voice/components/voice_connection_status/VoiceDetailsPopout.module.css';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import type React from 'react';

const CONNECTING_DETAIL_DESCRIPTOR = msg({
	message: 'Reaching the voice server.',
	comment: 'Explains the voice connection details popout headline while the call is still connecting.',
});
const SECURING_DETAIL_DESCRIPTOR = msg({
	message: 'Exchanging end-to-end encryption keys with everyone in the call.',
	comment: 'Explains the voice connection details popout headline while the call sets up end-to-end encryption.',
});
const MOVING_DETAIL_DESCRIPTOR = msg({
	message: 'Moving the call to another voice server. You stay in the channel.',
	comment: 'Explains the voice connection details popout headline while the call moves to another voice server.',
});
const RECONNECTING_DETAIL_DESCRIPTOR = msg({
	message: 'The connection dropped for a moment. Fluxer is getting you back in.',
	comment: 'Explains the voice connection details popout headline while the call reconnects after a drop.',
});
const MEASURING_DETAIL_DESCRIPTOR = msg({
	message: 'Audio is connected. Measuring the connection quality.',
	comment:
		'Explains the voice connection details popout headline right after the call connected, before the first round trip time is known.',
});
const SMOOTH_DETAIL_DESCRIPTOR = msg({
	message: 'Audio is flowing smoothly at {ping}.',
	comment:
		'Explains the voice connection details popout headline when the call is healthy. {ping} is a duration such as 42 ms.',
});
const LOSS_DETAIL_DESCRIPTOR = msg({
	message: '{loss} of incoming audio is getting lost, so people may sound choppy.',
	comment:
		'Explains the voice connection details popout headline when much incoming audio is lost. {loss} is a percentage such as 12.0%.',
});
const LATENCY_DETAIL_DESCRIPTOR = msg({
	message: 'Audio takes {ping} to make the round trip, so replies may feel delayed.',
	comment:
		'Explains the voice connection details popout headline when audio arrives late. {ping} is a duration such as 320 ms.',
});

function headline(i18n: I18n, view: VoiceConnectionPanelView, quality: VoiceConnectionQuality | null): string {
	switch (view.status) {
		case 'failed':
			return i18n._(VOICE_CONNECTION_FAILURE_TITLES[view.failure ?? 'transport']);
		case 'connecting':
			return i18n._(VOICE_CONNECTION_CONNECTING_DESCRIPTOR);
		case 'securing':
			return i18n._(VOICE_CONNECTION_SECURING_DESCRIPTOR);
		case 'moving':
			return i18n._(VOICE_CONNECTION_MOVING_DESCRIPTOR);
		case 'reconnecting':
			return i18n._(VOICE_CONNECTION_RECONNECTING_DESCRIPTOR);
		case 'connected':
			return i18n._(
				quality === null ? VOICE_CONNECTION_CONNECTED_DESCRIPTOR : VOICE_CONNECTION_QUALITY_TITLES[quality.level],
			);
	}
}

function detail(
	i18n: I18n,
	view: VoiceConnectionPanelView,
	quality: VoiceConnectionQuality | null,
	formatPing: (ms: number) => string,
): string {
	switch (view.status) {
		case 'failed':
			return i18n._(VOICE_CONNECTION_FAILURE_LINES[view.failure ?? 'transport']);
		case 'connecting':
			return i18n._(CONNECTING_DETAIL_DESCRIPTOR);
		case 'securing':
			return i18n._(SECURING_DETAIL_DESCRIPTOR);
		case 'moving':
			return i18n._(MOVING_DETAIL_DESCRIPTOR);
		case 'reconnecting':
			return i18n._(RECONNECTING_DETAIL_DESCRIPTOR);
		case 'connected':
			if (quality === null || quality.pingMs === null) return i18n._(MEASURING_DETAIL_DESCRIPTOR);
			if (quality.cause === 'loss' && quality.lossPercent !== null) {
				return i18n._(LOSS_DETAIL_DESCRIPTOR, {loss: formatPacketLossPercent(quality.lossPercent, i18n.locale)});
			}
			if (quality.cause === 'latency' && quality.level <= 2) {
				return i18n._(LATENCY_DETAIL_DESCRIPTOR, {ping: formatPing(quality.pingMs)});
			}
			return i18n._(SMOOTH_DETAIL_DESCRIPTOR, {ping: formatPing(quality.pingMs)});
	}
}

interface VoiceHealthSummaryProps {
	readonly view: VoiceConnectionPanelView;
	readonly quality: VoiceConnectionQuality | null;
	readonly formatPing: (ms: number) => string;
	readonly trailing?: React.ReactNode;
}

export function VoiceHealthSummary({view, quality, formatPing, trailing}: VoiceHealthSummaryProps) {
	const {i18n} = useLingui();
	const headlineText = headline(i18n, view, quality);
	const detailKey = `${view.status}.${view.failure ?? ''}.${quality?.level ?? ''}.${quality?.cause ?? ''}`;
	const headlines = useCrossfadeLayers(headlineText, headlineText);
	const details = useCrossfadeLayers(detailKey, detail(i18n, view, quality, formatPing));
	return (
		<div className={styles.health} data-tone={selectTone(view, quality)} data-flx="voice.voice-health-summary.health">
			<QualityTile
				view={view}
				quality={quality}
				className={styles.healthTile}
				data-flx="voice.voice-health-summary.quality-tile"
			/>
			<span className={styles.healthHeadlineSlot} role="status" data-flx="voice.voice-health-summary.headline-slot">
				{headlines.map((layer) => (
					<span
						key={layer.key}
						className={styles.healthHeadline}
						data-active={layer.active || undefined}
						aria-hidden={!layer.active || undefined}
						data-flx="voice.voice-health-summary.headline"
					>
						{layer.value}
					</span>
				))}
			</span>
			<span className={styles.healthActions} data-flx="voice.voice-health-summary.actions">
				{trailing}
			</span>
			<span className={styles.healthDetailSlot} data-flx="voice.voice-health-summary.detail-slot">
				{details.map((layer) => (
					<span
						key={layer.key}
						className={styles.healthDetail}
						data-active={layer.active || undefined}
						aria-hidden={!layer.active || undefined}
						data-flx="voice.voice-health-summary.detail"
					>
						{layer.value}
					</span>
				))}
			</span>
		</div>
	);
}
