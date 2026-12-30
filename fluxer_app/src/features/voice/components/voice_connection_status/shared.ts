// SPDX-License-Identifier: AGPL-3.0-or-later

import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {VoiceNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionBackends';
import type {VoiceProcessingMode} from '@app/features/voice/utils/VoiceProcessingProfile';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useEffect, useRef, useState} from 'react';

export const logger = new Logger('VoiceConnectionStatus');

const AUDIO_PROCESSING_DIRECT_INPUT_RAW_DESCRIPTOR = msg({
	message: 'Audio processing (direct input, raw)',
	comment: 'Tooltip in the voice status popout. Describes the studio / direct-input mic processing profile.',
});
const AUDIO_PROCESSING_FOCUSED_VOICE_DESCRIPTOR = msg({
	message: 'Audio processing (focused voice)',
	comment: 'Tooltip in the voice status popout. Describes the focused-voice mic processing profile.',
});
const AUDIO_PROCESSING_CUSTOM_ENHANCED_DESCRIPTOR = msg({
	message: 'Audio processing (custom, enhanced)',
	comment:
		'Tooltip in the voice status popout. Describes the custom mic processing profile with enhanced (DeepFilterNet3) noise suppression.',
});
const AUDIO_PROCESSING_CUSTOM_DESCRIPTOR = msg({
	message: 'Audio processing (custom)',
	comment:
		'Tooltip in the voice status popout. Describes the custom mic processing profile with browser-built-in noise suppression.',
});
const AUDIO_PROCESSING_CUSTOM_NO_SUPPRESSION_DESCRIPTOR = msg({
	message: 'Audio processing (custom, no suppression)',
	comment: 'Tooltip in the voice status popout. Describes the custom mic processing profile with no noise suppression.',
});
const PROCESSING_DIRECT_INPUT_DETAIL_DESCRIPTOR = msg({
	message: 'Direct input, raw',
	comment: 'Shown under the Audio processing row in the voice connection details popout for the studio profile.',
});
const PROCESSING_FOCUSED_VOICE_DETAIL_DESCRIPTOR = msg({
	message: 'Focused voice',
	comment: 'Shown under the Audio processing row in the voice connection details popout for the focused voice profile.',
});
const PROCESSING_CUSTOM_ENHANCED_DETAIL_DESCRIPTOR = msg({
	message: 'Custom, enhanced noise suppression',
	comment:
		'Shown under the Audio processing row in the voice connection details popout for the custom profile with enhanced noise suppression.',
});
const PROCESSING_CUSTOM_DETAIL_DESCRIPTOR = msg({
	message: 'Custom, standard noise suppression',
	comment:
		'Shown under the Audio processing row in the voice connection details popout for the custom profile with the browser built-in noise suppression.',
});
const PROCESSING_CUSTOM_NO_SUPPRESSION_DETAIL_DESCRIPTOR = msg({
	message: 'Custom, no noise suppression',
	comment:
		'Shown under the Audio processing row in the voice connection details popout for the custom profile without noise suppression.',
});
export const LATENCY_GRAPH_DESCRIPTOR = msg({
	message: 'Latency graph',
	comment: 'Aria label for the latency graph chart in the voice connection status popout.',
});

function formatNumber(locale: string, value: number, maximumFractionDigits: number): string {
	return getCachedNumberFormat(locale, {maximumFractionDigits}).format(value);
}

function formatUnit(
	locale: string,
	value: number,
	unit: string,
	fallbackUnit: string,
	maximumFractionDigits: number,
): string {
	try {
		return getCachedNumberFormat(locale, {
			style: 'unit',
			unit,
			unitDisplay: 'short',
			maximumFractionDigits,
		}).format(value);
	} catch {
		return `${formatNumber(locale, value, maximumFractionDigits)} ${fallbackUnit}`;
	}
}

export function formatPacketLossPercent(packetLoss: number, locale: string): string {
	const normalizedPacketLoss = Number.isFinite(packetLoss) && packetLoss > 0 ? packetLoss : 0;
	return getCachedNumberFormat(locale, {
		style: 'percent',
		minimumFractionDigits: 1,
		maximumFractionDigits: 1,
	}).format(normalizedPacketLoss / 100);
}

export function formatMilliseconds(milliseconds: number, locale: string): string {
	const normalizedMilliseconds = Number.isFinite(milliseconds) && milliseconds > 0 ? milliseconds : 0;
	return formatUnit(locale, normalizedMilliseconds, 'millisecond', 'ms', 0);
}

const ENHANCED_NOISE_SUPPRESSION_BACKENDS: ReadonlySet<VoiceNoiseSuppressionBackend> = new Set([
	'deep_filter',
	'gtcrn',
	'rnnoise',
]);

export function getAudioProcessingTooltip(
	i18n: I18n,
	mode: VoiceProcessingMode,
	backend: VoiceNoiseSuppressionBackend,
): string {
	if (mode === 'studio') return i18n._(AUDIO_PROCESSING_DIRECT_INPUT_RAW_DESCRIPTOR);
	if (mode === 'voice') return i18n._(AUDIO_PROCESSING_FOCUSED_VOICE_DESCRIPTOR);
	if (ENHANCED_NOISE_SUPPRESSION_BACKENDS.has(backend)) return i18n._(AUDIO_PROCESSING_CUSTOM_ENHANCED_DESCRIPTOR);
	if (backend === 'none') return i18n._(AUDIO_PROCESSING_CUSTOM_NO_SUPPRESSION_DESCRIPTOR);
	return i18n._(AUDIO_PROCESSING_CUSTOM_DESCRIPTOR);
}

export function getAudioProcessingDetail(
	i18n: I18n,
	mode: VoiceProcessingMode,
	backend: VoiceNoiseSuppressionBackend,
): string {
	if (mode === 'studio') return i18n._(PROCESSING_DIRECT_INPUT_DETAIL_DESCRIPTOR);
	if (mode === 'voice') return i18n._(PROCESSING_FOCUSED_VOICE_DETAIL_DESCRIPTOR);
	if (ENHANCED_NOISE_SUPPRESSION_BACKENDS.has(backend)) return i18n._(PROCESSING_CUSTOM_ENHANCED_DETAIL_DESCRIPTOR);
	if (backend === 'none') return i18n._(PROCESSING_CUSTOM_NO_SUPPRESSION_DETAIL_DESCRIPTOR);
	return i18n._(PROCESSING_CUSTOM_DETAIL_DESCRIPTOR);
}

export function isAudioProcessingActive(mode: VoiceProcessingMode, backend: VoiceNoiseSuppressionBackend): boolean {
	return mode === 'voice' || (mode === 'custom' && backend !== 'none');
}

export interface CrossfadeLayer<T> {
	readonly key: string;
	readonly value: T;
	readonly active: boolean;
}

const CROSSFADE_LAYER_LIMIT = 3;
const LABEL_DWELL_MS = 180;
const CROSSFADE_PRUNE_MS = 320;

function useWakeAt(at: number | null): void {
	const [, wake] = useState(0);
	useEffect(() => {
		if (at === null) return;
		let timer = 0;
		const arm = () => {
			timer = window.setTimeout(
				() => {
					if (performance.now() < at) arm();
					else wake((tick) => tick + 1);
				},
				Math.max(0, at - performance.now()),
			);
		};
		arm();
		return () => window.clearTimeout(timer);
	}, [at]);
}

interface DwellShown<T> {
	readonly key: string;
	readonly value: T;
	readonly at: number;
}

export interface DwellClock<T> {
	shown: DwellShown<T> | null;
}

export function createDwellClock<T>(): DwellClock<T> {
	return {shown: null};
}

export function useDwellValue<T>(
	key: string,
	value: T,
	sharedClock?: DwellClock<T>,
): {readonly key: string; readonly value: T} {
	const ownClockRef = useRef<DwellClock<T>>({shown: null});
	const clock = sharedClock ?? ownClockRef.current;
	const localRef = useRef<{readonly key: string; readonly value: T} | null>(null);
	const now = performance.now();
	const shown = clock.shown;
	if (shown === null) clock.shown = {key, value, at: Number.NEGATIVE_INFINITY};
	else if (key === shown.key) clock.shown = {key, value, at: shown.at};
	else if (now >= shown.at + LABEL_DWELL_MS) clock.shown = {key, value, at: now};
	const current = clock.shown ?? {key, value, at: now};
	if (current.key === key) localRef.current = {key, value};
	else if (localRef.current?.key !== current.key) localRef.current = {key: current.key, value: current.value};
	useWakeAt(key === current.key ? null : current.at + LABEL_DWELL_MS);
	return localRef.current ?? {key, value};
}

export function useCrossfadeLayers<T>(key: string, value: T): ReadonlyArray<CrossfadeLayer<T>> {
	const shownKey = useDwellValue(key, key).key;
	const layersRef = useRef<ReadonlyArray<{readonly key: string; readonly value: T}>>([]);
	const pruneRef = useRef({key: shownKey, at: 0});
	const now = performance.now();
	if (pruneRef.current.key !== shownKey) pruneRef.current = {key: shownKey, at: now + CROSSFADE_PRUNE_MS};
	const known = layersRef.current.some((layer) => layer.key === shownKey);
	let layers = layersRef.current;
	if (!known) {
		layers = [...layers, {key: shownKey, value}];
	} else if (shownKey === key) {
		layers = layers.map((layer) => (layer.key === key ? {key, value} : layer));
	}
	if (layers.length > 1 && now >= pruneRef.current.at) layers = layers.filter((layer) => layer.key === shownKey);
	while (layers.length > CROSSFADE_LAYER_LIMIT) {
		const dropAt = layers.findIndex((layer) => layer.key !== shownKey);
		layers = layers.filter((_, index) => index !== dropAt);
	}
	layersRef.current = layers;
	useWakeAt(layers.length > 1 ? pruneRef.current.at : null);
	return layers.map((layer) => ({...layer, active: layer.key === shownKey}));
}
