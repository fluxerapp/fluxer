// SPDX-License-Identifier: AGPL-3.0-or-later

import AppStorage, {subscribeAppStorageScope} from '@app/features/platform/state/PersistentStorage';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {makeAutoObservable} from 'mobx';

interface CompactVoiceCallHeightState {
	defaultHeight: number | null;
	heightsByKey: Record<string, number>;
	expandedByKey: Record<string, boolean>;
}

const COMPACT_VOICE_CALL_HEIGHT_STORAGE_KEY = 'compact_voice_call_heights';
const COMPACT_VOICE_CALL_HEIGHT_MIN = 176;
const COMPACT_VOICE_CALL_HEIGHT_MAX = 1049;
const COMPACT_VOICE_CALL_HEIGHT_DEFAULT = 320;
const LIVEKIT_COMPACT_VOICE_CALL_HEIGHT_MIN = 320;

function compactVoiceCallHeightMin(): number {
	return isFluxerVoiceSwitchOn() ? COMPACT_VOICE_CALL_HEIGHT_MIN : LIVEKIT_COMPACT_VOICE_CALL_HEIGHT_MIN;
}

function clampCompactVoiceCallHeight(value: number, min = COMPACT_VOICE_CALL_HEIGHT_MIN): number {
	return Math.max(min, Math.min(Math.round(value), COMPACT_VOICE_CALL_HEIGHT_MAX));
}

function parseCompactVoiceCallHeight(value: unknown): number | null {
	if (typeof value !== 'number' || !Number.isFinite(value)) {
		return null;
	}
	return clampCompactVoiceCallHeight(value);
}

function parseHeightMap(value: unknown): Record<string, number> {
	if (!isRecord(value)) {
		return {};
	}
	const result: Record<string, number> = {};
	for (const [key, rawHeight] of Object.entries(value)) {
		const parsed = parseCompactVoiceCallHeight(rawHeight);
		if (parsed == null) {
			continue;
		}
		result[key] = parsed;
	}
	return result;
}

function parseBooleanMap(value: unknown): Record<string, boolean> {
	if (!isRecord(value)) {
		return {};
	}
	const result: Record<string, boolean> = {};
	for (const [key, rawValue] of Object.entries(value)) {
		if (typeof rawValue !== 'boolean') {
			continue;
		}
		result[key] = rawValue;
	}
	return result;
}

const LEGACY_CALL_MESSAGE_KEY = /^(\d+):(\d+)$/;

function latestLegacyCallMessageValue<T>(byKey: Readonly<Record<string, T>>, channelId: string): T | undefined {
	let latestMessageId: bigint | null = null;
	let latestValue: T | undefined;
	for (const [key, value] of Object.entries(byKey)) {
		const match = LEGACY_CALL_MESSAGE_KEY.exec(key);
		if (match === null || match[1] !== channelId) continue;
		const messageId = BigInt(match[2] as string);
		if (latestMessageId === null || messageId > latestMessageId) {
			latestMessageId = messageId;
			latestValue = value;
		}
	}
	return latestValue;
}

function lookupByKey<T>(byKey: Readonly<Record<string, T>>, key: string): T | undefined {
	const value = byKey[key];
	if (value !== undefined || !isFluxerVoiceSwitchOn()) return value;
	return latestLegacyCallMessageValue(byKey, key);
}

function getInitialState(): CompactVoiceCallHeightState {
	const raw = AppStorage.getJSON<unknown>(COMPACT_VOICE_CALL_HEIGHT_STORAGE_KEY);
	if (!isRecord(raw)) {
		return {
			defaultHeight: null,
			heightsByKey: {},
			expandedByKey: {},
		};
	}
	return {
		defaultHeight: parseCompactVoiceCallHeight(raw.defaultHeight),
		heightsByKey: parseHeightMap(raw.heightsByKey),
		expandedByKey: parseBooleanMap(raw.expandedByKey),
	};
}

class CompactVoiceCallHeight {
	defaultHeight: number | null = null;
	heightsByKey: Record<string, number> = {};
	expandedByKey: Record<string, boolean> = {};

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		this.reload();
	}

	reload(): void {
		const initialState = getInitialState();
		this.defaultHeight = initialState.defaultHeight;
		this.heightsByKey = initialState.heightsByKey;
		this.expandedByKey = initialState.expandedByKey;
	}

	getStartingHeight(heightKey: string): number {
		return lookupByKey(this.heightsByKey, heightKey) ?? this.defaultHeight ?? COMPACT_VOICE_CALL_HEIGHT_DEFAULT;
	}

	getLiveKitStartingHeight(heightKey: string): number | null {
		const height = this.heightsByKey[heightKey] ?? this.defaultHeight;
		return height == null ? null : clampCompactVoiceCallHeight(height, LIVEKIT_COMPACT_VOICE_CALL_HEIGHT_MIN);
	}

	getExpandedForKey(heightKey: string, defaultValue: boolean): boolean {
		return lookupByKey(this.expandedByKey, heightKey) ?? defaultValue;
	}

	setHeightForKey(heightKey: string, height: number): number {
		const normalizedHeight = clampCompactVoiceCallHeight(height, compactVoiceCallHeightMin());
		this.defaultHeight = normalizedHeight;
		this.heightsByKey = {
			...this.heightsByKey,
			[heightKey]: normalizedHeight,
		};
		this.persist();
		return normalizedHeight;
	}

	setExpandedForKey(heightKey: string, expanded: boolean, {persist = true}: {persist?: boolean} = {}): boolean {
		this.expandedByKey = {
			...this.expandedByKey,
			[heightKey]: expanded,
		};
		if (persist) {
			this.persist();
		}
		return expanded;
	}

	private persist(): void {
		const state: CompactVoiceCallHeightState = {
			defaultHeight: this.defaultHeight,
			heightsByKey: this.heightsByKey,
			expandedByKey: this.expandedByKey,
		};
		AppStorage.setJSON(COMPACT_VOICE_CALL_HEIGHT_STORAGE_KEY, state);
	}
}

export function getGuildVoiceCallExpansionKey(channelId: string): string {
	return `guild-voice:${channelId}`;
}

export function getCompactCallHeightKey(channelId: string, callMessageId: string | null): string {
	if (isFluxerVoiceSwitchOn() || !callMessageId) return channelId;
	return `${channelId}:${callMessageId}`;
}

export {COMPACT_VOICE_CALL_HEIGHT_MAX, COMPACT_VOICE_CALL_HEIGHT_MIN, LIVEKIT_COMPACT_VOICE_CALL_HEIGHT_MIN};

const compactVoiceCallHeight = new CompactVoiceCallHeight();

subscribeAppStorageScope(compactVoiceCallHeight.reload);

export default compactVoiceCallHeight;
