// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import CallState from '@app/features/voice/state/CallState';
import VoiceCallRegions from '@app/features/voice/state/VoiceCallRegions';
import {AUTOMATIC_VOICE_REGION_ID} from '@fluxer/constants/src/ChannelConstants';
import type {RtcRegionResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useEffect} from 'react';

const CLOSEST_AVAILABLE_REGION_DESCRIPTOR = msg({
	message: '{activeRegion} (closest available to {preferredRegion})',
	comment:
		'Voice region shown when the call runs in a different region than the one picked for the channel or call. activeRegion is the region in use, preferredRegion is the region that was picked. Example: Frankfurt (closest available to Brazil).',
});

export function voiceRegionDisplayName(regionId: string, regions: ReadonlyArray<RtcRegionResponse>): string {
	const regionName = regions.find((region) => region.id === regionId)?.name;
	if (regionName && regionName !== regionId) {
		return regionName;
	}
	return regionId
		.split('-')
		.map((part) => {
			const lower = part.toLowerCase();
			if (lower === 'us') return 'US';
			if (lower === 'eu') return 'EU';
			return `${lower.slice(0, 1).toUpperCase()}${lower.slice(1)}`;
		})
		.join(' ');
}

export function voiceRegionOverride(channelId: string, guildId: string | null): string | null {
	const override =
		guildId === null
			? (CallState.getCall(channelId)?.region ?? null)
			: (Channels.getChannel(channelId)?.rtcRegion ?? null);
	return override === null || override === AUTOMATIC_VOICE_REGION_ID ? null : override;
}

export function formatActiveVoiceRegion(
	i18n: I18n,
	activeRegionId: string,
	overrideRegionId: string | null,
	regions: ReadonlyArray<RtcRegionResponse>,
): string {
	const activeRegion = voiceRegionDisplayName(activeRegionId, regions);
	if (overrideRegionId === null || overrideRegionId === activeRegionId) {
		return activeRegion;
	}
	return i18n._(CLOSEST_AVAILABLE_REGION_DESCRIPTOR, {
		activeRegion,
		preferredRegion: voiceRegionDisplayName(overrideRegionId, regions),
	});
}

export function useVoiceCallRegions(channelId: string | null): ReadonlyArray<RtcRegionResponse> {
	useEffect(() => {
		if (channelId !== null) {
			VoiceCallRegions.prefetch(channelId);
		}
	}, [channelId]);
	return VoiceCallRegions.regionsFor(channelId);
}
