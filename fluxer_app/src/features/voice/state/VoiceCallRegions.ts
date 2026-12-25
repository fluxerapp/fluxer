// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import * as CallCommands from '@app/features/voice/commands/CallCommands';
import type {RtcRegionResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';
import {makeAutoObservable} from 'mobx';

const logger = new Logger('VoiceCallRegions');

const NO_REGIONS: ReadonlyArray<RtcRegionResponse> = Object.freeze([]);

class VoiceCallRegions {
	private channelId: string | null = null;
	private regions: ReadonlyArray<RtcRegionResponse> = NO_REGIONS;
	private pendingChannelId: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	regionsFor(channelId: string | null): ReadonlyArray<RtcRegionResponse> {
		return channelId !== null && channelId === this.channelId ? this.regions : NO_REGIONS;
	}

	prefetch(channelId: string): void {
		if (channelId === this.channelId || channelId === this.pendingChannelId) {
			return;
		}
		this.pendingChannelId = channelId;
		CallCommands.fetchCallRegions(channelId).then(
			(regions) => this.settle(channelId, regions),
			(error: unknown) => {
				logger.error('Failed to fetch voice regions:', error);
				this.settle(channelId, null);
			},
		);
	}

	private settle(channelId: string, regions: ReadonlyArray<RtcRegionResponse> | null): void {
		if (this.pendingChannelId !== channelId) {
			return;
		}
		this.pendingChannelId = null;
		if (regions !== null) {
			this.channelId = channelId;
			this.regions = regions;
		}
	}
}

export default new VoiceCallRegions();
