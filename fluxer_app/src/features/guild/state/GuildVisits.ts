// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import Guilds from '@app/features/guild/state/Guilds';
import Messages from '@app/features/messaging/state/MessagingMessages';
import LocationSplit from '@app/features/navigation/state/LocationSplit';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import SelectedGuild from '@app/features/navigation/state/SelectedGuild';
import {deferUntilModulesLoaded} from '@app/features/platform/utils/DeferUntilModulesLoaded';
import {compareStructural, reaction} from 'mobx';

interface VisitFocus {
	readonly guildId: string;
	readonly channelId: string;
	readonly sessionId: string;
}

function resolveVisitFocuses(): Array<VisitFocus> {
	const sessionId = GatewaySessions.foregroundConnection.sessionId;
	if (sessionId == null || !GatewaySessions.foregroundConnection.isReady) return [];
	const focuses: Array<VisitFocus> = [];
	const add = (guildId: string | null | undefined, channelId: string | null) => {
		if (guildId == null || channelId == null || Guilds.getGuild(guildId)?.visiting !== true) return;
		if (!focuses.some((focus) => focus.guildId === guildId)) focuses.push({guildId, channelId, sessionId});
	};
	add(SelectedGuild.selectedGuildId, SelectedChannel.currentChannelId);
	add(LocationSplit.visibleGuildId, LocationSplit.visibleChannelId);
	return focuses;
}

class GuildVisits {
	private readonly endedByUser = new Set<string>();
	private focuses: Array<VisitFocus> = [];

	constructor() {
		deferUntilModulesLoaded(() => {
			reaction(resolveVisitFocuses, (focuses) => this.handleFocuses(focuses), {equals: compareStructural});
		});
	}

	private handleFocuses(focuses: Array<VisitFocus>): void {
		const previous = this.focuses;
		this.focuses = focuses;
		for (const old of previous) {
			if (!focuses.some((focus) => focus.channelId === old.channelId)) {
				Messages.forgetUnfocusedVisitChannel(old.channelId);
			}
			if (!focuses.some((focus) => focus.guildId === old.guildId)) {
				this.sendUnfocus(old.guildId);
			}
		}
		for (const focus of focuses) this.sendFocus(focus);
	}

	markEndedByUser(guildId: string): void {
		this.endedByUser.add(guildId);
	}

	consumeEndedByUser(guildId: string): boolean {
		return this.endedByUser.delete(guildId);
	}

	private sendUnfocus(guildId: string): void {
		if (Guilds.getGuild(guildId)?.visiting !== true) return;
		GatewaySessions.foregroundConnection.socket?.updateGuildSubscriptions({
			subscriptions: {[guildId]: {focused_channel_id: null}},
		});
	}

	private sendFocus(focus: VisitFocus): void {
		GatewaySessions.foregroundConnection.socket?.updateGuildSubscriptions({
			subscriptions: {[focus.guildId]: {active: true, focused_channel_id: focus.channelId}},
		});
	}

	reset(): void {
		this.endedByUser.clear();
	}
}

const guildVisits = new GuildVisits();

ResettableStates.register(guildVisits, () => guildVisits.reset());

export default guildVisits;
