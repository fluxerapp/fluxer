// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {installDeferredReaction} from '@app/features/gateway/transport/DeferredReaction';
import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import voiceEngineV2AppConnectionHostAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppConnectionHostAdapter';
import voiceEngineV2AppVoiceStateAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import {goLiveStreamKey} from '@app/features/voice/state/GoLiveStreamKeys';
import {serverKeepsViewerStreamKeys} from '@app/features/voice/utils/StageUtils';
import {ME} from '@fluxer/constants/src/AppConstants';

export interface GoLiveSender {
	getSessionId(): string | null;
	createStream(params: {type: 'guild' | 'call'; guild_id: string | null; channel_id: string}): boolean;
	deleteStream(streamKey: string): boolean;
	watchStream(streamKey: string): boolean;
	pingStream(streamKey: string): boolean;
}

export interface GoLiveDesired {
	guildId: string | null;
	channelId: string;
	userId: string;
	selfStream: boolean;
	watchedOwnerIds: ReadonlyArray<string>;
	heldOwnerIds: ReadonlyArray<string>;
}

export interface GoLiveEcho {
	sessionId: string;
	guildId: string | null;
	channelId: string;
	fluxerVoice: boolean;
}

function roomKey(guildId: string | null, channelId: string): string {
	return `${guildId === null || guildId === ME ? '' : guildId}:${channelId}`;
}

function ownStreamKey(desired: GoLiveDesired): string | null {
	return desired.selfStream
		? goLiveStreamKey({guildId: desired.guildId, channelId: desired.channelId, ownerId: desired.userId})
		: null;
}

function ownerStreamKeys(desired: GoLiveDesired, ownerIds: ReadonlyArray<string>): Set<string> {
	const own = ownStreamKey(desired);
	return new Set(
		ownerIds
			.map((ownerId) => goLiveStreamKey({guildId: desired.guildId, channelId: desired.channelId, ownerId}))
			.filter((key) => key !== own),
	);
}

function wantsStream(desired: GoLiveDesired, streamKey: string): boolean {
	return ownStreamKey(desired) === streamKey || ownerStreamKeys(desired, desired.watchedOwnerIds).has(streamKey);
}

function echoedOwnVoiceState(): GoLiveEcho | null {
	const connectionId = voiceEngineV2AppConnectionHostAdapter.connectionId;
	const own =
		connectionId === null ? null : voiceEngineV2AppVoiceStateAdapter.getVoiceStateByConnectionId(connectionId);
	if (own === null || !serverKeepsViewerStreamKeys(own)) return null;
	const sessionId = own.session_id ?? null;
	if (sessionId === null || sessionId !== GatewaySessions.foregroundConnection.sessionId) return null;
	return {sessionId, guildId: own.guild_id, channelId: own.channel_id, fluxerVoice: own.fluxer_voice === true};
}

function sameEcho(a: GoLiveEcho | null, b: GoLiveEcho | null): boolean {
	return (
		a === b ||
		(a !== null &&
			b !== null &&
			a.sessionId === b.sessionId &&
			a.guildId === b.guildId &&
			a.channelId === b.channelId &&
			a.fluxerVoice === b.fluxerVoice)
	);
}

function voiceConnectionRoom(): string | null {
	const host = voiceEngineV2AppConnectionHostAdapter;
	return host.connectionId === null || host.channelId === null ? null : roomKey(host.guildId, host.channelId);
}

export class FluxerVoiceGoLiveSync {
	private desired: GoLiveDesired | null = null;
	private session: string | null = null;
	private room: string | null = null;
	private own: string | null = null;
	private watching = new Set<string>();
	private confirmed = new Set<string>();
	private stopping = new Map<string, number>();
	private stoppingSession: string | null = null;
	private readonly sender: () => GoLiveSender | null;

	constructor(sender: () => GoLiveSender | null) {
		this.sender = sender;
	}

	sync(desired: GoLiveDesired): void {
		this.desired = desired;
		const sender = this.sender();
		if (sender === null) return;
		const room = roomKey(desired.guildId, desired.channelId);
		const session = sender.getSessionId();
		if (room !== this.room || session !== this.session) {
			this.forget(session, room);
		}
		const own = ownStreamKey(desired);
		if (this.own !== null && this.own !== own && sender.deleteStream(this.own)) {
			const stopping = this.stopsOn(session);
			stopping.set(this.own, (stopping.get(this.own) ?? 0) + 1);
			this.own = null;
		}
		if (own !== null && this.own === null) {
			const created = sender.createStream({
				type: desired.guildId === null ? 'call' : 'guild',
				guild_id: desired.guildId,
				channel_id: desired.channelId,
			});
			if (created) this.own = own;
		}
		const wanted = ownerStreamKeys(desired, desired.watchedOwnerIds);
		const held = ownerStreamKeys(desired, desired.heldOwnerIds);
		const watching = new Set<string>();
		for (const key of this.watching) {
			if (wanted.has(key)) watching.add(key);
			else if (!held.has(key) && !sender.deleteStream(key)) watching.add(key);
		}
		for (const key of wanted) {
			if (!watching.has(key) && sender.watchStream(key)) watching.add(key);
		}
		this.watching = watching;
		for (const key of this.confirmed) {
			if (key !== this.own && !watching.has(key)) this.confirmed.delete(key);
		}
	}

	connected(): void {
		const sender = this.sender();
		if (sender === null || this.desired === null) return;
		if (sender.getSessionId() !== this.session) {
			this.forget(null, this.room);
			return;
		}
		if (this.own !== null && !this.confirmed.has(this.own)) this.own = null;
		const wanted = ownerStreamKeys(this.desired, this.desired.watchedOwnerIds);
		for (const key of this.watching) {
			if (wanted.has(key) && !this.confirmed.has(key)) this.watching.delete(key);
		}
		this.sync(this.desired);
	}

	created(streamKey: string): void {
		if (this.own === streamKey || this.watching.has(streamKey)) this.confirmed.add(streamKey);
	}

	echoed(echo: GoLiveEcho | null): void {
		if (this.desired === null || echo === null || !echo.fluxerVoice || echo.sessionId === this.session) return;
		if (roomKey(echo.guildId, echo.channelId) !== roomKey(this.desired.guildId, this.desired.channelId)) return;
		if (this.sender()?.getSessionId() !== echo.sessionId) return;
		this.sync(this.desired);
	}

	voiceRoomChanged(room: string | null): void {
		if (this.desired === null) return;
		if (room === null || room !== roomKey(this.desired.guildId, this.desired.channelId)) this.reset();
	}

	ping(streamKey: string): void {
		const sender = this.sender();
		if (sender === null) return;
		const sent = sender.getSessionId() === this.session && (this.own === streamKey || this.watching.has(streamKey));
		if (!sent && this.desired !== null && wantsStream(this.desired, streamKey)) return;
		sender.pingStream(streamKey);
	}

	deleted(streamKey: string): boolean {
		this.watching.delete(streamKey);
		this.confirmed.delete(streamKey);
		const stops = this.stopsOn(this.sender()?.getSessionId() ?? null);
		const stopping = stops.get(streamKey) ?? 0;
		if (stopping > 0) {
			if (stopping === 1) stops.delete(streamKey);
			else stops.set(streamKey, stopping - 1);
			return false;
		}
		if (this.own === streamKey) {
			this.own = null;
			return true;
		}
		return this.desired !== null && ownStreamKey(this.desired) === streamKey;
	}

	reset(): void {
		this.desired = null;
		this.forget(null, null);
	}

	private forget(session: string | null, room: string | null): void {
		this.session = session;
		this.room = room;
		this.own = null;
		this.watching = new Set();
		this.confirmed = new Set();
	}

	private stopsOn(session: string | null): Map<string, number> {
		if (session !== this.stoppingSession) {
			this.stoppingSession = session;
			this.stopping = new Map();
		}
		return this.stopping;
	}
}

const fluxerVoiceGoLive = new FluxerVoiceGoLiveSync(() => GatewaySessions.foregroundConnection.socket ?? null);

ResettableStates.register(fluxerVoiceGoLive, () => fluxerVoiceGoLive.reset());

installDeferredReaction(() =>
	safeReaction(
		() => GatewaySessions.foregroundConnection.isConnected,
		(connected) => {
			if (connected) fluxerVoiceGoLive.connected();
		},
	),
);

installDeferredReaction(() =>
	safeReaction(echoedOwnVoiceState, (echo) => fluxerVoiceGoLive.echoed(echo), {equals: sameEcho}),
);

installDeferredReaction(() => safeReaction(voiceConnectionRoom, (room) => fluxerVoiceGoLive.voiceRoomChanged(room)));

export default fluxerVoiceGoLive;
