// SPDX-License-Identifier: AGPL-3.0-or-later

export interface VoiceGatewayRebindConnection {
	readonly fluxerVoice: boolean;
	readonly connected: boolean;
	readonly guildId: string | null;
	readonly channelId: string | null;
	readonly connectionId: string | null;
}

export interface VoiceGatewayRebindTarget {
	readonly guildId: string | null;
	readonly channelId: string;
	readonly connectionId: string;
}

export interface VoiceGatewayReadyEngine<Guilds> {
	handleGatewayReady(guilds: Guilds): void;
	rebindGatewaySession(): void;
}

export interface VoiceGatewayReadyStates<Guilds> {
	handleGatewayReady(guilds: Guilds): void;
}

export function voiceGatewayRebindTarget(connection: VoiceGatewayRebindConnection): VoiceGatewayRebindTarget | null {
	const {fluxerVoice, connected, guildId, channelId, connectionId} = connection;
	if (!fluxerVoice || !connected || channelId === null || connectionId === null) return null;
	return {guildId, channelId, connectionId};
}

interface VoiceGatewayBinding {
	readonly sessionId: string | null;
	readonly voiceState: {
		readonly guild_id: string;
		readonly channel_id: string;
		readonly connection_id: string;
		readonly session_id?: string | null;
	} | null;
}

const REBIND_RETRY_MS = 15_000;
const REBIND_RETRIES = 8;

export function rebindVoiceGatewaySession(
	connection: VoiceGatewayRebindConnection,
	send: (target: VoiceGatewayRebindTarget) => void,
	read?: (target: VoiceGatewayRebindTarget) => VoiceGatewayBinding | null,
): (() => void) | null {
	const target = voiceGatewayRebindTarget(connection);
	if (!target) return null;
	send(target);
	if (!read || target.guildId === null) return null;
	const initial = read(target);
	const sessionId = initial?.sessionId;
	if (!sessionId) return null;
	let previousOwner = initial?.voiceState?.session_id;
	if (previousOwner === sessionId) return null;

	let remaining = REBIND_RETRIES;
	const verify = () => {
		const binding = read(target);
		if (binding?.sessionId !== sessionId) return;
		const state = binding.voiceState;
		if (state) {
			if (
				state.guild_id !== target.guildId ||
				state.channel_id !== target.channelId ||
				state.connection_id !== target.connectionId ||
				state.session_id === sessionId
			)
				return;
			if (state.session_id) {
				previousOwner ??= state.session_id;
				if (state.session_id !== previousOwner) return;
				send(target);
			}
		}
		if (--remaining > 0) timer = setTimeout(verify, REBIND_RETRY_MS);
	};
	let timer = setTimeout(verify, REBIND_RETRY_MS);
	return () => {
		remaining = 0;
		clearTimeout(timer);
	};
}

export function routeVoiceGatewayReady<Guilds>(
	engine: VoiceGatewayReadyEngine<Guilds> | null,
	states: VoiceGatewayReadyStates<Guilds>,
	guilds: Guilds,
): void {
	if (engine === null) {
		states.handleGatewayReady(guilds);
		return;
	}
	engine.handleGatewayReady(guilds);
	engine.rebindGatewaySession();
}
