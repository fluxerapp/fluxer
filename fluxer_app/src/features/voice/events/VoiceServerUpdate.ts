// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {VOICE_MESH_ENDPOINT, VOICE_MESH_TOKEN} from '@app/features/voice/engine/mesh/VoiceMeshSignal';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import VoiceCallRegions from '@app/features/voice/state/VoiceCallRegions';

interface VoiceServerUpdateSfuPayload {
	p2p?: undefined;
	fluxer_voice?: undefined;
	token: string;
	endpoint: string;
	connection_id: string;
	guild_id?: string;
	channel_id?: string;
	e2ee_key?: string | null;
	room?: string;
}

interface VoiceServerUpdateP2pPayload {
	p2p: true;
	fluxer_voice?: undefined;
	ice_servers: Array<Pick<RTCIceServer, 'urls'>>;
	connection_id: string;
	guild_id?: string;
	channel_id?: string;
}

interface VoiceServerUpdateFluxerVoicePayload {
	fluxer_voice: true;
	p2p?: undefined;
	token: string;
	endpoint: string | null;
	connection_id: string;
	region_id?: string;
	native_desktop?: true;
	media_transport?: unknown;
	guild_id: string | null;
	channel_id?: string;
}

type VoiceServerUpdatePayload =
	| VoiceServerUpdateSfuPayload
	| VoiceServerUpdateP2pPayload
	| VoiceServerUpdateFluxerVoicePayload;

const logger = new Logger('VoiceServerUpdate');

export function handleVoiceServerUpdate(data: VoiceServerUpdatePayload, _context: GatewayHandlerContext): void {
	const engine = VoiceRuntime.engine;
	if (engine === null) {
		logger.warn('Dropping a voice server update that arrived before the voice runtime loaded', {
			connectionId: data.connection_id,
		});
		return;
	}
	if (data.fluxer_voice === true) {
		if (data.endpoint === null) {
			engine.handleVoiceServerLost(data.connection_id);
			return;
		}
		VoiceRuntime.noteFluxerVoiceGrant(data.native_desktop === true);
		engine.handleVoiceServerUpdate({
			token: data.token,
			endpoint: data.endpoint,
			connection_id: data.connection_id,
			guild_id: data.guild_id ?? undefined,
			channel_id: data.channel_id,
			e2ee_key: null,
			fluxer_voice: true,
			region_id: data.region_id,
			native_desktop: data.native_desktop === true,
			media_transport: data.media_transport,
		});
		const regionChannelId = data.channel_id ?? VoiceRuntime.channelId;
		if (data.region_id !== undefined && regionChannelId !== null) {
			VoiceCallRegions.prefetch(regionChannelId);
		}
		return;
	}
	if (data.p2p === true) {
		engine.handleVoiceServerUpdate({
			token: VOICE_MESH_TOKEN,
			endpoint: VOICE_MESH_ENDPOINT,
			connection_id: data.connection_id,
			guild_id: data.guild_id,
			channel_id: data.channel_id,
			e2ee_key: null,
			ice_servers: data.ice_servers,
		});
		return;
	}
	engine.handleVoiceServerUpdate({
		token: data.token,
		endpoint: data.endpoint,
		connection_id: data.connection_id,
		guild_id: data.guild_id,
		channel_id: data.channel_id,
		e2ee_key: data.e2ee_key ?? null,
		room: data.room ?? null,
	});
}
