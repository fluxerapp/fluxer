// SPDX-License-Identifier: AGPL-3.0-or-later
import type {GatewayRolloutWire} from '@fluxer/schema/src/domains/admin/GatewayRolloutSchemas';
import type {LegacyPushServiceDeliveryWire} from '@fluxer/schema/src/domains/admin/PushRelaySchemas';
import type {StageChannelsConfig} from '@fluxer/schema/src/domains/admin/StageChannelsSchemas';
import type {INatsConnectionManager} from '@pkgs/nats/src/INatsConnectionManager';

const textEncoder = new TextEncoder();
type ConfigMessage =
	| [subject: 'config.gateway.rollout', type: 'gateway_rollout_config', config: GatewayRolloutWire]
	| [subject: 'config.push.delivery', type: 'push_service_delivery_config', config: LegacyPushServiceDeliveryWire]
	| [subject: 'config.stage.channels', type: 'stage_channels_config', config: StageChannelsConfig]
	| [subject: 'voice.servers.down', type: 'voice_servers_down', config: {server_ids: Array<string>}]
	| [subject: 'voice.servers.up', type: 'voice_servers_up', config: {server_ids: Array<string>}];
export class NatsConfigPublisher {
	constructor(private readonly connectionManager: INatsConnectionManager) {}
	async publish(...[subject, type, config]: ConfigMessage): Promise<void> {
		if (this.connectionManager.isClosed()) await this.connectionManager.connect();
		const connection = this.connectionManager.getConnection();
		connection.publish(subject, textEncoder.encode(JSON.stringify({type, config})));
		await connection.flush();
	}
}
