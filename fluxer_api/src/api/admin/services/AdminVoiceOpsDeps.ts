// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {AdminVoiceOpsService} from '@app/api/admin/services/AdminVoiceOpsService';
import {type ChannelID, createChannelID, type GuildID} from '@app/api/BrandedTypes';
import {
	createOfflineVoiceOpsAdminBackend,
	primeOfflineVoiceOpsAdminBackend,
	type VoiceOpsAdminBackend,
} from '@app/api/voice/ops/VoiceOpsAdminBackend';
import {getVoiceOpsAdminBackend} from '@app/api/voice/ops/VoiceOpsRuntime';
import type {VoiceRepository} from '@app/api/voice/VoiceRepository';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export interface AdminVoiceOpsDepsParams {
	kv: IKVProvider;
	voiceRepository: Pick<VoiceRepository, 'listAllServers'>;
	channels: {findUnique(channelId: ChannelID): Promise<{guildId: GuildID | null} | null>};
	snowflake: {generate(): Promise<bigint>};
	auditService: Pick<AdminAuditService, 'createAuditLog'>;
	runtime?: () => VoiceOpsAdminBackend | null;
	now?: () => number;
}

export function createAdminVoiceOpsService(params: AdminVoiceOpsDepsParams): AdminVoiceOpsService {
	const runtime = params.runtime ?? getVoiceOpsAdminBackend;
	let offline: VoiceOpsAdminBackend | null = null;
	return new AdminVoiceOpsService({
		backend: async () => {
			const live = runtime();
			if (live !== null) return live;
			offline ??= createOfflineVoiceOpsAdminBackend({
				kv: params.kv,
				servers: () => params.voiceRepository.listAllServers(),
				newJobId: async () => (await params.snowflake.generate()).toString(),
				...(params.now !== undefined && {now: params.now}),
			});
			await primeOfflineVoiceOpsAdminBackend(offline);
			return offline;
		},
		channels: {
			async guildOfChannel(channelId) {
				const channel = await params.channels.findUnique(createChannelID(channelId));
				return {exists: channel !== null, guildId: channel?.guildId?.toString() ?? null};
			},
		},
		auditService: params.auditService,
		snowflake: params.snowflake,
		...(params.now !== undefined && {now: params.now}),
	});
}
