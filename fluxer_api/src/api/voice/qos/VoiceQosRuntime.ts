// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {VoiceRoomStore} from '@app/api/infrastructure/VoiceRoomStore';
import {Logger} from '@app/api/Logger';
import {
	getFluxerVoiceQosResources,
	getGatewayService,
	getKVClient,
	getVoiceAvailabilityService,
	getVoiceRoomStoreInstance,
} from '@app/api/middleware/ServiceRegistry';
import {
	getChannelRepository,
	getGuildRepository,
	getInstanceConfigRepository,
	getLimitConfigService,
	getUserRepository,
} from '@app/api/middleware/ServiceSingletons';
import {fluxerVoiceActive} from '@app/api/voice/FluxerVoiceActivation';
import {VoiceQosEpochClock} from '@app/api/voice/qos/VoiceQosEpoch';
import {VoiceQosEventRepository} from '@app/api/voice/qos/VoiceQosEventRepository';
import {setVoiceQosRuntime} from '@app/api/voice/qos/VoiceQosHooks';
import {VoiceQosProfileRepository} from '@app/api/voice/qos/VoiceQosProfileRepository';
import {VoiceQosRuleIndex} from '@app/api/voice/qos/VoiceQosRuleIndex';
import {VoiceQosRuleRepository} from '@app/api/voice/qos/VoiceQosRuleRepository';
import {VoiceQosService} from '@app/api/voice/qos/VoiceQosService';

interface VoiceQosRuntimeState {
	resources: object;
	service: VoiceQosService;
	rules: VoiceQosRuleIndex;
}

let state: VoiceQosRuntimeState | null = null;

function stop(previous: VoiceQosRuntimeState): void {
	setVoiceQosRuntime(null);
	void previous.rules.shutdown().catch((error: unknown) => {
		Logger.warn({error}, 'fluxer_voice qos rule index shutdown failed');
	});
}

function create(resources: NonNullable<ReturnType<typeof getFluxerVoiceQosResources>>): VoiceQosRuntimeState | null {
	const availability = getVoiceAvailabilityService();
	const roomStore = getVoiceRoomStoreInstance();
	if (availability === null || !(roomStore instanceof VoiceRoomStore)) return null;
	const kv = getKVClient();
	const epochs = new VoiceQosEpochClock(kv);
	const limits = getLimitConfigService();
	const instanceConfig = getInstanceConfigRepository();
	const rules = new VoiceQosRuleIndex({
		source: new VoiceQosRuleRepository(),
		epochs,
		inputs: {
			reload: async () => {
				await Promise.all([limits.refreshCache(), instanceConfig.reloadVoiceQosProfile()]);
			},
		},
		kv,
	});
	const service = new VoiceQosService({
		kv,
		fluxerVoice: resources.tokens,
		nodeLoad: resources.nodeLoad,
		availability,
		affinity: roomStore.fluxerVoice,
		users: getUserRepository(),
		channels: getChannelRepository().channelData,
		guilds: getGuildRepository(),
		limits,
		rules,
		ruleRepository: new VoiceQosRuleRepository(),
		profiles: new VoiceQosProfileRepository(instanceConfig, epochs),
		epochs,
		events: new VoiceQosEventRepository(),
		gateway: getGatewayService(),
	});
	void rules.initialize().catch((error: unknown) => {
		Logger.warn({error}, 'fluxer_voice qos rule index subscription failed, rules load on demand');
	});
	return {resources, service, rules};
}

export function getVoiceQosService(): VoiceQosService | null {
	const resources = Config.voice.enabled && fluxerVoiceActive() ? getFluxerVoiceQosResources() : null;
	if (state !== null && state.resources === resources) return state.service;
	if (state !== null) stop(state);
	state = resources === null ? null : create(resources);
	setVoiceQosRuntime(state?.service ?? null);
	return state?.service ?? null;
}

export function shutdownVoiceQosService(): void {
	if (state === null) return;
	stop(state);
	state = null;
}
