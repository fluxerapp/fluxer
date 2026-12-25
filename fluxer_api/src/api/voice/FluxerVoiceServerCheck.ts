// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {VoiceOpsConnGrants, VoiceOpsGrantInputs} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {SERVER_CONFIRM_DEADLINE_MS} from '@app/api/voice/VoiceAvailabilityService';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {VoiceServerHealthSource, VoiceServerHealthStatus} from '@app/api/voice/VoiceServerHealth';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import type {VoiceFluxerVoiceServerCheckRequest} from '@fluxer/schema/src/domains/voice/VoiceFluxerVoiceServerCheckSchemas';

export interface FluxerVoiceServerCheckDeps {
	readonly grants: Pick<VoiceOpsConnGrants, 'read' | 'cachedOwner' | 'streamServer'>;
	readonly servers: () => ReadonlyArray<VoiceServerRecord>;
	readonly health: VoiceServerHealthSource | null;
}

async function connectionOn(
	deps: FluxerVoiceServerCheckDeps,
	connectionId: string,
	grant: VoiceOpsGrantInputs,
	server: VoiceServerRecord,
): Promise<boolean> {
	if (grant.server?.serverId === server.serverId) return true;
	if ((await deps.grants.cachedOwner(connectionId)) === server.serverId) return true;
	return deps.grants.streamServer(connectionId, server.serverId);
}

export async function checkFluxerVoiceServer(
	deps: FluxerVoiceServerCheckDeps,
	userId: UserID,
	request: VoiceFluxerVoiceServerCheckRequest,
): Promise<VoiceServerHealthStatus> {
	const grant = await deps.grants.read(request.connection_id);
	if (grant === null || grant.userId !== userId) {
		throw InputValidationError.create('connection_id', 'This voice connection was not given to you.');
	}
	const server = deps.servers().find((candidate) => candidate.endpoint === request.endpoint) ?? null;
	if (server === null || !(await connectionOn(deps, request.connection_id, grant, server))) {
		throw InputValidationError.create('endpoint', 'This voice connection is not on that voice server.');
	}
	const health = deps.health;
	if (health === null) return 'unknown';
	const answered = (await health.confirm?.(server, SERVER_CONFIRM_DEADLINE_MS)) ?? true;
	const status = health.get(server).status;
	return answered || status !== 'up' ? status : 'unknown';
}
