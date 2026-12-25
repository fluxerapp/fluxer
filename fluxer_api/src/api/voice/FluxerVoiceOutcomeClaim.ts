// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {VoiceOpsConnGrants} from '@app/api/voice/ops/VoiceOpsConnGrants';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import type {VoiceFluxerVoiceOutcomeReportRequest} from '@fluxer/schema/src/domains/voice/VoiceFluxerVoiceOutcomeReportSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const OUTCOME_CLAIM_PREFIX = 'voice:fv:outcome_report';
const OUTCOME_CLAIM_TTL_SECONDS = 24 * 60 * 60;
const OUTCOME_CLAIM_ATTEMPTS = 4;
const SESSION_END = 'ended';

interface HeldOutcome {
	outcome: string;
	series: string;
}

function readHeldOutcome(value: string): HeldOutcome | null {
	try {
		const held: unknown = JSON.parse(value);
		if (typeof held !== 'object' || held === null) return null;
		const {outcome, series} = held as Record<string, unknown>;
		if (typeof outcome !== 'string' || typeof series !== 'string') return null;
		return {outcome, series};
	} catch {
		return null;
	}
}

function alreadyReported(): InputValidationError {
	return InputValidationError.create('connection_id', 'This voice connection already has a report.');
}

export async function claimFluxerVoiceOutcomeReport(
	kvClient: IKVProvider,
	userId: UserID,
	report: VoiceFluxerVoiceOutcomeReportRequest,
	series: string,
): Promise<string | null> {
	const grant = await new VoiceOpsConnGrants(kvClient).read(report.connection_id);
	if (grant === null || grant.userId !== userId) {
		throw InputValidationError.create('connection_id', 'This voice connection was not given to you.');
	}
	const key = `${OUTCOME_CLAIM_PREFIX}:${report.connection_id}`;
	const claim = JSON.stringify({outcome: report.outcome, series} satisfies HeldOutcome);
	for (let attempt = 0; attempt < OUTCOME_CLAIM_ATTEMPTS; attempt++) {
		if (await kvClient.setnx(key, claim, OUTCOME_CLAIM_TTL_SECONDS)) return null;
		const value = await kvClient.get(key);
		if (value === null) continue;
		const held = readHeldOutcome(value);
		if (held === null || held.outcome === SESSION_END) throw alreadyReported();
		if (await kvClient.compareAndSwap(key, value, claim, OUTCOME_CLAIM_TTL_SECONDS)) return held.series;
	}
	throw alreadyReported();
}
