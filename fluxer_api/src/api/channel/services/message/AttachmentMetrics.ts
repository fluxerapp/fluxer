// SPDX-License-Identifier: AGPL-3.0-or-later

import {registerLabeledHistogram} from '@fluxer/hono/src/middleware/Metrics';

const STEP_BUCKETS_SECONDS = [0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10, 30, 60];

const attachmentStepDuration = registerLabeledHistogram(
	'fluxer_api_attachment_step_duration_seconds',
	'Time spent in each attachment processing step of a message send, by step and upload mode',
	STEP_BUCKETS_SECONDS,
);

export function observeAttachmentStep(step: string, uploadMode: string, ms: number): void {
	attachmentStepDuration.observe(`step="${step}",upload_mode="${uploadMode}"`, ms / 1000);
}
