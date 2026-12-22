// SPDX-License-Identifier: AGPL-3.0-or-later

import {deliverQueuedEmail, EmailOutboxJobSchema} from '@app/api/email/EmailOutbox';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

const sendEmail: WorkerTaskHandler = async (payload, helpers) => {
	const parsed = EmailOutboxJobSchema.safeParse(payload);
	if (!parsed.success) {
		helpers.logger.error(
			{issues: parsed.error.issues.map((issue) => issue.path.join('.'))},
			'Dropping a queued email with an unreadable payload',
		);
		return;
	}
	const deps = getWorkerDependencies();
	await deliverQueuedEmail(parsed.data, {
		emailService: deps.emailService,
		cache: deps.cacheService,
		addJob: helpers.addJob,
	});
};

export default sendEmail;
