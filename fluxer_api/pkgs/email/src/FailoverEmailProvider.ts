// SPDX-License-Identifier: AGPL-3.0-or-later

import {registerGauge} from '@fluxer/hono/src/middleware/Metrics';
import {createLogger} from '@fluxer/logger/src/Logger';
import type {EmailMessage, EmailSendResult, IEmailProvider} from '@pkgs/email/src/EmailProviderTypes';

const logger = createLogger('@pkgs/email/src/FailoverEmailProvider');

const FAILURE_THRESHOLD = 5;
const FAILURE_WINDOW_MS = 60_000;
const STANDBY_PERIOD_MS = 5 * 60_000;

interface Circuit {
	failures: Array<number>;
	standbyUntil: number;
}

const circuits = new Map<string, Circuit>();

registerGauge(
	'fluxer_api_email_failover_active',
	'1 while relay failures send every email through the standby SMTP relay',
	() => (isFailoverActive() ? 1 : 0),
);

function isFailoverActive(): boolean {
	const now = Date.now();
	for (const circuit of circuits.values()) {
		if (circuit.standbyUntil > now) return true;
	}
	return false;
}

export class FailoverEmailProvider implements IEmailProvider {
	private readonly primary: IEmailProvider;
	private readonly standby: IEmailProvider;
	private readonly circuitKey: string;

	constructor(primary: IEmailProvider, standby: IEmailProvider, circuitKey: string) {
		this.primary = primary;
		this.standby = standby;
		this.circuitKey = circuitKey;
	}

	async sendEmail(message: EmailMessage): Promise<EmailSendResult> {
		const circuit = this.circuit();
		const standbyFirst = circuit.standbyUntil > Date.now();
		if (standbyFirst) {
			const viaStandby = await this.standby.sendEmail(message);
			if (viaStandby.ok || viaStandby.scope === 'recipient') {
				return viaStandby;
			}
			logger.warn(
				{
					templateKey: message.templateKey ?? 'none',
					circuit: this.circuitKey,
					replyCode: viaStandby.replyCode,
					errorCode: viaStandby.errorCode,
				},
				'Standby SMTP relay failed, trying the primary relay',
			);
		}
		const result = await this.primary.sendEmail(message);
		if (result.ok) {
			if (circuit.standbyUntil !== 0) {
				logger.info({circuit: this.circuitKey}, 'Primary SMTP relay sends again, leaving the standby relay');
			}
			circuit.failures = [];
			circuit.standbyUntil = 0;
			return result;
		}
		if (result.scope === 'recipient') {
			return result;
		}
		this.recordRelayFailure(circuit);
		if (standbyFirst) {
			return result;
		}
		logger.warn(
			{
				templateKey: message.templateKey ?? 'none',
				circuit: this.circuitKey,
				replyCode: result.replyCode,
				errorCode: result.errorCode,
			},
			'Primary SMTP relay failed, sending through the standby relay',
		);
		return this.standby.sendEmail(message);
	}

	private circuit(): Circuit {
		let circuit = circuits.get(this.circuitKey);
		if (!circuit) {
			circuit = {failures: [], standbyUntil: 0};
			circuits.set(this.circuitKey, circuit);
		}
		return circuit;
	}

	private recordRelayFailure(circuit: Circuit): void {
		const now = Date.now();
		circuit.failures = [...circuit.failures.filter((at) => now - at < FAILURE_WINDOW_MS), now];
		const probeFailed = circuit.standbyUntil !== 0;
		if (probeFailed || circuit.failures.length >= FAILURE_THRESHOLD) {
			circuit.failures = [];
			circuit.standbyUntil = now + STANDBY_PERIOD_MS;
			logger.error(
				{circuit: this.circuitKey, standbyMinutes: STANDBY_PERIOD_MS / 60_000},
				'Primary SMTP relay keeps failing, sending every email through the standby relay',
			);
		}
	}
}
