// SPDX-License-Identifier: AGPL-3.0-or-later

import crypto from 'node:crypto';
import type {UserID} from '@app/api/BrandedTypes';
import type {GatewayDispatchEvent} from '@app/api/constants/Gateway';
import type {UserRow} from '@app/api/database/types/UserTypes';
import {emitActivity} from '@app/api/infrastructure/activity/ActivityEvents';
import {emitProductEvent} from '@app/api/infrastructure/events/ProductEvents';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';
import {extractEmailDomain} from '@app/api/utils/EmailDomainUtils';
import {isJsonRecord, parseJsonWithGuard} from '@app/api/utils/JsonBoundaryUtils';
import {
	classifyBounce,
	type EmailBounceBucket,
	isPermanentAddressError,
} from '@app/api/webhook/EmailBounceClassification';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import {redactEmailAddresses} from '@pkgs/email/src/SmtpEmailProvider';

const SWEEGO_WEBHOOK_TOLERANCE_SECONDS = 300;

const sweegoEventsTotal = registerCounter(
	'fluxer_api_sweego_events_total',
	'Sweego webhook events by event type, bounce bucket and the action taken on the account',
);

function bucketOf(event: SweegoEvent): EmailBounceBucket {
	const responseCode = typeof event.response_code === 'number' ? event.response_code : null;
	return classifyBounce(event.details ?? '', responseCode);
}

function eventTime(event: SweegoEvent): Date {
	const parsed = new Date(event.timestamp);
	return Number.isNaN(parsed.getTime()) ? new Date() : parsed;
}

interface ISweegoUserRepository {
	findByEmail(email: string): Promise<User | null>;
	patchUpsert(userId: UserID, patch: Partial<UserRow>, currentRow: UserRow): Promise<User | null>;
}

interface ISweegoGatewayService {
	dispatchPresence(params: {userId: UserID; event: GatewayDispatchEvent; data: unknown}): Promise<void>;
}

type SweegoEventType =
	| 'email_sent'
	| 'delivered'
	| 'soft_bounce'
	| 'hard_bounce'
	| 'list_unsub'
	| 'complaint'
	| 'email_clicked'
	| 'email_opened'
	| string;

interface SweegoEvent {
	event_type: SweegoEventType;
	timestamp: string;
	swg_uid?: string;
	event_id?: string;
	details?: string;
	channel?: string;
	transaction_id?: string;
	recipient: string;
	domain_from?: string;
	campaign_type?: string;
	campaign_id?: string;
	response_code?: unknown;
}

function isOptionalString(value: unknown): boolean {
	return value === undefined || typeof value === 'string';
}

function isSweegoEvent(value: unknown): value is SweegoEvent {
	if (!isJsonRecord(value)) return false;
	return (
		typeof value['event_type'] === 'string' &&
		typeof value['timestamp'] === 'string' &&
		typeof value['recipient'] === 'string' &&
		isOptionalString(value['swg_uid']) &&
		isOptionalString(value['event_id']) &&
		isOptionalString(value['details']) &&
		isOptionalString(value['channel']) &&
		isOptionalString(value['transaction_id']) &&
		isOptionalString(value['domain_from']) &&
		isOptionalString(value['campaign_type']) &&
		isOptionalString(value['campaign_id'])
	);
}

export class SweegoWebhookService {
	constructor(
		private readonly userRepository: ISweegoUserRepository,
		private readonly gatewayService: ISweegoGatewayService,
	) {}

	verifySignature(body: string, webhookId: string, timestamp: string, signature: string, secret: string): boolean {
		try {
			const secretBytes = Buffer.from(secret, 'base64');
			const contentToSign = `${webhookId}.${timestamp}.${body}`;
			const digest = crypto.createHmac('sha256', secretBytes).update(contentToSign).digest();
			const computedSignature = digest.toString('base64');
			const computedBuffer = Buffer.from(computedSignature);
			const receivedBuffer = Buffer.from(signature);
			if (computedBuffer.length !== receivedBuffer.length) {
				return false;
			}
			return crypto.timingSafeEqual(computedBuffer, receivedBuffer);
		} catch (error) {
			Logger.error({error}, 'Error verifying Sweego webhook signature');
			return false;
		}
	}

	async handleWebhook(params: {
		body: string;
		webhookId?: string;
		timestamp?: string;
		signature?: string;
		secret?: string | null;
	}): Promise<{
		status: number;
		body: string | null;
	}> {
		const {body, webhookId, timestamp, signature, secret} = params;
		if (!secret) {
			Logger.error('Sweego webhook secret is not configured');
			return {status: 503, body: 'Sweego webhook secret not configured'};
		}
		if (!webhookId || !timestamp || !signature) {
			Logger.warn('Sweego webhook missing signature headers');
			return {status: 401, body: 'Missing signature headers'};
		}
		const timestampSeconds = Number(timestamp);
		if (
			!Number.isFinite(timestampSeconds) ||
			Math.abs(Date.now() / 1000 - timestampSeconds) > SWEEGO_WEBHOOK_TOLERANCE_SECONDS
		) {
			Logger.warn({timestamp}, 'Sweego webhook timestamp outside tolerance');
			return {status: 401, body: 'Invalid timestamp'};
		}
		const isValid = this.verifySignature(body, webhookId, timestamp, signature, secret);
		if (!isValid) {
			Logger.warn('Sweego webhook signature verification failed');
			return {status: 401, body: 'Invalid signature'};
		}
		const event = parseJsonWithGuard(body, isSweegoEvent);
		if (!event) {
			Logger.error({body: body.slice(0, 1000)}, 'Failed to parse Sweego webhook JSON body');
			return {status: 400, body: 'Invalid JSON'};
		}
		await this.processEvent(event);
		return {status: 200, body: null};
	}

	async processEvent(event: SweegoEvent): Promise<void> {
		switch (event.event_type) {
			case 'hard_bounce':
				await this.handleHardBounce(event);
				return;
			case 'complaint':
				await this.handleComplaint(event);
				return;
			case 'soft_bounce':
				this.handleSoftBounce(event);
				return;
			case 'delivered':
				await this.handleDelivered(event);
				return;
			default:
				Logger.debug({eventType: event.event_type}, 'Sweego event received (ignored)');
		}
	}

	private handleSoftBounce(event: SweegoEvent): void {
		const bucket = bucketOf(event);
		sweegoEventsTotal.inc(`event="soft_bounce",bucket="${bucket}",action="none"`);
		Logger.info(
			{
				domain: extractEmailDomain(event.recipient),
				details: redactEmailAddresses(event.details ?? ''),
				bucket,
				eventId: event.event_id,
			},
			'Sweego soft bounce received',
		);
	}

	private async handleComplaint(event: SweegoEvent): Promise<void> {
		sweegoEventsTotal.inc('event="complaint",bucket="complaint",action="none"');
		Logger.warn(
			{domain: extractEmailDomain(event.recipient), eventId: event.event_id},
			'Sweego spam complaint received',
		);
		const user = await this.userRepository.findByEmail(event.recipient);
		if (!user) return;
		await emitActivity('email_bounced', user.id.toString(), {
			user_id: user.id.toString(),
			kind: 'complaint',
			provider_event_id: event.event_id ?? `${event.event_type}:${event.recipient}`,
			email_domain: extractEmailDomain(event.recipient) ?? '',
		});
		emitProductEvent('email.bounced', {address: event.recipient, bucket: 'complaint', permanent: false});
	}

	private async handleHardBounce(event: SweegoEvent): Promise<void> {
		const details = redactEmailAddresses(event.details ?? '');
		const bucket = bucketOf(event);
		const flag = isPermanentAddressError(bucket);
		const logFields = {domain: extractEmailDomain(event.recipient), details, bucket, eventId: event.event_id};
		if (!flag) {
			sweegoEventsTotal.inc(`event="hard_bounce",bucket="${bucket}",action="none"`);
			Logger.info(logFields, 'Sweego hard bounce is not an address error; leaving the address as is');
			return;
		}
		Logger.warn(logFields, 'Processing hard bounce - marking email as invalid');
		const user = await this.userRepository.findByEmail(event.recipient);
		if (!user) {
			sweegoEventsTotal.inc(`event="hard_bounce",bucket="${bucket}",action="no_user"`);
			Logger.warn({bucket}, 'User not found for bounced email');
			return;
		}
		await emitActivity('email_bounced', user.id.toString(), {
			user_id: user.id.toString(),
			kind: 'hard',
			provider_event_id: event.event_id ?? `${event.event_type}:${event.recipient}`,
			email_domain: extractEmailDomain(event.recipient) ?? '',
		});
		emitProductEvent('email.bounced', {address: event.recipient, bucket, permanent: true});
		if (user.emailBounced) {
			sweegoEventsTotal.inc(`event="hard_bounce",bucket="${bucket}",action="already_flagged"`);
			Logger.debug({userId: user.id}, 'Email already marked as bounced');
			return;
		}
		const updatedUser = await this.userRepository.patchUpsert(
			user.id,
			{
				email_bounced: true,
				email_verified: false,
				email_bounced_reason: bucket,
				email_bounced_at: eventTime(event),
			},
			user.toRow(),
		);
		sweegoEventsTotal.inc(`event="hard_bounce",bucket="${bucket}",action="flagged"`);
		Logger.info({userId: user.id, bucket, details}, 'User email marked as bounced');
		if (updatedUser) {
			await dispatchUserUpdate(this.gatewayService, updatedUser);
		}
	}

	private async handleDelivered(event: SweegoEvent): Promise<void> {
		const user = await this.userRepository.findByEmail(event.recipient);
		if (!user?.emailBounced) return;
		const deliveredAt = eventTime(event);
		if (user.emailBouncedAt && deliveredAt <= user.emailBouncedAt) {
			sweegoEventsTotal.inc('event="delivered",bucket="none",action="older_than_bounce"');
			return;
		}
		const updatedUser = await this.userRepository.patchUpsert(user.id, {email_bounced: false}, user.toRow());
		sweegoEventsTotal.inc('event="delivered",bucket="none",action="cleared"');
		Logger.info(
			{userId: user.id, previousBucket: user.emailBouncedReason, eventId: event.event_id},
			'Mail delivered to an address marked as bounced; clearing the flag',
		);
		if (updatedUser) {
			await dispatchUserUpdate(this.gatewayService, updatedUser);
		}
	}
}
