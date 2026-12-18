// SPDX-License-Identifier: AGPL-3.0-or-later

import crypto from 'node:crypto';
import type {UserID} from '@app/api/BrandedTypes';
import type {GatewayDispatchEvent} from '@app/api/constants/Gateway';
import type {UserRow} from '@app/api/database/types/UserTypes';
import {emitProductEvent} from '@app/api/infrastructure/events/ProductEvents';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';
import {extractEmailDomain} from '@app/api/utils/EmailDomainUtils';
import {isJsonRecord, parseJsonUnknown} from '@app/api/utils/JsonBoundaryUtils';
import {
	bounceDetailsForStorage,
	classifyBounce,
	type EmailBounceBucket,
	isPermanentAddressError,
} from '@app/api/webhook/EmailBounceClassification';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import {redactEmailAddresses} from '@pkgs/email/src/SmtpEmailProvider';

const SENDGRID_WEBHOOK_TOLERANCE_SECONDS = 90_000;
const PEM_PUBLIC_KEY_HEADER = '-----BEGIN PUBLIC KEY-----';
const SMTP_REPLY_CODE = /^\s*([245]\d\d)\b/;

const ADDRESS_DROP_REASONS: ReadonlySet<string> = new Set(['Bounced Address', 'Invalid', 'Spam Reporting Address']);

const COUNTED_EVENTS: ReadonlySet<string> = new Set([
	'processed',
	'deferred',
	'delivered',
	'open',
	'click',
	'unsubscribe',
	'group_unsubscribe',
	'group_resubscribe',
	'account_status_change',
]);

const sendgridEventsTotal = registerCounter(
	'fluxer_api_sendgrid_events_total',
	'SendGrid webhook events by event type, bounce bucket and the action taken on the account',
);

interface ISendGridUserRepository {
	findByEmail(email: string): Promise<User | null>;
	patchUpsert(userId: UserID, patch: Partial<UserRow>, currentRow: UserRow): Promise<User | null>;
}

interface ISendGridGatewayService {
	dispatchPresence(params: {userId: UserID; event: GatewayDispatchEvent; data: unknown}): Promise<void>;
}

interface SendGridEvent {
	event: string;
	email?: string;
	timestamp?: number | string;
	sg_event_id?: string;
	sg_message_id?: string;
	reason?: string;
	status?: string;
	type?: string;
	bounce_classification?: string;
}

interface SendGridRecipientEvent extends SendGridEvent {
	email: string;
}

function isOptionalString(value: unknown): boolean {
	return value === undefined || typeof value === 'string';
}

function isSendGridEvent(value: unknown): value is SendGridEvent {
	if (!isJsonRecord(value)) return false;
	const timestamp = value['timestamp'];
	return (
		typeof value['event'] === 'string' &&
		(timestamp === undefined || typeof timestamp === 'number' || typeof timestamp === 'string') &&
		isOptionalString(value['email']) &&
		isOptionalString(value['sg_event_id']) &&
		isOptionalString(value['sg_message_id']) &&
		isOptionalString(value['reason']) &&
		isOptionalString(value['status']) &&
		isOptionalString(value['type']) &&
		isOptionalString(value['bounce_classification'])
	);
}

function hasRecipient(event: SendGridEvent): event is SendGridRecipientEvent {
	return typeof event.email === 'string' && event.email.length > 0;
}

function eventTime(event: SendGridEvent): Date {
	const seconds = Number(event.timestamp);
	return Number.isFinite(seconds) && seconds > 0 ? new Date(seconds * 1000) : new Date();
}

function bounceBucket(event: SendGridEvent): EmailBounceBucket {
	const reason = event.reason ?? '';
	const details = [reason, event.status ?? ''].filter((part) => part.length > 0).join(' ');
	const replyCode = SMTP_REPLY_CODE.exec(reason)?.[1];
	const bucket = classifyBounce(details, replyCode ? Number(replyCode) : null);
	if (bucket === 'other' && event.bounce_classification === 'Invalid Address') return 'no_such_user';
	return bucket;
}

function parsePublicKey(value: string): crypto.KeyObject | null {
	try {
		const trimmed = value.trim();
		if (trimmed.startsWith(PEM_PUBLIC_KEY_HEADER)) return crypto.createPublicKey(trimmed);
		return crypto.createPublicKey({key: Buffer.from(trimmed, 'base64'), format: 'der', type: 'spki'});
	} catch (error) {
		Logger.error({error}, 'SendGrid webhook public key could not be parsed');
		return null;
	}
}

export class SendGridWebhookService {
	private cachedKey: {text: string; key: crypto.KeyObject | null} | null = null;

	constructor(
		private readonly userRepository: ISendGridUserRepository,
		private readonly gatewayService: ISendGridGatewayService,
	) {}

	private publicKey(text: string): crypto.KeyObject | null {
		if (this.cachedKey?.text !== text) {
			this.cachedKey = {text, key: parsePublicKey(text)};
		}
		return this.cachedKey.key;
	}

	verifySignature(body: string, timestamp: string, signature: string, publicKey: crypto.KeyObject): boolean {
		try {
			return crypto.verify(
				'sha256',
				Buffer.from(timestamp + body, 'utf8'),
				{key: publicKey, dsaEncoding: 'der'},
				Buffer.from(signature, 'base64'),
			);
		} catch (error) {
			Logger.error({error}, 'Error verifying SendGrid webhook signature');
			return false;
		}
	}

	async handleWebhook(params: {
		body: string;
		timestamp?: string;
		signature?: string;
		publicKey?: string | null;
	}): Promise<{
		status: number;
		body: string | null;
	}> {
		const {body, timestamp, signature} = params;
		if (!params.publicKey) {
			Logger.error('SendGrid webhook public key is not configured');
			return {status: 503, body: 'SendGrid webhook public key not configured'};
		}
		const publicKey = this.publicKey(params.publicKey);
		if (!publicKey) {
			return {status: 503, body: 'SendGrid webhook public key is invalid'};
		}
		if (!timestamp || !signature) {
			Logger.warn('SendGrid webhook missing signature headers');
			return {status: 401, body: 'Missing signature headers'};
		}
		const timestampSeconds = Number(timestamp);
		if (
			!Number.isFinite(timestampSeconds) ||
			Math.abs(Date.now() / 1000 - timestampSeconds) > SENDGRID_WEBHOOK_TOLERANCE_SECONDS
		) {
			Logger.warn({timestamp}, 'SendGrid webhook timestamp outside tolerance');
			return {status: 401, body: 'Invalid timestamp'};
		}
		if (!this.verifySignature(body, timestamp, signature, publicKey)) {
			Logger.warn('SendGrid webhook signature verification failed');
			return {status: 401, body: 'Invalid signature'};
		}
		let parsed: unknown;
		try {
			parsed = parseJsonUnknown(body);
		} catch {
			parsed = null;
		}
		if (!Array.isArray(parsed)) {
			Logger.error({body: body.slice(0, 1000)}, 'Failed to parse SendGrid webhook JSON body');
			return {status: 400, body: 'Invalid JSON'};
		}
		for (const item of parsed) {
			if (!isSendGridEvent(item)) {
				sendgridEventsTotal.inc('event="invalid",bucket="none",action="none"');
				Logger.warn('SendGrid webhook event has an unexpected shape; skipping it');
				continue;
			}
			await this.processEvent(item);
		}
		return {status: 200, body: null};
	}

	async processEvent(event: SendGridEvent): Promise<void> {
		if (!hasRecipient(event)) {
			this.countIgnored(event);
			return;
		}
		switch (event.event) {
			case 'bounce':
				if (event.type === 'blocked') {
					this.handleBlocked(event);
				} else {
					await this.handleBounce(event);
				}
				return;
			case 'dropped':
				await this.handleDropped(event);
				return;
			case 'spamreport':
				await this.handleSpamReport(event);
				return;
			default:
				this.countIgnored(event);
		}
	}

	private countIgnored(event: SendGridEvent): void {
		const label = COUNTED_EVENTS.has(event.event) ? event.event : 'other';
		sendgridEventsTotal.inc(`event="${label}",bucket="none",action="none"`);
		Logger.debug({eventType: event.event}, 'SendGrid event received (ignored)');
	}

	private handleBlocked(event: SendGridRecipientEvent): void {
		const bucket = bounceBucket(event);
		sendgridEventsTotal.inc(`event="blocked",bucket="${bucket}",action="none"`);
		Logger.info(
			{
				domain: extractEmailDomain(event.email),
				details: redactEmailAddresses(event.reason ?? ''),
				status: event.status,
				classification: event.bounce_classification,
				bucket,
				eventId: event.sg_event_id,
			},
			'SendGrid blocked bounce received',
		);
	}

	private async handleSpamReport(event: SendGridRecipientEvent): Promise<void> {
		sendgridEventsTotal.inc('event="spamreport",bucket="complaint",action="none"');
		Logger.warn(
			{domain: extractEmailDomain(event.email), eventId: event.sg_event_id},
			'SendGrid spam complaint received',
		);
		const user = await this.userRepository.findByEmail(event.email);
		if (!user) return;
		emitProductEvent('email.bounced', {address: event.email, bucket: 'complaint', permanent: false});
	}

	private async handleBounce(event: SendGridRecipientEvent): Promise<void> {
		const details = redactEmailAddresses(event.reason ?? '');
		const bucket = bounceBucket(event);
		const logFields = {
			domain: extractEmailDomain(event.email),
			details,
			status: event.status,
			classification: event.bounce_classification,
			bucket,
			eventId: event.sg_event_id,
		};
		if (!isPermanentAddressError(bucket)) {
			sendgridEventsTotal.inc(`event="bounce",bucket="${bucket}",action="none"`);
			Logger.info(logFields, 'SendGrid bounce is not an address error; leaving the address as is');
			return;
		}
		Logger.warn(logFields, 'Processing SendGrid bounce - marking email as invalid');
		await this.markBounced(event, 'bounce', bucket, details);
	}

	private async handleDropped(event: SendGridRecipientEvent): Promise<void> {
		const reason = event.reason ?? '';
		const logFields = {domain: extractEmailDomain(event.email), reason, eventId: event.sg_event_id};
		if (!ADDRESS_DROP_REASONS.has(reason)) {
			sendgridEventsTotal.inc('event="dropped",bucket="none",action="none"');
			Logger.info(logFields, 'SendGrid dropped a message for a reason that is not about the address');
			return;
		}
		Logger.warn(logFields, 'SendGrid dropped a message to a suppressed address - marking email as invalid');
		await this.markBounced(event, 'dropped', 'suppressed', reason);
	}

	private async markBounced(
		event: SendGridRecipientEvent,
		eventLabel: string,
		bucket: EmailBounceBucket,
		details: string,
	): Promise<void> {
		const user = await this.userRepository.findByEmail(event.email);
		if (!user) {
			sendgridEventsTotal.inc(`event="${eventLabel}",bucket="${bucket}",action="no_user"`);
			Logger.warn({bucket}, 'User not found for bounced email');
			return;
		}
		emitProductEvent('email.bounced', {address: event.email, bucket, permanent: true});
		if (user.emailBounced) {
			sendgridEventsTotal.inc(`event="${eventLabel}",bucket="${bucket}",action="already_flagged"`);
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
				email_bounced_provider: 'sendgrid',
				email_bounced_details: bounceDetailsForStorage(details),
				email_delivered_after_bounce_at: null,
			},
			user.toRow(),
		);
		sendgridEventsTotal.inc(`event="${eventLabel}",bucket="${bucket}",action="flagged"`);
		Logger.info({userId: user.id, bucket, details}, 'User email marked as bounced');
		if (updatedUser) {
			await dispatchUserUpdate(this.gatewayService, updatedUser);
		}
	}
}
