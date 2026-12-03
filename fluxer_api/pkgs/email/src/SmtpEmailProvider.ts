// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveSmtpTlsMode, type SmtpTlsMode, SmtpTlsModes} from '@fluxer/constants/src/SmtpConstants';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import {createLogger} from '@fluxer/logger/src/Logger';
import type {
	EmailFailureScope,
	EmailMessage,
	EmailRelay,
	EmailSendResult,
	IEmailProvider,
} from '@pkgs/email/src/EmailProviderTypes';
import nodemailer, {type Transporter} from 'nodemailer';

const logger = createLogger('@pkgs/email/src/SmtpEmailProvider');

const emailSendsTotal = registerCounter(
	'fluxer_api_email_sends_total',
	'Emails handed to an SMTP relay, by relay host, relay role, template, outcome, whether a failure is the address or the relay, SMTP reply code and transport error code',
);

const RECIPIENT_REPLY_CODES: ReadonlySet<string> = new Set(['501', '550', '551', '553', '555']);

const DEFAULT_CONNECTION_TIMEOUT_MS = 10_000;
const DEFAULT_GREETING_TIMEOUT_MS = 10_000;
const DEFAULT_SOCKET_TIMEOUT_MS = 30_000;

const EMAIL_ADDRESS_PATTERN = /[^\s<>"'()[\],;:@]+@[^\s<>"'()[\],;:@]+/g;

export function redactEmailAddresses(text: string): string {
	return text.replace(EMAIL_ADDRESS_PATTERN, '<address>');
}

function classifySmtpFailure(replyCode: string, errorCode: string, command: string): EmailFailureScope {
	if (command === 'RCPT TO' && RECIPIENT_REPLY_CODES.has(replyCode)) return 'recipient';
	if (command === 'API' && replyCode === 'none' && errorCode === 'EENVELOPE') return 'recipient';
	return 'relay';
}

function smtpReplyCode(value: unknown): string {
	const code = typeof value === 'number' ? value : Number.parseInt(String(value ?? '').slice(0, 3), 10);
	return Number.isInteger(code) && code >= 200 && code < 600 ? String(code) : 'none';
}

function transportErrorCode(value: unknown): string {
	return typeof value === 'string' && /^[A-Z][A-Z_]{0,31}$/.test(value) ? value : 'other';
}

interface SmtpEmailConfig {
	host: string;
	port: number;
	username: string;
	password: string;
	tlsMode?: SmtpTlsMode | null;
	headers?: Record<string, string>;
	connectionTimeoutMs?: number;
	greetingTimeoutMs?: number;
	socketTimeoutMs?: number;
	relay?: EmailRelay;
}

export class SmtpEmailProvider implements IEmailProvider {
	private readonly transporter: Transporter;
	private readonly host: string;
	private readonly port: number;
	private readonly tlsMode: SmtpTlsMode;
	private readonly relay: EmailRelay;
	private readonly headers: Record<string, {prepared: true; value: string}> | undefined;

	constructor(config: SmtpEmailConfig) {
		this.host = config.host;
		this.port = config.port;
		this.tlsMode = resolveSmtpTlsMode(config.tlsMode, config.port);
		this.relay = config.relay ?? 'primary';
		this.headers = config.headers
			? Object.fromEntries(
					Object.entries(config.headers).map(([name, value]) => [name, {prepared: true as const, value}]),
				)
			: undefined;
		this.transporter = nodemailer.createTransport({
			host: config.host,
			port: config.port,
			secure: this.tlsMode === SmtpTlsModes.IMPLICIT,
			requireTLS: this.tlsMode === SmtpTlsModes.STARTTLS,
			ignoreTLS: this.tlsMode === SmtpTlsModes.NONE,
			...(config.username || config.password ? {auth: {user: config.username, pass: config.password}} : {}),
			connectionTimeout: config.connectionTimeoutMs ?? DEFAULT_CONNECTION_TIMEOUT_MS,
			greetingTimeout: config.greetingTimeoutMs ?? DEFAULT_GREETING_TIMEOUT_MS,
			socketTimeout: config.socketTimeoutMs ?? DEFAULT_SOCKET_TIMEOUT_MS,
		});
	}

	async close(): Promise<void> {
		this.transporter.close();
	}

	async verify(): Promise<boolean> {
		await this.transporter.verify();
		return true;
	}

	async sendEmail(message: EmailMessage): Promise<EmailSendResult> {
		const templateKey = message.templateKey ?? 'none';
		try {
			const response = await this.deliver(message);
			const replyCode = smtpReplyCode(response);
			this.recordSend(templateKey, 'none', replyCode, 'none');
			logger.debug({templateKey, host: this.host, relay: this.relay}, 'Email sent via SMTP');
			return {ok: true, replyCode, relay: this.relay};
		} catch (error) {
			const {
				responseCode,
				code,
				command,
				response,
				message: errorMessage,
			} = (error ?? {}) as {
				responseCode?: unknown;
				code?: unknown;
				command?: unknown;
				response?: unknown;
				message?: unknown;
			};
			const replyCode = smtpReplyCode(responseCode);
			const errorCode = transportErrorCode(code);
			const smtpCommand = typeof command === 'string' ? command : 'none';
			const scope = classifySmtpFailure(replyCode, errorCode, smtpCommand);
			this.recordSend(templateKey, scope, replyCode, errorCode);
			logger.error(
				{
					templateKey,
					host: this.host,
					port: this.port,
					tlsMode: this.tlsMode,
					relay: this.relay,
					replyCode,
					errorCode,
					command: smtpCommand,
					scope,
					reply: redactEmailAddresses(String(response ?? errorMessage ?? '')),
				},
				'SMTP send failed',
			);
			return {ok: false, replyCode, errorCode, scope, relay: this.relay};
		}
	}

	private recordSend(
		templateKey: string,
		scope: EmailFailureScope | 'none',
		replyCode: string,
		errorCode: string,
	): void {
		const outcome = scope === 'none' ? 'sent' : 'failed';
		const replyClass = replyCode === 'none' ? 'none' : `${replyCode[0]}xx`;
		emailSendsTotal.inc(
			`host="${this.host}",relay="${this.relay}",template="${templateKey}",outcome="${outcome}",scope="${scope}",reply_class="${replyClass}",reply_code="${replyCode}",error="${errorCode}"`,
		);
	}

	async sendTestEmail(message: EmailMessage): Promise<string> {
		return await this.deliver(message);
	}

	private async deliver(message: EmailMessage): Promise<string> {
		const headers = {
			...this.headers,
			...message.headers,
		};
		const info: {response?: unknown} = await this.transporter.sendMail({
			to: message.to,
			from: `${message.from.name} <${message.from.email}>`,
			...(message.replyTo ? {replyTo: message.replyTo} : {}),
			subject: message.subject,
			text: message.text,
			...(message.html ? {html: message.html} : {}),
			...(Object.keys(headers).length > 0 ? {headers} : {}),
			...(message.attachments?.length
				? {
						attachments: message.attachments.map((attachment) => ({
							filename: attachment.filename,
							content: Buffer.from(attachment.content),
							contentType: attachment.contentType,
						})),
					}
				: {}),
		});
		return typeof info?.response === 'string' ? info.response : '';
	}
}
