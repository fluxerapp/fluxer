// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {type AdminReportService, supportOfferedFits} from '@app/api/admin/services/AdminReportService';
import {isWellbeingConcern} from '@app/api/admin/services/ReporterResolutionNotifier';
import {
	countryFromLocale,
	emergencyNumberFor,
	type HelplineMatch,
	helplinesFor,
	LISTED_COUNTRIES,
	type SupportRecipient,
} from '@app/api/admin/support/SupportDirectory';
import {helplineHoursText, renderSupportResourcesDm} from '@app/api/admin/support/SupportResourcesMessage';
import {SUPPORT_RESOURCES_SENT_TTL_SECONDS, supportResourcesSentKey} from '@app/api/admin/support/SupportResourcesSent';
import {createReportID, type ReportID, type UserID} from '@app/api/BrandedTypes';
import {isSyntheticUserId} from '@app/api/constants/Core';
import {getInstanceProductName} from '@app/api/instance/ProductName';
import {Logger} from '@app/api/Logger';
import {hasAdminACL, requireGrantedAdminACLs} from '@app/api/middleware/AdminMiddleware';
import type {AuthSession} from '@app/api/models/AuthSession';
import type {User} from '@app/api/models/User';
import {findReportReason} from '@app/api/report/flows/ReportReasonCatalog';
import {type IARSubmission, ReportStatus} from '@app/api/report/ReportModels';
import type {ReportRepository} from '@app/api/report/ReportRepository';
import type {IReportSearchService} from '@app/api/search/IReportSearchService';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {calculateAge} from '@app/api/utils/AgeUtils';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {AllLocales, type LocaleCode} from '@fluxer/constants/src/Locales';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {SupportResourcesBlockedError} from '@fluxer/errors/src/domains/admin/SupportResourcesBlockedError';
import {SupportResourcesSendFailedError} from '@fluxer/errors/src/domains/admin/SupportResourcesSendFailedError';
import {ConflictError} from '@fluxer/errors/src/domains/core/ConflictError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import type {
	SendSupportResourcesRequest,
	SendSupportResourcesResponse,
	SupportCountrySource,
	SupportResourcesBlockedReason,
	SupportResourcesQuery,
	SupportResourcesReason,
	SupportResourcesResponse,
	SupportTopic,
} from '@fluxer/schema/src/domains/admin/AdminSupportSchemas';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import {getTranslatedEmailTemplateLocale} from '@pkgs/email/src/email_i18n/EmailI18n';
import {seconds} from 'itty-time';

const SUPPORT_RESOURCES_SENT_ACTION = 'user.support_resources_sent';

const SEND_LOCK_TTL_SECONDS = seconds('1 minute');
const OPEN_REPORT_LIMIT = 25;
const PANEL_LOCALE = 'en-GB';

export type CountryLookup = (ip: string) => Promise<string | null>;

export interface DetectedCountry {
	country: string | null;
	source: Exclude<SupportCountrySource, 'staff'>;
}

interface SupportResourcesDeps {
	users: Pick<UserRepository, 'findUnique' | 'listAuthSessions'>;
	reports: Pick<ReportRepository, 'getReport'>;
	reportSearch: () => IReportSearchService | null;
	adminReports: Pick<AdminReportService, 'resolveReports'>;
	audit: Pick<AdminAuditService, 'createAuditLog'>;
	cache: Pick<ICacheService, 'acquireLock' | 'releaseLock'> & {
		get(key: string): Promise<string | null>;
		set(key: string, value: string, ttlSeconds: number): Promise<void>;
	};
	sendDm: (recipientId: UserID, content: string) => Promise<boolean>;
	systemDmsHidden: () => Promise<boolean>;
	countryOf: CountryLookup;
}

interface StaffContext {
	adminUserId: UserID;
	acls: ReadonlySet<string>;
	auditLogReason: string | null;
}

interface MessageOptions {
	topic: SupportTopic;
	reason: SupportResourcesReason;
	language: LocaleCode;
	helplines: ReadonlyArray<HelplineMatch>;
	emergencyNumber: string | null;
}

export async function detectCountry(
	user: Pick<User, 'lastActiveIp' | 'locale'>,
	sessions: ReadonlyArray<Pick<AuthSession, 'clientIp' | 'approximateLastUsedAt'>>,
	lookup: CountryLookup,
): Promise<DetectedCountry> {
	if (user.lastActiveIp) {
		const country = await lookup(user.lastActiveIp);
		if (country) return {country, source: 'last_sign_in_ip'};
	}
	const newestFirst = sessions
		.filter((session): session is typeof session & {clientIp: string} => session.clientIp !== null)
		.sort((left, right) => right.approximateLastUsedAt.getTime() - left.approximateLastUsedAt.getTime());
	for (const session of newestFirst) {
		const country = await lookup(session.clientIp);
		if (country) return {country, source: 'session_ip'};
	}
	return languageCountry(user);
}

export function countrySourceFor(
	country: string | null,
	detected: {country: string | null; source: SupportCountrySource},
): SupportCountrySource {
	return country === detected.country ? detected.source : 'staff';
}

function languageCountry(user: Pick<User, 'locale'>): DetectedCountry {
	const fromLanguage = countryFromLocale(user.locale);
	return fromLanguage ? {country: fromLanguage, source: 'language'} : {country: null, source: 'unknown'};
}

export function supportRecipientFor(
	user: Pick<User, 'dateOfBirth'>,
	topic: SupportTopic,
	acls: ReadonlySet<string>,
): SupportRecipient {
	if (topic === 'child_exploitation') return 'young_person';
	if (!hasAdminACL(acls, AdminACLs.USER_VIEW_DOB) || user.dateOfBirth === null) return 'adult';
	return calculateAge(user.dateOfBirth) < 18 ? 'young_person' : 'adult';
}

export function hashSupportMessage(content: string): string {
	return createHash('sha256').update(content).digest('hex');
}

function normalizeLineEndings(content: string): string {
	return content.replace(/\r\n?/g, '\n');
}

function accountLanguage(user: Pick<User, 'locale'>): LocaleCode {
	return AllLocales.find((locale) => locale === user.locale) ?? 'en-US';
}

function isOpenReportAbout(report: IARSubmission | null, userId: UserID): report is IARSubmission {
	return (
		report !== null &&
		report.status === ReportStatus.PENDING &&
		supportOfferedFits(report) &&
		report.reportedUserId === userId
	);
}

function refuse(path: string, code: (typeof ValidationErrorCodes)[keyof typeof ValidationErrorCodes]): never {
	throw InputValidationError.fromCode(path, code);
}

function chosenCountry(override: SupportResourcesQuery['country'], detected: DetectedCountry): string | null {
	if (override === undefined) return detected.country;
	return override === 'unknown' ? null : override;
}

function helplineOpening(
	hours: HelplineMatch['hours'],
): Pick<SupportResourcesResponse['helplines'][number], 'open' | 'hours'> {
	if (hours === null) return {open: null, hours: null};
	if (hours === 'always') return {open: 'always', hours: null};
	return {open: 'scheduled', hours: helplineHoursText(hours, PANEL_LOCALE, getInstanceProductName())};
}

function helplineResponse(helpline: HelplineMatch): SupportResourcesResponse['helplines'][number] {
	return {
		id: helpline.id,
		name: helpline.name,
		languages: [...helpline.languages],
		phone: helpline.phone,
		sms: helpline.sms,
		chat_url: helpline.chat_url,
		web_url: helpline.web_url,
		...helplineOpening(helpline.hours),
		audience: helpline.audience,
		fallback: helpline.fallback,
	};
}

export class SupportResourcesService {
	constructor(private readonly deps: SupportResourcesDeps) {}

	async view(
		userId: UserID,
		query: SupportResourcesQuery,
		acls: ReadonlySet<string>,
	): Promise<SupportResourcesResponse> {
		const user = await this.loadUser(userId);
		const detected = await this.detect(user, acls);
		const country = chosenCountry(query.country, detected);
		const language = query.language ?? accountLanguage(user);
		const helplines = helplinesFor(country, query.topic, supportRecipientFor(user, query.topic, acls));
		const chosen = query.helpline_ids === undefined ? null : new Set(query.helpline_ids ?? []);
		const selected = chosen === null ? helplines : helplines.filter((helpline) => chosen.has(helpline.id));
		const options: MessageOptions = {
			topic: query.topic,
			reason: query.reason,
			language,
			helplines: selected,
			emergencyNumber: emergencyNumberFor(country, query.topic),
		};
		const content = this.render(user, options, language);
		const translated = getTranslatedEmailTemplateLocale('support_resources_dm', language);
		const blockedReason = (await this.blockedReason(user)) ?? (selected.length === 0 ? 'no_helplines' : null);
		const [lastSentAt, openReports] = await Promise.all([this.lastSentAt(user.id), this.openReports(user.id, acls)]);
		return {
			user: {
				id: user.id.toString(),
				username: user.username,
				locale: user.locale,
				deleted: (user.flags & UserFlags.DELETED) !== 0n,
				bot: user.isBot,
			},
			detected_country: detected,
			country,
			topic: query.topic,
			reason: query.reason,
			language,
			helplines: helplines.map(helplineResponse),
			selected_helpline_ids: selected.map((helpline) => helpline.id),
			listed_countries: [...LISTED_COUNTRIES],
			emergency_number: options.emergencyNumber,
			content,
			content_en: translated === null || translated.startsWith('en') ? null : this.render(user, options, PANEL_LOCALE),
			can_send: blockedReason === null,
			blocked_reason: blockedReason,
			last_sent_at: lastSentAt?.toISOString() ?? null,
			open_reports: openReports,
		};
	}

	async send(
		userId: UserID,
		body: SendSupportResourcesRequest,
		staff: StaffContext,
	): Promise<SendSupportResourcesResponse> {
		const reportIds = [...new Set(body.resolve_report_ids)].map(createReportID);
		if (reportIds.length > 0) {
			requireGrantedAdminACLs(staff.acls, [AdminACLs.REPORT_RESOLVE]);
		}
		const user = await this.loadUser(userId);
		if ((await this.blockedReason(user)) !== null) {
			throw new SupportResourcesBlockedError();
		}
		if (body.reason === 'concern' && reportIds.length === 0 && body.message_id === undefined) {
			refuse('reason', ValidationErrorCodes.SUPPORT_RESOURCES_REASON_INVALID);
		}
		const fitting = helplinesFor(body.country, body.topic, supportRecipientFor(user, body.topic, staff.acls));
		const chosen = new Set(body.helpline_ids);
		const fittingIds = new Set(fitting.map((helpline) => helpline.id));
		if (chosen.size === 0 || [...chosen].some((id) => !fittingIds.has(id))) {
			refuse('helpline_ids', ValidationErrorCodes.SUPPORT_RESOURCES_HELPLINE_INVALID);
		}
		for (const reportId of reportIds) {
			if (!isOpenReportAbout(await this.deps.reports.getReport(reportId), user.id)) {
				refuse('resolve_report_ids', ValidationErrorCodes.SUPPORT_RESOURCES_REPORT_INVALID);
			}
		}
		const countrySource = countrySourceFor(body.country, await this.detect(user, staff.acls));
		return this.withSendLock(user.id, async () => {
			const resendWithinDay = (await this.lastSentAt(user.id)) !== null;
			const content = normalizeLineEndings(body.content);
			const contentHash = hashSupportMessage(content);
			const built = this.build(user, {
				topic: body.topic,
				reason: body.reason,
				language: body.language,
				helplines: fitting.filter((helpline) => chosen.has(helpline.id)),
				emergencyNumber: emergencyNumberFor(body.country, body.topic),
			});
			if (!(await this.deps.sendDm(user.id, content))) {
				throw new SupportResourcesSendFailedError();
			}
			await this.markSent(user.id);
			await this.recordSend({
				adminUserId: staff.adminUserId,
				targetType: 'user',
				targetId: user.id,
				action: SUPPORT_RESOURCES_SENT_ACTION,
				auditLogReason: staff.auditLogReason,
				metadata: new Map([
					['topic', body.topic],
					['reason', body.reason],
					['country', body.country ?? 'unknown'],
					['country_source', countrySource],
					['language', body.language],
					['helpline_ids', [...chosen].join(',')],
					['report_ids', reportIds.join(',')],
					...(body.message_id === undefined ? [] : [['message_id', body.message_id.toString()] as [string, string]]),
					['content_length', content.length.toString()],
					['content_sha256', contentHash],
					['edited', built === content ? 'false' : 'true'],
					['resend_within_day', resendWithinDay ? 'true' : 'false'],
				]),
			});
			return {sent: true, ...(await this.resolveReports(reportIds, staff))};
		});
	}

	private async recordSend(entry: Parameters<AdminAuditService['createAuditLog']>[0]): Promise<void> {
		try {
			await this.deps.audit.createAuditLog(entry);
		} catch (error) {
			Logger.error(
				{
					error,
					adminUserId: entry.adminUserId.toString(),
					targetId: entry.targetId.toString(),
					action: entry.action,
					auditLogReason: entry.auditLogReason,
					metadata: Object.fromEntries(entry.metadata ?? []),
				},
				'Failed to write the audit entry of a sent support message',
			);
		}
	}

	private async loadUser(userId: UserID): Promise<User> {
		const user = await this.deps.users.findUnique(userId);
		if (!user) {
			throw new UnknownUserError();
		}
		return user;
	}

	private async detect(user: User, acls: ReadonlySet<string>): Promise<DetectedCountry> {
		return hasAdminACL(acls, AdminACLs.USER_VIEW_IP)
			? detectCountry(user, await this.listSessions(user), this.deps.countryOf)
			: languageCountry(user);
	}

	private async listSessions(user: User): Promise<Array<AuthSession>> {
		try {
			return await this.deps.users.listAuthSessions(user.id);
		} catch (error) {
			Logger.warn({error, userId: user.id.toString()}, 'Failed to list the auth sessions of a user');
			return [];
		}
	}

	private async blockedReason(user: User): Promise<SupportResourcesBlockedReason | null> {
		if (user.isSystem || isSyntheticUserId(user.id)) return 'system_user';
		if ((user.flags & UserFlags.DELETED) !== 0n) return 'user_deleted';
		if (user.isBot) return 'bot';
		if (await this.deps.systemDmsHidden()) return 'system_dms_hidden';
		return null;
	}

	private build(user: User, options: MessageOptions, locale: string = options.language): string | null {
		return renderSupportResourcesDm({
			locale,
			username: user.username,
			topic: options.topic,
			reason: options.reason,
			helplines: options.helplines,
			emergencyNumber: options.emergencyNumber,
			productName: getInstanceProductName(),
		});
	}

	private render(user: User, options: MessageOptions, locale: string): string {
		const content = this.build(user, options, locale);
		if (content === null) {
			throw new Error(`The support resources message failed to render in ${locale}`);
		}
		return content;
	}

	private async lastSentAt(userId: UserID): Promise<Date | null> {
		const sentAt = await this.deps.cache.get(supportResourcesSentKey(userId));
		return sentAt === null ? null : new Date(sentAt);
	}

	private async markSent(userId: UserID): Promise<void> {
		try {
			await this.deps.cache.set(
				supportResourcesSentKey(userId),
				new Date().toISOString(),
				SUPPORT_RESOURCES_SENT_TTL_SECONDS,
			);
		} catch (error) {
			Logger.warn({error, userId: userId.toString()}, 'Failed to record the time of a support message');
		}
	}

	private async openReports(
		userId: UserID,
		acls: ReadonlySet<string>,
	): Promise<SupportResourcesResponse['open_reports']> {
		const search = this.deps.reportSearch();
		if (!hasAdminACL(acls, AdminACLs.REPORT_VIEW) || !search) {
			return null;
		}
		const {hits} = await search.searchReports(
			'',
			{reportedUserId: userId.toString(), status: ReportStatus.PENDING, sortBy: 'reportedAt', sortOrder: 'desc'},
			{limit: OPEN_REPORT_LIMIT, offset: 0},
		);
		const reports = await Promise.all(hits.map((hit) => this.deps.reports.getReport(createReportID(BigInt(hit.id)))));
		return reports
			.filter((report) => isOpenReportAbout(report, userId))
			.map((report) => ({
				report_id: report.reportId.toString(),
				reason: report.reason,
				reason_label: report.reason ? (findReportReason(report.reason)?.label ?? report.reason) : null,
				reported_at: report.reportedAt.toISOString(),
				wellbeing: isWellbeingConcern(report),
			}));
	}

	private async resolveReports(
		reportIds: Array<ReportID>,
		staff: StaffContext,
	): Promise<Omit<SendSupportResourcesResponse, 'sent'>> {
		if (reportIds.length === 0) {
			return {resolved_report_ids: [], failed_report_ids: []};
		}
		try {
			const {results} = await this.deps.adminReports.resolveReports(reportIds, {
				adminUserId: staff.adminUserId,
				acls: staff.acls,
				publicComment: null,
				auditLogReason: staff.auditLogReason,
				notifyReporter: true,
				resolution: 'no_violation',
				outcome: 'support_offered',
			});
			return {
				resolved_report_ids: results.filter((entry) => entry.result === 'resolved').map((entry) => entry.report_id),
				failed_report_ids: results.filter((entry) => entry.result !== 'resolved').map((entry) => entry.report_id),
			};
		} catch (error) {
			Logger.warn({error, reportIds: reportIds.map(String)}, 'Failed to close reports after a support message');
			return {resolved_report_ids: [], failed_report_ids: reportIds.map(String)};
		}
	}

	private async withSendLock<T>(userId: UserID, action: () => Promise<T>): Promise<T> {
		const key = `support_resources:send_lock:${userId}`;
		const token = await this.deps.cache.acquireLock(key, SEND_LOCK_TTL_SECONDS);
		if (!token) {
			throw new ConflictError({
				code: APIErrorCodes.CONFLICT,
				message: 'Another support message to this account is being sent',
			});
		}
		try {
			return await action();
		} finally {
			await this.deps.cache.releaseLock(key, token);
		}
	}
}
