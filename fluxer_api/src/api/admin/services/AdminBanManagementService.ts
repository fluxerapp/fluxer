// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import {
	type AdminRepository,
	type BannedIpEntry,
	type SourceBlocklistType,
	STAFF_BLOCKLIST_SOURCE,
} from '@app/api/admin/AdminRepository';
import {emailBanAuditMetadata} from '@app/api/admin/BannedEmailHash';
import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {isIpBanExempt} from '@app/api/ban/IpBanExemptions';
import {
	deleteIpBlockExemptEmail,
	findIpBlockExemptEmail,
	IP_BLOCK_EXEMPT_EMAILS_REFRESH_CHANNEL,
	ipBlockExemptEmailCache,
	loadIpBlockExemptEmails,
	writeIpBlockExemptEmail,
} from '@app/api/ban/IpBlockExemptEmails';
import {
	BANNED_AVATAR_HASHES_REFRESH_CHANNEL,
	BANNED_FILE_SHAS_REFRESH_CHANNEL,
	BANNED_PHRASES_REFRESH_CHANNEL,
	BANNED_PROFILE_SUBSTRINGS_REFRESH_CHANNEL,
	BANNED_URL_DOMAINS_REFRESH_CHANNEL,
	BANNED_URLS_REFRESH_CHANNEL,
	ContentBlocklistCategory,
	ContentBlocklistSeverity,
} from '@app/api/constants/ContentModeration';
import {IP_BAN_REFRESH_CHANNEL} from '@app/api/constants/IpBan';
import type {BannedProfileSubstringScope} from '@app/api/database/types/AdminArchiveTypes';
import {stripAnimationPrefix} from '@app/api/infrastructure/AssetEntitlementUtils';
import {emitAdminAction} from '@app/api/infrastructure/events/DomainEvents';
import {bannedAvatarHashCache} from '@app/api/middleware/BannedAvatarHashCache';
import {fileShaCache} from '@app/api/middleware/FileShaCache';
import {ipBanCache} from '@app/api/middleware/IpBanMiddleware';
import {phraseBlocklistCache} from '@app/api/middleware/PhraseBlocklistCache';
import {profileSubstringBlocklistCache} from '@app/api/middleware/ProfileSubstringBlocklistCache';
import {urlBlocklistCache} from '@app/api/middleware/UrlBlocklistCache';
import type {User} from '@app/api/models/User';
import {parseIpBanEntry} from '@app/api/utils/IpRangeUtils';
import {canonicalizeStoredPhrase} from '@app/api/utils/PhraseBlocklistNormalization';
import {compareText} from '@app/api/utils/StringComparison';
import {parseUrlDomainEntry} from '@app/api/utils/UrlHostRules';
import {canonicalizeUrl} from '@app/api/utils/UrlNormalizer';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {toIsoOrNull} from '@fluxer/date_utils/src/DateSerialization';
import {BadRequestError} from '@fluxer/errors/src/domains/core/BadRequestError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {NotFoundError} from '@fluxer/errors/src/domains/core/NotFoundError';
import {ResourceLockedError} from '@fluxer/errors/src/domains/core/ResourceLockedError';
import {IpBanLinkedToDecisionError} from '@fluxer/errors/src/domains/moderation/IpBanLinkedToDecisionError';
import type {AdminBlocklistListType} from '@fluxer/schema/src/domains/admin/AdminBlocklistSchemas';
import {
	BanEmailRequest,
	BanIpRequest,
	IP_BAN_MAX_HOURS,
	TrustedEmailDomainType,
} from '@fluxer/schema/src/domains/admin/AdminSchemas';
import type {ZodType} from 'zod';

interface AdminBanManagementServiceDeps {
	apiContext: ApiContext;
	adminRepository: AdminRepository;
	auditService: AdminAuditService;
}

interface AdminBlocklistEntry {
	list_type: AdminBlocklistListType;
	value: string;
	scope: string | null;
	category: string | null;
	severity: number | null;
	source_url: string | null;
	notes: string | null;
	content_type: string | null;
	match_subdomains: boolean | null;
	reason: string | null;
	expires_at: string | null;
	created_at: string | null;
	created_by_user_id: string | null;
	source: string;
}

const SOURCE_BLOCKLIST_TYPES: ReadonlySet<AdminBlocklistListType> = new Set<SourceBlocklistType>([
	'ip',
	'email',
	'trusted-email-domain',
]);

export function isSourceBlocklistType(listType: AdminBlocklistListType): listType is SourceBlocklistType {
	return SOURCE_BLOCKLIST_TYPES.has(listType);
}

export interface BlocklistSourceReplaceResult {
	added: number;
	removed: number;
	kept: number;
	skipped: number;
	reloaded: boolean;
}

const BLOCKLIST_WRITE_LOCK_TTL_SECONDS = 60;
const BLOCKLIST_WRITE_LOCK_WAIT_MS = 15_000;
const BLOCKLIST_WRITE_LOCK_RETRY_MS = 50;

const SOURCE_VALUE_SCHEMAS: Record<SourceBlocklistType, ZodType<string>> = {
	ip: BanIpRequest.shape.ip,
	email: BanEmailRequest.shape.email,
	'trusted-email-domain': TrustedEmailDomainType,
};

function canonicalSourceValue(listType: SourceBlocklistType, value: string): string {
	switch (listType) {
		case 'ip':
			return parseIpBanEntry(value)?.canonical ?? value;
		case 'email':
		case 'trusted-email-domain':
			return value.toLowerCase();
	}
}

async function canonicalSourceValues(
	listType: SourceBlocklistType,
	values: ReadonlyArray<string>,
): Promise<Array<string>> {
	const canonical = new Set<string>();
	for (const [index, value] of values.entries()) {
		const result = await SOURCE_VALUE_SCHEMAS[listType].safeParseAsync(value);
		if (!result.success) {
			throw InputValidationError.create(`entries.${index}`, result.error.issues[0]?.message ?? 'Invalid value');
		}
		canonical.add(canonicalSourceValue(listType, result.data));
	}
	return [...canonical];
}

interface AdminBlocklistEntryPage {
	items: Array<AdminBlocklistEntry>;
	has_more: boolean;
	next_after: string | null;
}

function createBlocklistEntry(
	listType: AdminBlocklistListType,
	value: string,
	overrides: Partial<Omit<AdminBlocklistEntry, 'list_type' | 'value'>> = {},
): AdminBlocklistEntry {
	return {
		list_type: listType,
		value,
		scope: null,
		category: null,
		severity: null,
		source_url: null,
		notes: null,
		content_type: null,
		match_subdomains: null,
		reason: null,
		expires_at: null,
		created_at: null,
		created_by_user_id: null,
		source: STAFF_BLOCKLIST_SOURCE,
		...overrides,
	};
}

function toSnowflakeString(value: bigint | null | undefined): string | null {
	return value == null ? null : value.toString();
}

function normalizeAvatarHashes(hashes: Array<string>): Array<string> {
	return Array.from(new Set(hashes.map((hash) => stripAnimationPrefix(hash.toLowerCase()))));
}

function hostFromUrlOrHostname(value: string): string | null {
	const trimmed = value.trim();
	if (!/^https?:\/\//i.test(trimmed)) return trimmed;
	try {
		return new URL(trimmed).hostname;
	} catch {
		return null;
	}
}

function withReasonMetadata(entries: Array<[string, string]>, reason: string | undefined): Map<string, string> {
	if (!reason) {
		return new Map(entries);
	}
	const reasonEntry: [string, string] = ['reason', reason];
	return new Map([...entries, reasonEntry]);
}

export class AdminBanManagementService {
	constructor(private readonly deps: AdminBanManagementServiceDeps) {}

	async banIp(
		data: {
			ip: string;
			duration_hours?: number;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository, auditService} = this.deps;
		if (isIpBanExempt(data.ip)) {
			await auditService.createAuditLog({
				adminUserId,
				targetType: 'ip',
				targetId: BigInt(0),
				action: 'ban_ip_skipped_exempt',
				auditLogReason,
				metadata: new Map([['ip', data.ip]]),
			});
			throw new BadRequestError({
				code: APIErrorCodes.IP_BAN_DECLINED,
				message: 'This IP address is on the instance exemption list',
			});
		}
		const durationHours = Math.min(data.duration_hours || IP_BAN_MAX_HOURS, IP_BAN_MAX_HOURS);
		const ttlSeconds = durationHours * 3600;
		const metadata = new Map([
			['ip', data.ip],
			['duration_hours', durationHours.toString()],
			['expires_at', new Date(Date.now() + ttlSeconds * 1000).toISOString()],
		]);
		await this.withBlocklistWriteLock('ip', async () => {
			await this.assertIpBanNotLinked(data.ip);
			await adminRepository.banIp(data.ip, ttlSeconds);
		});
		await this.refreshIpBans();
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'ip',
			action: 'ban_ip',
			auditLogReason,
			metadata,
		});
		emitAdminAction(adminUserId, 0n, 'ban_ip', {targetType: 'ip', durationHours});
	}

	async unbanIp(
		data: {
			ip: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		await this.withBlocklistWriteLock('ip', async () => {
			await this.assertIpBanNotLinked(data.ip);
			await adminRepository.unbanIp(data.ip);
		});
		ipBanCache.unban(data.ip);
		await cacheService.publish(IP_BAN_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'ip',
			action: 'unban_ip',
			auditLogReason,
			metadata: new Map([['ip', data.ip]]),
		});
		emitAdminAction(adminUserId, 0n, 'unban_ip', {targetType: 'ip'});
	}

	async checkIpBan(data: {ip: string}): Promise<{
		banned: boolean;
		expires_at: string | null;
		decision_id: string | null;
	}> {
		const match = ipBanCache.getMatch(data.ip);
		return {
			banned: match !== null,
			expires_at: toIsoOrNull(match?.expiresAt),
			decision_id: toSnowflakeString(match?.decision?.decisionId),
		};
	}

	async blockNetworksForDecision(
		ips: ReadonlyArray<string>,
		decisionId: bigint,
		expiresAt: Date,
	): Promise<{blocked: Array<BannedIpEntry>; alreadyBlocked: Array<string>}> {
		const blocked: Array<BannedIpEntry> = [];
		const alreadyBlocked: Array<string> = [];
		await this.withBlocklistWriteLock('ip', async () => {
			for (const ip of ips) {
				const entry = await this.deps.adminRepository.banIpForDecision(ip, decisionId, expiresAt);
				if (entry) {
					blocked.push(entry);
				} else {
					alreadyBlocked.push(ip);
				}
			}
		});
		if (blocked.length > 0) {
			await this.refreshIpBans();
		}
		return {blocked, alreadyBlocked};
	}

	async listDecisionNetworkBlocks(decisionId: bigint): Promise<Array<BannedIpEntry>> {
		return this.deps.adminRepository.listDecisionIpBans(decisionId);
	}

	async removeDecisionNetworkBlocks(decisionIds: ReadonlyArray<bigint>): Promise<Array<BannedIpEntry>> {
		const removed = await this.withBlocklistWriteLock('ip', () =>
			this.deps.adminRepository.removeDecisionIpBans(decisionIds),
		);
		if (removed.length > 0) {
			await this.refreshIpBans();
		}
		return removed;
	}

	async relinkDecisionNetworkBlocks(fromDecisionId: bigint, toDecisionId: bigint): Promise<Array<BannedIpEntry>> {
		const relinked = await this.withBlocklistWriteLock('ip', () =>
			this.deps.adminRepository.relinkDecisionIpBans(fromDecisionId, toDecisionId),
		);
		if (relinked.length > 0) {
			await this.refreshIpBans();
		}
		return relinked;
	}

	async replaceSourceEntries(
		listType: SourceBlocklistType,
		source: string,
		values: ReadonlyArray<string>,
	): Promise<BlocklistSourceReplaceResult> {
		const wanted = await canonicalSourceValues(listType, values);
		const outcome = await this.withBlocklistWriteLock(listType, async () => {
			const owned = new Set(
				(await this.deps.adminRepository.loadBlocklistEntries(listType))
					.filter((entry) => entry.source === source)
					.map((entry) => entry.value),
			);
			const added: Array<string> = [];
			const kept = new Set<string>();
			let skipped = 0;
			for (const value of wanted) {
				if (listType === 'ip' && isIpBanExempt(value)) {
					skipped++;
				} else if (owned.has(value)) {
					kept.add(value);
				} else {
					added.push(value);
				}
			}
			const removed = [...owned].filter((value) => !kept.has(value));
			await this.deps.adminRepository.insertBlocklistEntries(listType, added, source);
			await this.deps.adminRepository.deleteBlocklistEntries(listType, removed, source);
			return {added: added.length, removed: removed.length, kept: kept.size, skipped};
		});
		const reloaded = listType === 'ip' && outcome.added + outcome.removed > 0;
		if (reloaded) {
			await this.refreshIpBans();
		}
		return {...outcome, reloaded};
	}

	private async withBlocklistWriteLock<T>(listType: SourceBlocklistType, run: () => Promise<T>): Promise<T> {
		const {cache} = this.deps.apiContext.services;
		const key = `blocklist:write:${listType}`;
		const deadline = Date.now() + BLOCKLIST_WRITE_LOCK_WAIT_MS;
		let token = await cache.acquireLock(key, BLOCKLIST_WRITE_LOCK_TTL_SECONDS);
		while (token === null) {
			if (Date.now() >= deadline) throw new ResourceLockedError();
			await new Promise((resolve) => setTimeout(resolve, BLOCKLIST_WRITE_LOCK_RETRY_MS));
			token = await cache.acquireLock(key, BLOCKLIST_WRITE_LOCK_TTL_SECONDS);
		}
		try {
			return await run();
		} finally {
			await cache.releaseLock(key, token);
		}
	}

	private async refreshIpBans(): Promise<void> {
		await ipBanCache.refresh();
		await this.deps.apiContext.services.cache.publish(IP_BAN_REFRESH_CHANNEL, 'refresh');
	}

	private async assertIpBanNotLinked(ip: string): Promise<void> {
		const decisionId = await this.deps.adminRepository.findIpBanDecision(ip);
		if (decisionId !== null) {
			throw new IpBanLinkedToDecisionError(decisionId);
		}
	}

	async addIpBlockExemptEmail(
		data: {
			email: string;
			duration_hours?: number;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const durationHours = data.duration_hours ?? 0;
		const entry = await writeIpBlockExemptEmail(
			data.email,
			adminUserId,
			durationHours > 0 ? durationHours * 3600 : null,
		);
		await this.refreshIpBlockExemptEmails();
		const metadata = new Map([['email', entry.email]]);
		if (entry.expiresAt) {
			metadata.set('duration_hours', durationHours.toString());
			metadata.set('expires_at', entry.expiresAt.toISOString());
		}
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'ip_block_exempt_email',
			action: 'add_ip_block_exempt_email',
			auditLogReason,
			metadata,
		});
	}

	async removeIpBlockExemptEmail(
		data: {
			email: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		await deleteIpBlockExemptEmail(data.email);
		await this.refreshIpBlockExemptEmails();
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'ip_block_exempt_email',
			action: 'remove_ip_block_exempt_email',
			auditLogReason,
			metadata: new Map([['email', data.email.trim().toLowerCase()]]),
		});
	}

	async checkIpBlockExemptEmail(data: {email: string}): Promise<{banned: boolean; expires_at: string | null}> {
		const entry = await findIpBlockExemptEmail(data.email);
		return {banned: entry !== null, expires_at: toIsoOrNull(entry?.expiresAt)};
	}

	async dropIpBlockExemptEmailForDecision(user: User, decisionId: bigint, adminUserId: UserID): Promise<void> {
		if (!user.email || !(await findIpBlockExemptEmail(user.email))) return;
		await deleteIpBlockExemptEmail(user.email);
		await this.refreshIpBlockExemptEmails();
		await this.deps.auditService.createAuditLog({
			targetId: user.id,
			adminUserId,
			targetType: 'user',
			action: 'remove_ip_block_exempt_email',
			auditLogReason: null,
			metadata: new Map([
				['email', user.email.trim().toLowerCase()],
				['decision_id', decisionId.toString()],
			]),
		});
	}

	private async refreshIpBlockExemptEmails(): Promise<void> {
		await ipBlockExemptEmailCache.refresh();
		await this.deps.apiContext.services.cache.publish(IP_BLOCK_EXEMPT_EMAILS_REFRESH_CHANNEL, 'refresh');
	}

	async banEmail(
		data: {
			email: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		await this.withBlocklistWriteLock('email', () => adminRepository.banEmail(data.email));
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'email',
			action: 'ban_email',
			auditLogReason,
			metadata: emailBanAuditMetadata(data.email),
		});
	}

	async unbanEmail(
		data: {
			email: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		await this.withBlocklistWriteLock('email', () => adminRepository.unbanEmail(data.email));
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'email',
			action: 'unban_email',
			auditLogReason,
			metadata: emailBanAuditMetadata(data.email),
		});
	}

	async checkEmailBan(data: {email: string}): Promise<{banned: boolean; expires_at?: string | null}> {
		const {adminRepository} = this.deps;
		const hashed = await adminRepository.findHashedEmailBan(data.email);
		if (hashed) {
			return {banned: true, expires_at: toIsoOrNull(hashed.expires_at)};
		}
		return {banned: await adminRepository.isEmailBanned(data.email)};
	}

	async addTrustedEmailDomain(data: {domain: string}, adminUserId: UserID, auditLogReason: string | null) {
		await this.withBlocklistWriteLock('trusted-email-domain', () =>
			this.deps.adminRepository.addTrustedEmailDomain(data.domain),
		);
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'trusted_email_domain',
			action: 'add_trusted_email_domain',
			auditLogReason,
			metadata: new Map(),
		});
	}

	async removeTrustedEmailDomain(data: {domain: string}, adminUserId: UserID, auditLogReason: string | null) {
		await this.withBlocklistWriteLock('trusted-email-domain', () =>
			this.deps.adminRepository.removeTrustedEmailDomain(data.domain),
		);
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'trusted_email_domain',
			action: 'remove_trusted_email_domain',
			auditLogReason,
			metadata: new Map(),
		});
	}

	async checkTrustedEmailDomain(data: {domain: string}): Promise<{banned: boolean}> {
		return {banned: await this.deps.adminRepository.isTrustedEmailDomain(data.domain)};
	}

	async banPhrase(
		data: {
			phrase: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		await adminRepository.banPhrase(data.phrase);
		phraseBlocklistCache.add(data.phrase);
		await cacheService.publish(BANNED_PHRASES_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'phrase',
			action: 'ban_phrase',
			auditLogReason,
			metadata: new Map([['phrase', data.phrase]]),
		});
	}

	async unbanPhrase(
		data: {
			phrase: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		await adminRepository.unbanPhrase(data.phrase);
		phraseBlocklistCache.remove(data.phrase);
		await cacheService.publish(BANNED_PHRASES_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'phrase',
			action: 'unban_phrase',
			auditLogReason,
			metadata: new Map([['phrase', data.phrase]]),
		});
	}

	async checkPhraseBan(data: {phrase: string}): Promise<{
		banned: boolean;
	}> {
		return {banned: phraseBlocklistCache.isPhraseBanned(data.phrase)};
	}

	async banUrl(
		data: {
			url: string;
			category?: string;
			severity?: number;
			source_url?: string;
			notes?: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		const canonical = canonicalizeUrl(data.url);
		if (!canonical) throw InputValidationError.fromCode('url', ValidationErrorCodes.INVALID_URL_FORMAT);
		await adminRepository.banUrl({
			url_canonical: canonical,
			category: data.category ?? ContentBlocklistCategory.MANUAL,
			severity: data.severity ?? ContentBlocklistSeverity.BLOCK,
			source_url: data.source_url ?? null,
			added_at: new Date(),
			added_by: adminUserId,
			notes: data.notes ?? null,
		});
		urlBlocklistCache.addExactUrl(canonical);
		await cacheService.publish(BANNED_URLS_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'url',
			action: 'ban_url',
			auditLogReason,
			metadata: new Map([
				['url', canonical],
				['category', data.category ?? ContentBlocklistCategory.MANUAL],
			]),
		});
	}

	async unbanUrl(
		data: {
			url: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		const canonical = canonicalizeUrl(data.url);
		if (!canonical) throw InputValidationError.fromCode('url', ValidationErrorCodes.INVALID_URL_FORMAT);
		await adminRepository.unbanUrl(canonical);
		urlBlocklistCache.removeExactUrl(canonical);
		await cacheService.publish(BANNED_URLS_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'url',
			action: 'unban_url',
			auditLogReason,
			metadata: new Map([['url', canonical]]),
		});
	}

	async checkUrlBan(data: {url: string}): Promise<{
		banned: boolean;
	}> {
		return {banned: urlBlocklistCache.isUrlBanned(data.url)};
	}

	async banUrlDomain(
		data: {
			domain: string;
			match_subdomains?: boolean;
			category?: string;
			severity?: number;
			source_url?: string;
			notes?: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		const entry = parseUrlDomainEntry(data.domain);
		if (!entry.ok) throw InputValidationError.create('domain', entry.message);
		const d = entry.value;
		const matchSubs = data.match_subdomains ?? true;
		await adminRepository.banUrlDomain({
			domain: d,
			match_subdomains: matchSubs,
			category: data.category ?? ContentBlocklistCategory.MANUAL,
			severity: data.severity ?? ContentBlocklistSeverity.BLOCK,
			source_url: data.source_url ?? null,
			added_at: new Date(),
			added_by: adminUserId,
			notes: data.notes ?? null,
		});
		urlBlocklistCache.addDomain(d, matchSubs);
		await cacheService.publish(BANNED_URL_DOMAINS_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'url_domain',
			action: 'ban_url_domain',
			auditLogReason,
			metadata: new Map([
				['domain', d],
				['match_subdomains', String(matchSubs)],
				['pattern', String(entry.pattern)],
			]),
		});
	}

	async unbanUrlDomain(
		data: {
			domain: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		const entry = parseUrlDomainEntry(data.domain);
		const d = entry.ok ? entry.value : data.domain.trim().toLowerCase();
		await adminRepository.unbanUrlDomain(d);
		urlBlocklistCache.removeDomain(d);
		await cacheService.publish(BANNED_URL_DOMAINS_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'url_domain',
			action: 'unban_url_domain',
			auditLogReason,
			metadata: new Map([['domain', d]]),
		});
	}

	async checkUrlDomainBan(data: {domain: string}): Promise<{
		banned: boolean;
	}> {
		const host = hostFromUrlOrHostname(data.domain);
		return {banned: host != null && urlBlocklistCache.isHostnameBanned(host)};
	}

	async banFileSha(
		data: {
			sha256_hex: string;
			category?: string;
			severity?: number;
			content_type?: string;
			source_url?: string;
			notes?: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
		options?: {deferRefresh?: boolean},
	) {
		const {adminRepository} = this.deps;
		const hex = data.sha256_hex.toLowerCase();
		await adminRepository.banFileSha({
			sha256_hex: hex,
			category: data.category ?? ContentBlocklistCategory.MANUAL,
			severity: data.severity ?? ContentBlocklistSeverity.BLOCK,
			content_type: data.content_type ?? null,
			source_url: data.source_url ?? null,
			added_at: new Date(),
			added_by: adminUserId,
			notes: data.notes ?? null,
		});
		fileShaCache.add(hex);
		if (!options?.deferRefresh) {
			await this.publishFileShaRefresh();
		}
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'file_sha',
			action: 'ban_file_sha',
			auditLogReason,
			metadata: new Map([['sha256', hex]]),
		});
	}

	async publishFileShaRefresh(): Promise<void> {
		const {cache: cacheService} = this.deps.apiContext.services;
		await cacheService.publish(BANNED_FILE_SHAS_REFRESH_CHANNEL, 'refresh');
	}

	async unbanFileSha(
		data: {
			sha256_hex: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		const hex = data.sha256_hex.toLowerCase();
		await adminRepository.unbanFileSha(hex);
		fileShaCache.remove(hex);
		await cacheService.publish(BANNED_FILE_SHAS_REFRESH_CHANNEL, 'refresh');
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId,
			targetType: 'file_sha',
			action: 'unban_file_sha',
			auditLogReason,
			metadata: new Map([['sha256', hex]]),
		});
	}

	async checkFileShaBan(data: {sha256_hex: string}): Promise<{
		banned: boolean;
	}> {
		return {banned: fileShaCache.isBanned(data.sha256_hex)};
	}

	async banAvatarHash(
		data: {
			hashes: Array<string>;
			category?: string;
			severity?: number;
			source_url?: string;
			reason?: string;
			notes?: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		const normalized = normalizeAvatarHashes(data.hashes);
		for (const hash of normalized) {
			await adminRepository.banAvatarHash({
				hash_short: hash,
				category: data.category ?? ContentBlocklistCategory.MANUAL,
				severity: data.severity ?? ContentBlocklistSeverity.BLOCK,
				source_url: data.source_url ?? null,
				added_at: new Date(),
				added_by: adminUserId,
				notes: data.notes ?? null,
			});
			bannedAvatarHashCache.add(hash);
			await this.deps.auditService.createAuditLog({
				targetId: 0n,
				adminUserId,
				targetType: 'avatar_hash',
				action: 'ban_avatar_hash',
				auditLogReason,
				metadata: withReasonMetadata([['hash_short', hash]], data.reason),
			});
		}
		await cacheService.publish(BANNED_AVATAR_HASHES_REFRESH_CHANNEL, 'refresh');
	}

	async unbanAvatarHash(
		data: {
			hashes: Array<string>;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		const normalized = normalizeAvatarHashes(data.hashes);
		for (const hash of normalized) {
			await adminRepository.unbanAvatarHash(hash);
			bannedAvatarHashCache.remove(hash);
			await this.deps.auditService.createAuditLog({
				targetId: 0n,
				adminUserId,
				targetType: 'avatar_hash',
				action: 'unban_avatar_hash',
				auditLogReason,
				metadata: new Map([['hash_short', hash]]),
			});
		}
		await cacheService.publish(BANNED_AVATAR_HASHES_REFRESH_CHANNEL, 'refresh');
	}

	async checkAvatarHashBan(data: {hashes: Array<string>}): Promise<{
		banned: boolean;
	}> {
		for (const hash of data.hashes) {
			if (bannedAvatarHashCache.isBanned(stripAnimationPrefix(hash.toLowerCase()))) {
				return {banned: true};
			}
		}
		return {banned: false};
	}

	async banUserAvatar(
		data: {
			user_id: string;
			reason?: string;
			notes?: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	): Promise<{
		hash_short: string;
	}> {
		const {users: userRepository} = this.deps.apiContext.services;
		const userId = createUserID(BigInt(data.user_id));
		const user = await userRepository.findUniqueAssert(userId);
		const avatar = user.avatarHash;
		if (!avatar) {
			throw new NotFoundError({code: APIErrorCodes.NOT_FOUND});
		}
		const hashShort = stripAnimationPrefix(avatar.toLowerCase());
		await this.banAvatarHash(
			{
				hashes: [hashShort],
				reason: data.reason,
				notes: data.notes ?? `banned via user shortcut user_id=${data.user_id}`,
			},
			adminUserId,
			auditLogReason,
		);
		return {hash_short: hashShort};
	}

	async banProfileSubstring(
		data: {
			scope: BannedProfileSubstringScope;
			substrings: Array<string>;
			reason?: string;
			notes?: string;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		for (const raw of data.substrings) {
			const canonical = canonicalizeStoredPhrase(raw);
			if (!canonical) continue;
			await adminRepository.banProfileSubstring({
				scope: data.scope,
				substring: canonical,
				added_at: new Date(),
				added_by: adminUserId,
				notes: data.notes ?? null,
			});
			profileSubstringBlocklistCache.add(data.scope, canonical);
			await this.deps.auditService.createAuditLog({
				targetId: 0n,
				adminUserId,
				targetType: 'profile_substring',
				action: 'ban_profile_substring',
				auditLogReason,
				metadata: withReasonMetadata(
					[
						['scope', data.scope],
						['substring', canonical],
					],
					data.reason,
				),
			});
		}
		await cacheService.publish(BANNED_PROFILE_SUBSTRINGS_REFRESH_CHANNEL, 'refresh');
	}

	async unbanProfileSubstring(
		data: {
			scope: BannedProfileSubstringScope;
			substrings: Array<string>;
		},
		adminUserId: UserID,
		auditLogReason: string | null,
	) {
		const {adminRepository} = this.deps;
		const {cache: cacheService} = this.deps.apiContext.services;
		for (const raw of data.substrings) {
			const canonical = canonicalizeStoredPhrase(raw);
			if (!canonical) continue;
			await adminRepository.unbanProfileSubstring(data.scope, canonical);
			profileSubstringBlocklistCache.remove(data.scope, canonical);
			await this.deps.auditService.createAuditLog({
				targetId: 0n,
				adminUserId,
				targetType: 'profile_substring',
				action: 'unban_profile_substring',
				auditLogReason,
				metadata: new Map([
					['scope', data.scope],
					['substring', canonical],
				]),
			});
		}
		await cacheService.publish(BANNED_PROFILE_SUBSTRINGS_REFRESH_CHANNEL, 'refresh');
	}

	async checkProfileSubstringBan(data: {scope: BannedProfileSubstringScope; substrings: Array<string>}): Promise<{
		banned: boolean;
	}> {
		for (const raw of data.substrings) {
			if (profileSubstringBlocklistCache.isSubstringBanned(data.scope, raw)) {
				return {banned: true};
			}
		}
		return {banned: false};
	}

	async listBlocklistEntries(params: {
		listType: AdminBlocklistListType;
		limit: number;
		after: string | null;
		scope: BannedProfileSubstringScope | null;
		source: string | null;
	}): Promise<AdminBlocklistEntryPage> {
		const loaded = await this.loadBlocklistEntries(params.listType, params.scope);
		const entries = params.source === null ? loaded : loaded.filter((entry) => entry.source === params.source);
		entries.sort((left, right) => compareText(left.value, right.value) || compareText(left.source, right.source));
		const after = params.after;
		const remaining = after == null ? entries : entries.filter((entry) => entry.value > after);
		let pageSize = Math.min(params.limit, remaining.length);
		while (
			pageSize > 0 &&
			pageSize < remaining.length &&
			remaining[pageSize]!.value === remaining[pageSize - 1]!.value
		) {
			pageSize++;
		}
		const page = remaining.slice(0, pageSize);
		const hasMore = remaining.length > page.length;
		const lastEntry = page.at(-1);
		return {
			items: page,
			has_more: hasMore,
			next_after: hasMore && lastEntry ? lastEntry.value : null,
		};
	}

	private async loadSourceEntries(listType: SourceBlocklistType): Promise<Array<AdminBlocklistEntry>> {
		const rows = await this.deps.adminRepository.loadBlocklistEntries(listType);
		return rows.map((row) =>
			createBlocklistEntry(listType, row.value, {created_at: toIsoOrNull(row.createdAt), source: row.source}),
		);
	}

	private async loadBlocklistEntries(
		listType: AdminBlocklistListType,
		scope: BannedProfileSubstringScope | null,
	): Promise<Array<AdminBlocklistEntry>> {
		const {adminRepository} = this.deps;
		switch (listType) {
			case 'ip': {
				const staff = await adminRepository.loadAllBannedIpEntries();
				const rows = staff.map((row) =>
					createBlocklistEntry(listType, row.ip, {
						reason: row.reason,
						expires_at: toIsoOrNull(row.expiresAt),
						created_at: toIsoOrNull(row.createdAt),
					}),
				);
				return [...rows, ...(await this.loadSourceEntries(listType))];
			}
			case 'email': {
				const rows = await adminRepository.loadAllBannedEmails();
				return [
					...rows.map((value) => createBlocklistEntry(listType, value)),
					...(await this.loadSourceEntries(listType)),
				];
			}
			case 'trusted-email-domain':
				return this.loadSourceEntries(listType);
			case 'ip-block-exempt-email': {
				const entries = await loadIpBlockExemptEmails();
				return entries.map((entry) =>
					createBlocklistEntry(listType, entry.email, {
						expires_at: toIsoOrNull(entry.expiresAt),
						created_at: toIsoOrNull(entry.createdAt),
						created_by_user_id: toSnowflakeString(entry.createdBy),
					}),
				);
			}
			case 'phrase': {
				const rows = await adminRepository.loadAllBannedPhrases();
				return rows.map((value) => createBlocklistEntry(listType, value));
			}
			case 'url': {
				const rows = await adminRepository.loadAllBannedUrls();
				return rows.map((row) =>
					createBlocklistEntry(listType, row.url_canonical, {
						category: row.category,
						severity: row.severity,
						source_url: row.source_url,
						notes: row.notes,
						created_at: toIsoOrNull(row.added_at),
						created_by_user_id: toSnowflakeString(row.added_by),
					}),
				);
			}
			case 'url-domain': {
				const rows = await adminRepository.loadAllBannedUrlDomains();
				return rows.map((row) =>
					createBlocklistEntry(listType, row.domain, {
						category: row.category,
						severity: row.severity,
						source_url: row.source_url,
						notes: row.notes,
						match_subdomains: row.match_subdomains,
						created_at: toIsoOrNull(row.added_at),
						created_by_user_id: toSnowflakeString(row.added_by),
					}),
				);
			}
			case 'file-sha': {
				const rows = await adminRepository.loadAllBannedFileShas();
				return rows.map((row) =>
					createBlocklistEntry(listType, row.sha256_hex, {
						category: row.category,
						severity: row.severity,
						source_url: row.source_url,
						notes: row.notes,
						content_type: row.content_type,
						created_at: toIsoOrNull(row.added_at),
						created_by_user_id: toSnowflakeString(row.added_by),
					}),
				);
			}
			case 'avatar-hash': {
				const rows = await adminRepository.loadAllBannedAvatarHashes();
				return rows.map((row) =>
					createBlocklistEntry(listType, row.hash_short, {
						category: row.category,
						severity: row.severity,
						source_url: row.source_url,
						notes: row.notes,
						created_at: toIsoOrNull(row.added_at),
						created_by_user_id: toSnowflakeString(row.added_by),
					}),
				);
			}
			case 'profile-substring': {
				const rows = await adminRepository.loadAllBannedProfileSubstrings();
				return rows
					.filter((row) => scope == null || row.scope === scope)
					.map((row) =>
						createBlocklistEntry(listType, row.substring, {
							scope: row.scope,
							notes: row.notes,
							created_at: toIsoOrNull(row.added_at),
							created_by_user_id: toSnowflakeString(row.added_by),
						}),
					);
			}
		}
	}
}
