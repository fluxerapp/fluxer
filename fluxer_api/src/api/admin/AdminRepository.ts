// SPDX-License-Identifier: AGPL-3.0-or-later

import {hashBannedEmail, isEmailDomainBan} from '@app/api/admin/BannedEmailHash';
import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {isIpBanExempt} from '@app/api/ban/IpBanExemptions';
import {ContentBlocklistCategory} from '@app/api/constants/ContentModeration';
import {
	deleteOneOrMany,
	executeConditional,
	fetchMany,
	fetchManyInChunks,
	fetchOne,
	upsertOne,
} from '@app/api/database/CassandraQueryExecution';
import {
	type AdminAuditLogRow,
	BANNED_EMAIL_HASH_TTL_SECONDS,
	type BannedAvatarHashRow,
	type BannedEmailHashRow,
	type BannedEmailRow,
	type BannedFileShaRow,
	type BannedIpRow,
	type BannedProfileSubstringRow,
	type BannedProfileSubstringScope,
	type BannedUrlDomainRow,
	type BannedUrlRow,
	type BlocklistEntryRow,
} from '@app/api/database/types/AdminArchiveTypes';
import {
	AdminAuditLogs,
	BannedAvatarHashes,
	BannedEmailHashes,
	BannedEmails,
	BannedFileShas,
	BannedIps,
	BannedPhrases,
	BannedProfileSubstrings,
	BannedUrlDomains,
	BannedUrls,
	BlocklistEntries,
} from '@app/api/Tables';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {parseIpBanEntry} from '@app/api/utils/IpRangeUtils';
import {canonicalizeStoredPhrase} from '@app/api/utils/PhraseBlocklistNormalization';

export interface AdminAuditLog {
	logId: bigint;
	adminUserId: UserID;
	targetType: string;
	targetId: bigint;
	action: string;
	auditLogReason: string | null;
	metadata: Map<string, string>;
	createdAt: Date;
}

export type BannedIpKind = 'permanent' | 'temporary_24h';

export const STAFF_BLOCKLIST_SOURCE = 'staff';

export interface BannedIpEntry {
	ip: string;
	kind: BannedIpKind;
	reason: string | null;
	expiresAt: Date | null;
	createdAt: Date | null;
	decisionId: bigint | null;
}

export type SourceBlocklistType = 'ip' | 'email' | 'trusted-email-domain';

export interface BlocklistSourceEntry {
	value: string;
	source: string;
	createdAt: Date | null;
}

const OWNED_WRITE_CONCURRENCY = 32;

const FETCH_AUDIT_LOG_BY_ID_QUERY = AdminAuditLogs.select({
	where: AdminAuditLogs.where.eq('log_id'),
});
const FETCH_AUDIT_LOGS_BY_IDS_QUERY = AdminAuditLogs.select({
	where: AdminAuditLogs.where.in('log_id', 'log_ids'),
});
const LOAD_ALL_BANNED_IPS_QUERY = BannedIps.select();
const FETCH_BANNED_IP_QUERY = BannedIps.select({
	where: BannedIps.where.eq('ip'),
});
const IS_EMAIL_BANNED_QUERY = BannedEmails.select({
	where: BannedEmails.where.in('email_lower', 'email_lowers'),
});
const LOAD_ALL_BANNED_EMAILS_QUERY = BannedEmails.select();
const FETCH_BANNED_EMAIL_HASH_QUERY = BannedEmailHashes.select({
	where: BannedEmailHashes.where.eq('email_hash'),
});
const LOAD_BLOCKLIST_ENTRIES_QUERY = BlocklistEntries.select({
	where: BlocklistEntries.where.eq('list_type'),
});
const FETCH_BLOCKLIST_VALUES_QUERY = BlocklistEntries.select({
	where: [BlocklistEntries.where.eq('list_type'), BlocklistEntries.where.in('value', 'values')],
});

function getEmailBlocklistKeys(email: string): Array<string> {
	const emailLower = email.trim().toLowerCase();
	const atIndex = emailLower.lastIndexOf('@');
	if (atIndex <= 0) {
		return [emailLower];
	}
	const labels = emailLower.slice(atIndex + 1).split('.');
	const keys = [emailLower];
	for (let index = 0; index < labels.length - 1; index++) {
		keys.push(`@${labels.slice(index).join('.')}`);
	}
	return keys;
}

function getEmailTopLevelDomainKey(email: string): string | null {
	const emailLower = email.trim().toLowerCase();
	const atIndex = emailLower.lastIndexOf('@');
	if (atIndex <= 0) {
		return null;
	}
	const domain = emailLower.slice(atIndex + 1);
	const topLevelDomain = domain.slice(domain.lastIndexOf('.') + 1);
	return topLevelDomain ? `@${topLevelDomain}` : null;
}
const LOAD_ALL_BANNED_PHRASES_QUERY = BannedPhrases.select();
const LOAD_ALL_BANNED_URLS_QUERY = BannedUrls.select();
const LOAD_ALL_BANNED_URL_DOMAINS_QUERY = BannedUrlDomains.select();
const LOAD_ALL_BANNED_FILE_SHAS_QUERY = BannedFileShas.select();
const LOAD_ALL_BANNED_AVATAR_HASHES_QUERY = BannedAvatarHashes.select();
const LOAD_ALL_BANNED_PROFILE_SUBSTRINGS_QUERY = BannedProfileSubstrings.select();
const createListAllAuditLogsPaginatedQuery = (limit: number) =>
	AdminAuditLogs.select({
		where: AdminAuditLogs.where.tokenGt('log_id', 'last_log_id'),
		limit,
	});
const createListAllAuditLogsFirstPageQuery = (limit: number) =>
	AdminAuditLogs.select({
		limit,
	});

function parseBannedIpKind(value: string | null | undefined): BannedIpKind {
	return value === 'temporary_24h' ? 'temporary_24h' : 'permanent';
}

function canonicalizeBannedIpEntry(value: string): string {
	return parseIpBanEntry(value)?.canonical ?? value;
}

function toBannedIpEntry(row: BannedIpRow): BannedIpEntry {
	return {
		ip: row.ip,
		kind: parseBannedIpKind(row.ban_kind),
		reason: row.reason ?? null,
		expiresAt: row.expires_at ?? null,
		createdAt: row.created_at ?? null,
		decisionId: row.decision_id ?? null,
	};
}

export class AdminRepository {
	async createAuditLog(log: AdminAuditLogRow): Promise<AdminAuditLog> {
		await upsertOne(AdminAuditLogs.insert(log));
		return this.mapRowToAuditLog(log);
	}

	async redactAuditLog(
		logId: bigint,
		targetId: bigint,
		dropMetadataKeys: ReadonlyArray<string>,
	): Promise<AdminAuditLog | null> {
		const row = await fetchOne<AdminAuditLogRow>(FETCH_AUDIT_LOG_BY_ID_QUERY.bind({log_id: logId}));
		if (!row) {
			return null;
		}
		const metadata = new Map(row.metadata ?? []);
		for (const key of dropMetadataKeys) {
			metadata.delete(key);
		}
		const redacted: AdminAuditLogRow = {...row, target_id: targetId, metadata};
		await upsertOne(AdminAuditLogs.insert(redacted));
		return this.mapRowToAuditLog(redacted);
	}

	async getAuditLog(logId: bigint): Promise<AdminAuditLog | null> {
		const row = await fetchOne<AdminAuditLogRow>(FETCH_AUDIT_LOG_BY_ID_QUERY.bind({log_id: logId}));
		return row ? this.mapRowToAuditLog(row) : null;
	}

	async listAuditLogsByIds(logIds: Array<bigint>): Promise<Array<AdminAuditLog>> {
		if (logIds.length === 0) {
			return [];
		}
		const rows = await fetchMany<AdminAuditLogRow>(FETCH_AUDIT_LOGS_BY_IDS_QUERY.bind({log_ids: logIds}));
		return rows.map((row) => this.mapRowToAuditLog(row));
	}

	async listAllAuditLogsPaginated(limit: number, lastLogId?: bigint): Promise<Array<AdminAuditLog>> {
		let rows: Array<AdminAuditLogRow>;
		if (lastLogId) {
			const query = createListAllAuditLogsPaginatedQuery(limit);
			rows = await fetchMany<AdminAuditLogRow>(query.bind({last_log_id: lastLogId}));
		} else {
			const query = createListAllAuditLogsFirstPageQuery(limit);
			rows = await fetchMany<AdminAuditLogRow>(query.bind({}));
		}
		return rows.map((row) => this.mapRowToAuditLog(row));
	}

	async banIp(ip: string, ttlSeconds: number): Promise<void> {
		await this.writeIpBan(ip, 'platform_admin_enforcement', ttlSeconds);
	}

	async findIpBanDecision(ip: string): Promise<bigint | null> {
		const row = await this.fetchActiveIpBanRow(canonicalizeBannedIpEntry(ip));
		return row?.decision_id ?? null;
	}

	async banIpForDecision(ip: string, decisionId: bigint, expiresAt: Date): Promise<BannedIpEntry | null> {
		if (isIpBanExempt(ip)) {
			return null;
		}
		const canonicalIp = canonicalizeBannedIpEntry(ip);
		const existing = await this.fetchActiveIpBanRow(canonicalIp);
		if (existing && (existing.decision_id ?? decisionId) !== decisionId) {
			return null;
		}
		if (
			existing &&
			(!existing.expires_at || (existing.decision_id == null && existing.expires_at.getTime() >= expiresAt.getTime()))
		) {
			return null;
		}
		const createdAt = new Date();
		const existingExpiry = existing?.expires_at ?? null;
		const expiry = existingExpiry && existingExpiry.getTime() > expiresAt.getTime() ? existingExpiry : expiresAt;
		const row: BannedIpRow = {
			ip: canonicalIp,
			ban_kind: 'temporary_24h',
			reason: 'enforcement_decision',
			expires_at: expiry,
			created_at: createdAt,
			decision_id: decisionId,
		};
		const ttlSeconds = Math.ceil((expiry.getTime() - createdAt.getTime()) / 1000);
		await upsertOne(BannedIps.insertWithTtl(row, ttlSeconds));
		return toBannedIpEntry(row);
	}

	async listDecisionIpBans(decisionId: bigint): Promise<Array<BannedIpEntry>> {
		const entries = await this.loadAllBannedIpEntries();
		return entries.filter((entry) => entry.decisionId === decisionId);
	}

	async relinkDecisionIpBans(fromDecisionId: bigint, toDecisionId: bigint): Promise<Array<BannedIpEntry>> {
		const now = Date.now();
		const entries = (await this.listDecisionIpBans(fromDecisionId)).filter(
			(entry) => entry.expiresAt && entry.expiresAt.getTime() > now,
		);
		const relinked = entries.map((entry) => ({...entry, decisionId: toDecisionId}));
		await Promise.all(
			relinked.map((entry) =>
				upsertOne(
					BannedIps.insertWithTtl(
						{
							ip: entry.ip,
							ban_kind: entry.kind,
							reason: entry.reason,
							expires_at: entry.expiresAt,
							created_at: entry.createdAt,
							decision_id: toDecisionId,
						},
						Math.ceil((entry.expiresAt!.getTime() - now) / 1000),
					),
				),
			),
		);
		return relinked;
	}

	async removeDecisionIpBans(decisionIds: ReadonlyArray<bigint>): Promise<Array<BannedIpEntry>> {
		const ids = new Set(decisionIds);
		const entries = (await this.loadAllBannedIpEntries()).filter(
			(entry) => entry.decisionId !== null && ids.has(entry.decisionId),
		);
		await Promise.all(entries.map((entry) => deleteOneOrMany(BannedIps.deleteByPk({ip: entry.ip}))));
		return entries;
	}

	private async fetchActiveIpBanRow(canonicalIp: string): Promise<BannedIpRow | null> {
		const row = await fetchOne<BannedIpRow>(FETCH_BANNED_IP_QUERY.bind({ip: canonicalIp}));
		if (!row || (row.expires_at && row.expires_at.getTime() <= Date.now())) {
			return null;
		}
		return row;
	}

	private async writeIpBan(ip: string, reason: string, ttlSeconds: number): Promise<void> {
		if (!Number.isInteger(ttlSeconds) || ttlSeconds <= 0) {
			throw new RangeError('Temporary IP ban TTL must be a positive integer');
		}
		if (isIpBanExempt(ip)) {
			return;
		}
		const canonicalIp = canonicalizeBannedIpEntry(ip);
		if ((await this.fetchActiveIpBanRow(canonicalIp))?.decision_id != null) {
			return;
		}
		const createdAt = new Date();
		await upsertOne(
			BannedIps.insertWithTtl(
				{
					ip: canonicalIp,
					ban_kind: 'temporary_24h',
					reason,
					expires_at: new Date(createdAt.getTime() + ttlSeconds * 1000),
					created_at: createdAt,
					decision_id: null,
				},
				ttlSeconds,
			),
		);
	}

	async unbanIp(ip: string): Promise<void> {
		const deleteKeys = new Set<string>([ip]);
		const parsed = parseIpBanEntry(ip);
		if (parsed) {
			deleteKeys.add(parsed.canonical);
			const entries = await this.loadAllBannedIpEntries();
			for (const entry of entries) {
				const stored = parseIpBanEntry(entry.ip);
				if (stored?.canonical === parsed.canonical) {
					deleteKeys.add(entry.ip);
				}
			}
		}
		await Promise.all(Array.from(deleteKeys).map((key) => deleteOneOrMany(BannedIps.deleteByPk({ip: key}))));
		await this.deleteBlocklistValue('ip', parsed?.canonical ?? ip);
	}

	async loadAllBannedIpEntries(): Promise<Array<BannedIpEntry>> {
		const rows = await fetchMany<BannedIpRow>(LOAD_ALL_BANNED_IPS_QUERY.bind({}));
		const now = Date.now();
		return rows.filter((row) => !row.expires_at || row.expires_at.getTime() > now).map(toBannedIpEntry);
	}

	async loadBlocklistEntries(listType: SourceBlocklistType): Promise<Array<BlocklistSourceEntry>> {
		const rows = await fetchMany<BlocklistEntryRow>(LOAD_BLOCKLIST_ENTRIES_QUERY.bind({list_type: listType}));
		return rows.map((row) => ({value: row.value, source: row.source, createdAt: row.created_at ?? null}));
	}

	private async hasBlocklistValue(listType: SourceBlocklistType, values: Array<string>): Promise<boolean> {
		if (values.length === 0) return false;
		const rows = await fetchManyInChunks<BlocklistEntryRow, string>(FETCH_BLOCKLIST_VALUES_QUERY, values, (chunk) => ({
			list_type: listType,
			values: chunk,
		}));
		return rows.length > 0;
	}

	async insertBlocklistEntries(
		listType: SourceBlocklistType,
		values: ReadonlyArray<string>,
		source: string,
	): Promise<void> {
		const createdAt = new Date();
		await mapWithConcurrency(values, OWNED_WRITE_CONCURRENCY, (value) =>
			upsertOne(BlocklistEntries.insert({list_type: listType, value, source, created_at: createdAt})),
		);
	}

	async deleteBlocklistEntries(
		listType: SourceBlocklistType,
		values: ReadonlyArray<string>,
		source: string,
	): Promise<void> {
		await mapWithConcurrency(values, OWNED_WRITE_CONCURRENCY, (value) =>
			deleteOneOrMany(BlocklistEntries.deleteByPk({list_type: listType, value, source})),
		);
	}

	private async deleteBlocklistValue(listType: SourceBlocklistType, value: string): Promise<void> {
		const rows = await fetchMany<BlocklistEntryRow>(
			FETCH_BLOCKLIST_VALUES_QUERY.bind({list_type: listType, values: [value]}),
		);
		await Promise.all(
			rows.map((row) => deleteOneOrMany(BlocklistEntries.deleteByPk({list_type: listType, value, source: row.source}))),
		);
	}

	async findHashedEmailBan(email: string): Promise<BannedEmailHashRow | null> {
		if (isEmailDomainBan(email)) {
			return null;
		}
		return fetchOne<BannedEmailHashRow>(FETCH_BANNED_EMAIL_HASH_QUERY.bind({email_hash: hashBannedEmail(email)}));
	}

	async isEmailBanned(email: string): Promise<boolean> {
		if ((await this.findHashedEmailBan(email)) !== null) {
			return true;
		}
		const keys = getEmailBlocklistKeys(email);
		const rows = await fetchManyInChunks<{email_lower: string}, string>(IS_EMAIL_BANNED_QUERY, keys, (chunk) => ({
			email_lowers: chunk,
		}));
		return rows.length > 0 || (await this.hasBlocklistValue('email', keys));
	}

	async isEmailTopLevelDomainBanned(email: string): Promise<boolean> {
		const key = getEmailTopLevelDomainKey(email);
		if (key === null) {
			return false;
		}
		const rows = await fetchManyInChunks<{email_lower: string}, string>(IS_EMAIL_BANNED_QUERY, [key], (chunk) => ({
			email_lowers: chunk,
		}));
		return rows.length > 0 || (await this.hasBlocklistValue('email', [key]));
	}

	async isMailHostBanned(host: string): Promise<boolean> {
		const domainKeys = getEmailBlocklistKeys(`postmaster@${host.trim()}`).filter((key) => key.startsWith('@'));
		if (domainKeys.length === 0) {
			return false;
		}
		const rows = await fetchManyInChunks<{email_lower: string}, string>(IS_EMAIL_BANNED_QUERY, domainKeys, (chunk) => ({
			email_lowers: chunk,
		}));
		return rows.length > 0 || (await this.hasBlocklistValue('email', domainKeys));
	}

	async banEmail(email: string): Promise<void> {
		const emailLower = email.trim().toLowerCase();
		if (isEmailDomainBan(emailLower)) {
			await upsertOne(BannedEmails.insert({email_lower: emailLower}));
			return;
		}
		await upsertOne(
			BannedEmailHashes.insert({
				email_hash: hashBannedEmail(emailLower),
				expires_at: new Date(Date.now() + BANNED_EMAIL_HASH_TTL_SECONDS * 1000),
			}),
		);
	}

	async unbanEmail(email: string): Promise<void> {
		const emailLower = email.trim().toLowerCase();
		if (!isEmailDomainBan(emailLower)) {
			await deleteOneOrMany(BannedEmailHashes.deleteByPk({email_hash: hashBannedEmail(emailLower)}));
		}
		await deleteOneOrMany(BannedEmails.deleteByPk({email_lower: emailLower}));
		await this.deleteBlocklistValue('email', emailLower);
	}

	async loadAllBannedEmails(): Promise<Array<string>> {
		const rows = await fetchMany<BannedEmailRow>(LOAD_ALL_BANNED_EMAILS_QUERY.bind({}));
		return rows.map((row) => row.email_lower);
	}

	async isTrustedEmailDomain(domain: string): Promise<boolean> {
		return this.hasBlocklistValue('trusted-email-domain', [domain.trim().toLowerCase()]);
	}

	async addTrustedEmailDomain(domain: string): Promise<void> {
		await this.insertBlocklistEntries('trusted-email-domain', [domain.toLowerCase()], STAFF_BLOCKLIST_SOURCE);
	}

	async removeTrustedEmailDomain(domain: string): Promise<void> {
		await this.deleteBlocklistValue('trusted-email-domain', domain.toLowerCase());
	}

	async banPhrase(phrase: string): Promise<void> {
		const phraseLower = canonicalizeStoredPhrase(phrase);
		await upsertOne(BannedPhrases.insert({phrase: phraseLower}));
	}

	async unbanPhrase(phrase: string): Promise<void> {
		const phraseLower = canonicalizeStoredPhrase(phrase);
		await deleteOneOrMany(BannedPhrases.deleteByPk({phrase: phraseLower}));
	}

	async loadAllBannedPhrases(): Promise<Array<string>> {
		const rows = await fetchMany<{
			phrase: string;
		}>(LOAD_ALL_BANNED_PHRASES_QUERY.bind({}));
		return rows.map((row) => row.phrase);
	}

	async banUrl(row: BannedUrlRow): Promise<void> {
		await upsertOne(BannedUrls.insert({...row, url_canonical: row.url_canonical.toLowerCase()}));
	}

	async unbanUrl(url: string): Promise<void> {
		await deleteOneOrMany(BannedUrls.deleteByPk({url_canonical: url.toLowerCase()}));
	}

	async loadAllBannedUrls(): Promise<Array<BannedUrlRow>> {
		return fetchMany<BannedUrlRow>(LOAD_ALL_BANNED_URLS_QUERY.bind({}));
	}

	async banUrlDomain(row: BannedUrlDomainRow): Promise<void> {
		await upsertOne(BannedUrlDomains.insert({...row, domain: row.domain.toLowerCase()}));
	}

	async unbanUrlDomain(domain: string): Promise<void> {
		await deleteOneOrMany(BannedUrlDomains.deleteByPk({domain: domain.toLowerCase()}));
	}

	async loadAllBannedUrlDomains(): Promise<Array<BannedUrlDomainRow>> {
		return fetchMany<BannedUrlDomainRow>(LOAD_ALL_BANNED_URL_DOMAINS_QUERY.bind({}));
	}

	async banFileSha(row: BannedFileShaRow): Promise<void> {
		await upsertOne(BannedFileShas.insert({...row, sha256_hex: row.sha256_hex.toLowerCase()}));
	}

	async unbanFileSha(sha256Hex: string): Promise<void> {
		await deleteOneOrMany(BannedFileShas.deleteByPk({sha256_hex: sha256Hex.toLowerCase()}));
	}

	async unbanFeedFileSha(sha256Hex: string): Promise<boolean> {
		return executeConditional(
			BannedFileShas.conditionalDeleteByPk(
				{sha256_hex: sha256Hex.toLowerCase()},
				{added_by: null, category: ContentBlocklistCategory.MALWARE_BAZAAR},
			),
		);
	}

	async loadAllBannedFileShas(): Promise<Array<BannedFileShaRow>> {
		return fetchMany<BannedFileShaRow>(LOAD_ALL_BANNED_FILE_SHAS_QUERY.bind({}));
	}

	async banAvatarHash(row: BannedAvatarHashRow): Promise<void> {
		await upsertOne(BannedAvatarHashes.insert({...row, hash_short: row.hash_short.toLowerCase()}));
	}

	async unbanAvatarHash(hashShort: string): Promise<void> {
		await deleteOneOrMany(BannedAvatarHashes.deleteByPk({hash_short: hashShort.toLowerCase()}));
	}

	async loadAllBannedAvatarHashes(): Promise<Array<BannedAvatarHashRow>> {
		return fetchMany<BannedAvatarHashRow>(LOAD_ALL_BANNED_AVATAR_HASHES_QUERY.bind({}));
	}

	async banProfileSubstring(row: BannedProfileSubstringRow): Promise<void> {
		const canonical = canonicalizeStoredPhrase(row.substring);
		if (!canonical) return;
		await upsertOne(BannedProfileSubstrings.insert({...row, substring: canonical}));
	}

	async unbanProfileSubstring(scope: BannedProfileSubstringScope, substring: string): Promise<void> {
		const canonical = canonicalizeStoredPhrase(substring);
		if (!canonical) return;
		await deleteOneOrMany(BannedProfileSubstrings.deleteByPk({scope, substring: canonical}));
	}

	async loadAllBannedProfileSubstrings(): Promise<Array<BannedProfileSubstringRow>> {
		return fetchMany<BannedProfileSubstringRow>(LOAD_ALL_BANNED_PROFILE_SUBSTRINGS_QUERY.bind({}));
	}

	private mapRowToAuditLog(row: AdminAuditLogRow): AdminAuditLog {
		return {
			logId: row.log_id,
			adminUserId: createUserID(row.admin_user_id),
			targetType: row.target_type,
			targetId: row.target_id,
			action: row.action,
			auditLogReason: row.audit_log_reason,
			metadata: row.metadata || new Map(),
			createdAt: row.created_at,
		};
	}
}
