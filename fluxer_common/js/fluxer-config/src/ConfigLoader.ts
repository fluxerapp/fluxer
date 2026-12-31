// SPDX-License-Identifier: AGPL-3.0-or-later

import {createECDH} from 'node:crypto';
import path from 'node:path';
import {isConfigObject} from '@fluxer/config/src/config_loader/ConfigObject';
import {buildNamedFluxerEnvOverrides, readEnvValue} from '@fluxer/config/src/config_loader/EnvironmentOverrides';
import {
	buildUrl,
	type DerivedEndpoints,
	deriveEndpointsFromDomain,
	normalizePublicEndpoint,
	parsePublicOrigin,
	parseWebOrigin,
} from '@fluxer/config/src/EndpointDerivation';
import {
	ACCOUNT_IDENTITY_MODE_NAMES,
	ADMIN_ACCESS_MODE_NAMES,
	CACHE_PURGE_ADAPTER_NAMES,
	KV_MODE_NAMES,
	type MasterConfig,
	STORAGE_BACKEND_NAMES,
	TAG_STYLE_NAMES,
} from '@fluxer/config/src/MasterConfig';

let cachedConfig: MasterConfig | null = null;

const MAX_REPORT_RETENTION_DAYS = 36_500;

const DAY_MS = 86_400_000;
const UPLOADS_TTL_PATTERN = /^(\d+)([mhdwMy])$/;
const UPLOADS_TTL_UNIT_MS: Record<string, number> = {
	m: 60_000,
	h: 3_600_000,
	d: DAY_MS,
	w: 7 * DAY_MS,
	M: 30 * DAY_MS,
	y: 365 * DAY_MS,
};

export function parseUploadsTtlMs(value: string): number | null {
	if (value === 'off') {
		return null;
	}
	const match = UPLOADS_TTL_PATTERN.exec(value);
	const ms = match ? Number(match[1]) * (UPLOADS_TTL_UNIT_MS[match[2]] ?? Number.NaN) : Number.NaN;
	if (!Number.isSafeInteger(ms)) {
		throw new Error(
			`FLUXER_STORAGE_UPLOADS_TTL must be a number followed by m, h, d, w, M or y, such as 1d, or off, got ${JSON.stringify(value)}`,
		);
	}
	return ms === 0 ? null : ms;
}

const OFFICIAL_ANDROID_PASSKEY_ORIGINS = [
	'android:apk-key-hash:keSY4bimyLqZQV7bKXgpa2xYuqXi0qZJzsYtp6gpx7w',
	'android:apk-key-hash:Ld4qnT0TfBeHMT3Yu2H0WTwqlxgFs-32uDmwqtLndsk',
];

function defaultConfig(): MasterConfig {
	return {
		env: 'development',
		domain: {
			base_domain: '',
			public_origin: '',
			public_scheme: 'http',
			public_port: 8088,
			static_cdn_domain: '',
			invite_domain: '',
			gift_domain: '',
		},
		endpoints: {
			api: '',
			api_client: '',
			app: '',
			gateway: '',
			media: '',
			static_cdn: '',
			admin: '',
			marketing: '',
			invite: '',
			gift: '',
		},
		internal: {
			kv: 'redis://localhost:6379/0',
			kv_mode: 'standalone',
			media_proxy: 'http://127.0.0.1:8082',
		},
		storage: {
			backend: 's3',
			root: '',
			uploads_ttl: '1d',
			read_only: false,
		},
		database: {
			backend: 'postgres',
			cassandra: {
				hosts: ['127.0.0.1'],
				port: 9042,
				keyspace: 'fluxer',
				local_dc: 'datacenter1',
				consistency: 'local_quorum',
				serial_consistency: 'local_serial',
				username: '',
				password: '',
			},
			postgres: {
				url: '',
				host: '127.0.0.1',
				port: 5432,
				database: 'fluxer',
				username: 'fluxer',
				password: 'fluxer',
				ssl: false,
				ssl_ca: '',
				max_connections: 20,
				kv_table: 'fluxer_kv',
				prepared_statements: true,
			},
		},
		s3: {
			endpoint: 'http://localhost:3900',
			force_path_style: false,
			region: 'local',
			access_key_id: '',
			secret_access_key: '',
			buckets: {
				cdn: 'fluxer',
				uploads: 'fluxer-uploads',
				reports: 'fluxer-reports',
				harvests: 'fluxer-harvests',
			},
			store_id: 'primary',
			dual_store_enabled: false,
			fallback_reads_enabled: false,
		},
		services: {
			api: {
				port: 8080,
				headers_timeout_ms: 30_000,
				request_timeout_ms: 120_000,
				max_inflight_requests: 512,
				max_concurrent_form_uploads: 16,
				automated_message_deletion_delay_days: 7,
				ip_ban_exempt_ips: [],
				trusted_callers: [],
				presigned_attachment_uploads_enabled: false,
				presigned_harvest_downloads_enabled: true,
				unfurl_ignored_hosts: [],
				app_origin_aliases: [],
				discovery_public_endpoint: '',
				discovery_transport_endpoint: '',
				admin_access: {
					session_tokens: 'allow',
					public_port: 'allow',
					api_keys_enabled: true,
					service_accounts_file: '',
					api_key_max_days: 0,
					service_api_key_ids: [],
					operator_socket_enabled: true,
				},
				storage_change_feed: {
					enabled: false,
					stream: 'STORAGE_CHANGES',
				},
			},
			nats: {
				core_url: 'nats://127.0.0.1:4222',
				jetstream_url: 'nats://127.0.0.1:4222',
				auth_token: '',
			},
			media_proxy: {
				secret_key: '',
				internal_keys: [],
				url_signing_keys: [],
				upload_relay: {
					endpoint: 'http://localhost:8088/media',
					secret_base64: '',
					max_body_bytes: 524_288_000,
					token_ttl_secs: 900,
					keep_direct_countries: [],
				},
				attachment_urls: {
					secrets_base64: [],
				},
			},
			gateway: {
				rpc_auth_token: '',
			},
			admin: {
				secret_key_base: '',
				oauth_client_secret: '',
				session_ttl_hours: 168,
				sso: {
					issuer: '',
					client_id: '',
					subjects: [],
					max_auth_age_seconds: 0,
				},
			},
		},
		auth: {
			sudo_mode_secret: '',
			connection_initiation_secret: '',
			profile_pseudonym_secret: '',
			address_hash_secret: '',
			sso_allow_private_addresses: false,
			sso: {
				enabled: null,
				enforced: null,
				auto_provision: null,
				issuer: '',
				client_id: '',
				client_secret: '',
				scope: '',
				display_name: '',
				allowed_domains: [],
				session_lifetime_mode: '',
				session_lifetime_days: null,
			},
			passkeys: {
				rp_name: 'Fluxer',
				rp_id: '',
				additional_allowed_origins: [],
			},
			vapid: {
				public_key: '',
				private_key: '',
				email: '',
			},
			bluesky: {
				enabled: false,
				client_name: 'Fluxer',
				client_uri: '',
				logo_uri: '',
				tos_uri: '',
				policy_uri: '',
				keys: [],
			},
		},
		integrations: {
			email: {
				enabled: false,
				provider: 'none',
				from_email: '',
				from_name: '',
				reply_to_email: '',
				app_base_url: '',
			},
			voice: {
				enabled: false,
				api_key: '',
				api_secret: '',
				url: '',
				internal_url: '',
			},
			search: {
				engine: 'elasticsearch',
				url: 'http://127.0.0.1:9200',
				api_key: '',
				username: '',
				password: '',
				tls_reject_unauthorized: true,
			},
			stripe: {
				enabled: false,
				secret_key: '',
				webhook_secret: '',
				prices: {},
				legacy_prices: {},
			},
			clamav: {
				enabled: false,
				host: '127.0.0.1',
				port: 3310,
				fail_open: false,
			},
			klipy: {
				api_key: '',
			},
			youtube: {
				api_key: '',
			},
			unfurl: {
				enabled: true,
			},
			cache_purge: {
				adapter: 'none',
				http: {
					endpoint: '',
					token: '',
					timeout_ms: 10_000,
				},
				controller: {
					endpoint: '',
					token: '',
					timeout_ms: 10_000,
				},
			},
			blocklist_feeds: {},
			breached_password_check: {},
		},
		instance: {
			self_hosted: false,
			branding: {
				product_name: 'Fluxer',
			},
			setup: {
				configured: false,
			},
			account_identity: null,
			tag_style: null,
			age_policy: {},
		},
		payment_disputes: {},
		dev: {
			relax_registration_rate_limits: false,
			disable_rate_limits: false,
			test_mode_enabled: false,
		},
		geoip: {
			maxmind_db_path: '',
		},
		proxy: {
			trust_client_ip_header: false,
			client_ip_header: 'x-forwarded-for',
		},
		discovery: {
			enabled: true,
			min_member_count: 1,
			applications_paused: false,
		},
		attachment_decay_enabled: true,
		deletion_grace_period_hours: 336,
		report_retention: {
			days: 365,
			dry_run: false,
		},
	};
}

function mergeConfig<T>(base: T, overrides: unknown): T {
	if (!isConfigObject(base) || !isConfigObject(overrides)) {
		return overrides === undefined ? base : (overrides as T);
	}
	const out = new Map(Object.entries(base));
	for (const [key, value] of Object.entries(overrides)) {
		const current = out.get(key);
		out.set(key, isConfigObject(current) && isConfigObject(value) ? mergeConfig(current, value) : value);
	}
	return Object.fromEntries(out) as T;
}

function assertOneOf<T extends string>(value: string, allowed: ReadonlyArray<T>, path: string): asserts value is T {
	if (!allowed.includes(value as T)) {
		throw new Error(`Invalid ${path}: ${value}`);
	}
}

function missingSetting(envName: string): Error {
	const version = process.env.BUILD_VERSION?.trim();
	const image = version ? `image ${version}` : 'this image';
	return new Error(
		`${envName} is required. If .env or the Helm values set it, the stack files or the Helm chart in use are older than ${image} and don't pass it on. Run rexctl upgrade, or upgrade the Helm chart to the same release as the image.`,
	);
}

function requireString(value: string | undefined, envName: string): void {
	if (!value || value.trim().length === 0) {
		throw missingSetting(envName);
	}
}

const DEVELOPMENT_PROFILE_PSEUDONYM_SECRET = 'fluxer-dev-profile-pseudonym-secret';

function applyProfilePseudonymSecret(config: MasterConfig): void {
	if (config.auth.profile_pseudonym_secret.trim().length > 0) {
		return;
	}
	if (config.env === 'production') {
		throw missingSetting('FLUXER_PROFILE_PSEUDONYM_SECRET');
	}
	config.auth.profile_pseudonym_secret = DEVELOPMENT_PROFILE_PSEUDONYM_SECRET;
}

const DEVELOPMENT_ADDRESS_HASH_SECRET = 'fluxer-dev-address-hash-secret';

function applyAddressHashSecret(config: MasterConfig): void {
	if (config.auth.address_hash_secret.trim().length > 0) {
		return;
	}
	if (config.env === 'production') {
		throw missingSetting('FLUXER_ADDRESS_HASH_SECRET');
	}
	config.auth.address_hash_secret = DEVELOPMENT_ADDRESS_HASH_SECRET;
}

function validateSingleEmail(value: string, name: string): void {
	if (value !== '' && !/^[^\s@<>,;"]+@[^\s@<>,;"]+$/.test(value)) {
		throw new Error(`${name} must be a single email address such as support@example.com`);
	}
}

const EMAIL_DOMAIN_PATTERN =
	/^(?=.{1,253}$)(?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?\.)+[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?$/u;
const EMAIL_TEMPLATE_KEY_PATTERN = /^[a-z][a-z0-9_]{0,63}$/u;
const DEFAULT_SMTP_PORT = 587;
const SMTP_HEADER_NAME_PATTERN = /^[\x21-\x39\x3b-\x7e]+$/u;
const SMTP_HEADER_VALUE_PATTERN = /^[\x20-\x7e\t]*$/u;
const SMTP_HEADER_MAX_LINE_LENGTH = 998;
const CORE_SMTP_HEADER_NAMES = new Set([
	'from',
	'to',
	'cc',
	'bcc',
	'subject',
	'reply-to',
	'message-id',
	'date',
	'content-type',
	'mime-version',
]);

function validateSmtpHeaders(headers: unknown, envName: string): void {
	if (headers === undefined) return;
	if (!isConfigObject(headers)) throw new Error(`${envName} must be a JSON object of header names to strings`);
	for (const [name, value] of Object.entries(headers)) {
		if (!SMTP_HEADER_NAME_PATTERN.test(name)) {
			throw new Error(`${envName} header name ${JSON.stringify(name)} is not a valid header field name`);
		}
		if (CORE_SMTP_HEADER_NAMES.has(name.toLowerCase())) {
			throw new Error(`${envName} must not set the ${name} header`);
		}
		if (typeof value !== 'string') throw new Error(`${envName} value of ${name} must be a string`);
		if (!SMTP_HEADER_VALUE_PATTERN.test(value)) {
			throw new Error(`${envName} value of ${name} must be printable ASCII without line breaks`);
		}
		if (name.length + 2 + value.length > SMTP_HEADER_MAX_LINE_LENGTH) {
			throw new Error(`${envName} header ${name} must fit on one ${SMTP_HEADER_MAX_LINE_LENGTH} character line`);
		}
	}
}

function normalizeEmailOutboxConfig(config: MasterConfig): void {
	const templates = config.integrations.email.outbox_templates;
	if (templates === undefined) return;
	const normalized = [...new Set(templates.map((template) => template.trim().toLowerCase()))];
	if (normalized.includes('all') && normalized.length > 1) {
		throw new Error('FLUXER_EMAIL_OUTBOX_TEMPLATES must be either all or a list of email templates');
	}
	for (const template of normalized) {
		if (!EMAIL_TEMPLATE_KEY_PATTERN.test(template)) {
			throw new Error(
				`FLUXER_EMAIL_OUTBOX_TEMPLATES entry ${JSON.stringify(template)} must be an email template such as email_verification`,
			);
		}
	}
	config.integrations.email.outbox_templates = normalized;
}

function normalizeEmailFallbackConfig(config: MasterConfig): void {
	const email = config.integrations.email;
	if (!email.fallback) return;
	const {domains, smtp, failover}: Partial<NonNullable<typeof email.fallback>> = email.fallback;
	if (failover !== undefined) assertBoolean(failover, 'FLUXER_EMAIL_FALLBACK_FAILOVER');
	if (!domains?.length && !smtp && failover !== true) {
		delete email.fallback;
		return;
	}
	const missing = (envName: string) => new Error(`${envName} is required when an email fallback provider is set`);
	if (!domains?.length && failover !== true) throw missing('FLUXER_EMAIL_FALLBACK_DOMAINS');
	if (!smtp?.host?.trim()) throw missing('FLUXER_EMAIL_FALLBACK_SMTP_HOST');
	if (!smtp.username?.trim()) throw missing('FLUXER_EMAIL_FALLBACK_SMTP_USERNAME');
	if (!smtp.password?.trim()) throw missing('FLUXER_EMAIL_FALLBACK_SMTP_PASSWORD');
	const port: unknown = smtp.port ?? DEFAULT_SMTP_PORT;
	assertIntegerInRange(port, 'FLUXER_EMAIL_FALLBACK_SMTP_PORT', 1, 65_535);
	validateSmtpHeaders(smtp.headers, 'FLUXER_EMAIL_FALLBACK_SMTP_HEADERS');
	const normalizedDomains = (domains ?? []).map((domain) => domain.trim().toLowerCase());
	if (normalizedDomains.includes('*') && new Set(normalizedDomains).size > 1) {
		throw new Error('FLUXER_EMAIL_FALLBACK_DOMAINS must be either * or a list of domains');
	}
	if (failover === true && normalizedDomains.includes('*')) {
		throw new Error(
			'FLUXER_EMAIL_FALLBACK_FAILOVER needs a primary relay, so FLUXER_EMAIL_FALLBACK_DOMAINS cannot be *',
		);
	}
	for (const domain of normalizedDomains) {
		if (domain !== '*' && !EMAIL_DOMAIN_PATTERN.test(domain)) {
			throw new Error(
				`FLUXER_EMAIL_FALLBACK_DOMAINS entry ${JSON.stringify(domain)} must be a domain such as gmail.com`,
			);
		}
	}
	email.fallback = {
		domains: [...new Set(normalizedDomains)],
		failover: failover === true,
		smtp: {...smtp, port},
	};
}

function validateUploadRelaySecret(value: string): void {
	const trimmed = value.trim();
	if (trimmed.length === 0) {
		throw missingSetting('FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SECRET_BASE64');
	}
	if (!/^[A-Za-z0-9+/]+={0,2}$/u.test(trimmed)) {
		throw new Error('FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SECRET_BASE64 must be base64');
	}
	if (Buffer.from(trimmed, 'base64').length < 32) {
		throw new Error('FLUXER_MEDIA_PROXY_UPLOAD_RELAY_SECRET_BASE64 must decode to at least 32 bytes');
	}
}

interface MediaProxyKey {
	id: string;
	secret: string;
}

type MediaProxyKeyRing = [MediaProxyKey, ...Array<MediaProxyKey>];

const MEDIA_PROXY_KEY_ID = /^[A-Za-z0-9._-]{1,32}$/u;
const MEDIA_PROXY_KEY_MIN_LENGTH = 32;

function resolveMediaProxyKeyRing(entries: Array<string>, legacySecret: string, envName: string): MediaProxyKeyRing {
	const keys: Array<MediaProxyKey> = [];
	for (const raw of entries) {
		const entry = raw.trim();
		if (entry.length === 0) {
			continue;
		}
		const separator = entry.indexOf(':');
		if (separator < 0) {
			throw new Error(`${envName} entries must look like id:secret`);
		}
		const id = entry.slice(0, separator).trim();
		const secret = entry.slice(separator + 1).trim();
		if (!MEDIA_PROXY_KEY_ID.test(id)) {
			throw new Error(`${envName} key ids must be 1 to 32 letters, digits, dots, dashes or underscores`);
		}
		if (secret.length < MEDIA_PROXY_KEY_MIN_LENGTH && !(id === 'legacy' && secret.length > 0)) {
			throw new Error(`${envName} key ${id} must be at least ${MEDIA_PROXY_KEY_MIN_LENGTH} characters`);
		}
		if (keys.some((key) => key.id === id)) {
			throw new Error(`${envName} has key ${id} twice`);
		}
		keys.push({id, secret});
	}
	const [first, ...rest] = keys;
	if (first) {
		return [first, ...rest];
	}
	const legacy = legacySecret.trim();
	if (legacy.length === 0) {
		throw missingSetting(`${envName} or FLUXER_MEDIA_PROXY_SECRET_KEY`);
	}
	return [{id: 'legacy', secret: legacy}];
}

export function resolveMediaProxyInternalKeys(config: MasterConfig): MediaProxyKeyRing {
	const mediaProxy = config.services.media_proxy;
	return resolveMediaProxyKeyRing(mediaProxy.internal_keys, mediaProxy.secret_key, 'FLUXER_MEDIA_PROXY_INTERNAL_KEYS');
}

export function resolveMediaProxyUrlSigningKeys(config: MasterConfig): MediaProxyKeyRing {
	const mediaProxy = config.services.media_proxy;
	return resolveMediaProxyKeyRing(
		mediaProxy.url_signing_keys,
		mediaProxy.secret_key,
		'FLUXER_MEDIA_PROXY_URL_SIGNING_KEYS',
	);
}

function isCanonicalStandardBase64(value: string): boolean {
	if (!/^[A-Za-z0-9+/]+={0,2}$/u.test(value)) {
		return false;
	}
	return Buffer.from(value, 'base64').toString('base64') === value;
}

function validateAttachmentUrlSecrets(values: Array<string>): void {
	for (const value of values) {
		const trimmed = value.trim();
		if (trimmed.length === 0) {
			continue;
		}
		if (!isCanonicalStandardBase64(trimmed)) {
			throw new Error('FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64 entries must be standard base64');
		}
		if (Buffer.from(trimmed, 'base64').length < 32) {
			throw new Error('FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64 entries must decode to at least 32 bytes');
		}
	}
}

function assertBoolean(value: unknown, envName: string): asserts value is boolean {
	if (typeof value !== 'boolean') {
		throw new Error(`${envName} must be true or false`);
	}
}

function assertIntegerInRange(value: unknown, envName: string, min: number, max: number): asserts value is number {
	if (typeof value !== 'number' || !Number.isInteger(value) || value < min || value > max) {
		throw new Error(`${envName} must be an integer between ${min} and ${max}`);
	}
}

function validateAdminApiKeyLimits(config: MasterConfig): void {
	const {api_key_max_days, service_api_key_ids, api_keys_enabled, service_accounts_file} =
		config.services.api.admin_access;
	assertBoolean(api_keys_enabled, 'FLUXER_API_ADMIN_KEYS_ENABLED');
	if (typeof service_accounts_file !== 'string' || (service_accounts_file && !config.services.api.admin_port)) {
		throw new Error('FLUXER_API_ADMIN_SERVICE_ACCOUNTS_FILE needs FLUXER_API_ADMIN_PORT');
	}
	assertIntegerInRange(api_key_max_days, 'FLUXER_API_ADMIN_KEY_MAX_DAYS', 0, 365);
	if (!Array.isArray(service_api_key_ids) || service_api_key_ids.some((id) => !/^[1-9][0-9]{0,19}$/.test(id))) {
		throw new Error('FLUXER_API_ADMIN_SERVICE_KEY_IDS must be admin API key IDs separated by commas');
	}
}

function validateAdminSsoPins(config: MasterConfig): void {
	const {subjects, max_auth_age_seconds} = config.services.admin.sso;
	if (!Array.isArray(subjects) || subjects.some((entry) => !/^[1-9][0-9]{0,19}:\S+$/.test(entry))) {
		throw new Error(
			'FLUXER_ADMIN_SSO_SUBJECTS must be pairs of a Fluxer account ID, a colon and a provider subject, separated by commas',
		);
	}
	assertIntegerInRange(max_auth_age_seconds, 'FLUXER_ADMIN_SSO_MAX_AUTH_AGE_SECONDS', 0, 3600);
}

function validateApiAdminPort(config: MasterConfig): void {
	const {port, metrics_port, admin_port, admin_access} = config.services.api;
	assertOneOf(admin_access.public_port, ADMIN_ACCESS_MODE_NAMES, 'FLUXER_API_ADMIN_ON_PUBLIC_PORT');
	if (admin_port === undefined) {
		if (admin_access.public_port !== 'allow') {
			throw new Error('FLUXER_API_ADMIN_ON_PUBLIC_PORT other than allow needs FLUXER_API_ADMIN_PORT');
		}
		return;
	}
	assertIntegerInRange(admin_port, 'FLUXER_API_ADMIN_PORT', 1, 65_535);
	if (admin_port === port || admin_port === metrics_port) {
		throw new Error('FLUXER_API_ADMIN_PORT must differ from FLUXER_API_PORT and FLUXER_API_METRICS_PORT');
	}
}

function validateApiMetricsPort(config: MasterConfig): void {
	const metricsPort = config.services.api.metrics_port;
	if (metricsPort === undefined) {
		return;
	}
	assertIntegerInRange(metricsPort, 'FLUXER_API_METRICS_PORT', 1, 65_535);
	if (metricsPort === config.services.api.port) {
		throw new Error('FLUXER_API_METRICS_PORT must differ from FLUXER_API_PORT');
	}
}

function assertIdentifier(value: string, envName: string): void {
	if (!/^[A-Za-z_][A-Za-z0-9_]*$/u.test(value)) {
		throw new Error(`${envName} must be a safe Postgres identifier`);
	}
}

const VAPID_REMEDY =
	'Run rexctl doctor --fix to make a new pair. Browsers that have notifications on subscribe again on their next visit.';

function vapidMismatch(): Error {
	return new Error(`FLUXER_VAPID_PRIVATE_KEY does not match FLUXER_VAPID_PUBLIC_KEY. ${VAPID_REMEDY}`);
}

function decodeVapidKey(value: string): Buffer | null {
	const trimmed = value.trim();
	if (!/^[A-Za-z0-9_+/-]+={0,2}$/u.test(trimmed)) {
		return null;
	}
	return Buffer.from(trimmed.replace(/=+$/u, ''), 'base64url');
}

function validateVapidConfig(config: MasterConfig): void {
	requireString(config.auth.vapid.public_key, 'FLUXER_VAPID_PUBLIC_KEY');
	requireString(config.auth.vapid.private_key, 'FLUXER_VAPID_PRIVATE_KEY');
	const pub = decodeVapidKey(config.auth.vapid.public_key);
	const priv = decodeVapidKey(config.auth.vapid.private_key);
	if (pub == null || pub.length !== 65 || pub[0] !== 0x04) {
		throw new Error(
			`FLUXER_VAPID_PUBLIC_KEY must be the base64url 65-byte uncompressed P-256 point, with no quotes or spaces. ${VAPID_REMEDY}`,
		);
	}
	if (priv == null || priv.length !== 32) {
		throw new Error(
			`FLUXER_VAPID_PRIVATE_KEY must be the base64url 32-byte P-256 scalar, with no quotes or spaces. ${VAPID_REMEDY}`,
		);
	}
	let derived: Buffer;
	try {
		const curve = createECDH('prime256v1');
		curve.setPrivateKey(priv);
		derived = curve.getPublicKey();
	} catch {
		throw vapidMismatch();
	}
	if (!derived.equals(pub)) {
		throw vapidMismatch();
	}
}

function validatePostgresConfig(config: MasterConfig): void {
	const postgres = config.database.postgres;
	assertIntegerInRange(postgres.port, 'FLUXER_POSTGRES_PORT', 1, 65535);
	assertIntegerInRange(postgres.max_connections, 'FLUXER_POSTGRES_MAX_CONNECTIONS', 1, 1000);
	assertBoolean(postgres.ssl, 'FLUXER_POSTGRES_SSL');
	assertIdentifier(postgres.kv_table, 'FLUXER_POSTGRES_KV_TABLE');
	assertBoolean(postgres.prepared_statements, 'FLUXER_POSTGRES_PREPARED_STATEMENTS');
	if (config.env !== 'production' || config.database.backend !== 'postgres') {
		return;
	}
	if (!postgres.url) {
		requireString(postgres.host, 'FLUXER_POSTGRES_HOST');
		requireString(postgres.database, 'FLUXER_POSTGRES_DATABASE');
		requireString(postgres.username, 'FLUXER_POSTGRES_USERNAME');
		requireString(postgres.password, 'FLUXER_POSTGRES_PASSWORD');
		if (['127.0.0.1', 'localhost'].includes(postgres.host.trim().toLowerCase())) {
			throw new Error('FLUXER_POSTGRES_HOST must be explicitly configured for production');
		}
		if (postgres.password === 'fluxer') {
			throw new Error('FLUXER_POSTGRES_PASSWORD must not use the development default in production');
		}
	}
	if (!postgres.ssl && !config.instance.self_hosted) {
		throw new Error('FLUXER_POSTGRES_SSL must be true in production');
	}
}

function validateApiWorkerConfig(config: MasterConfig): void {
	const worker = config.services.api?.worker;
	if (!worker) {
		return;
	}
	if (worker.mode !== undefined) {
		assertOneOf(worker.mode, ['all_lanes', 'single_lane', 'single_task'], 'FLUXER_API_WORKER_MODE');
	}
	if (worker.lane !== undefined) {
		assertOneOf(
			worker.lane,
			['realtime', 'unfurl', 'lifecycle', 'batch', 'crosspost', 'email'],
			'FLUXER_API_WORKER_LANE',
		);
	}
	if (worker.mode === 'single_task') {
		requireString(worker.task, 'FLUXER_API_WORKER_TASK');
	}
}

function validateReportRetentionConfig(config: MasterConfig): void {
	const retention = config.report_retention;
	assertIntegerInRange(retention.days, 'FLUXER_REPORT_RETENTION_DAYS', 1, MAX_REPORT_RETENTION_DAYS);
	assertBoolean(retention.dry_run, 'FLUXER_REPORT_RETENTION_DRY_RUN');
}

function validateStorageConfig(config: MasterConfig): void {
	const storage = config.storage;
	assertOneOf(storage.backend, STORAGE_BACKEND_NAMES, 'FLUXER_STORAGE_BACKEND');
	assertBoolean(storage.read_only, 'FLUXER_STORAGE_READ_ONLY');
	if (storage.backend === 's3') {
		requireString(config.s3?.access_key_id, 'FLUXER_S3_ACCESS_KEY_ID');
		requireString(config.s3?.secret_access_key, 'FLUXER_S3_SECRET_ACCESS_KEY');
		validateDualStoreConfig(config);
		return;
	}
	requireString(storage.root, 'FLUXER_STORAGE_ROOT');
	if (!path.isAbsolute(storage.root)) {
		throw new Error('FLUXER_STORAGE_ROOT must be an absolute path');
	}
	parseUploadsTtlMs(storage.uploads_ttl);
}

function validateDualStoreConfig(config: MasterConfig): void {
	const s3 = config.s3;
	if (!s3) return;
	assertBoolean(s3.dual_store_enabled, 'FLUXER_S3_DUAL_STORE_ENABLED');
	assertBoolean(s3.fallback_reads_enabled, 'FLUXER_S3_FALLBACK_READS_ENABLED');
	requireString(s3.store_id, 'FLUXER_S3_STORE_ID');
	if (!s3.dual_store_enabled) return;
	const fallback = s3.fallback;
	if (!fallback) {
		throw new Error('FLUXER_S3_DUAL_STORE_ENABLED needs FLUXER_S3_FALLBACK_* settings');
	}
	requireString(fallback.store_id, 'FLUXER_S3_FALLBACK_STORE_ID');
	requireString(fallback.endpoint, 'FLUXER_S3_FALLBACK_ENDPOINT');
	requireString(fallback.region, 'FLUXER_S3_FALLBACK_REGION');
	requireString(fallback.access_key_id, 'FLUXER_S3_FALLBACK_ACCESS_KEY_ID');
	requireString(fallback.secret_access_key, 'FLUXER_S3_FALLBACK_SECRET_ACCESS_KEY');
	requireString(fallback.bucket_map, 'FLUXER_S3_FALLBACK_BUCKET_MAP');
	if (fallback.store_id === s3.store_id) {
		throw new Error('FLUXER_S3_FALLBACK_STORE_ID must differ from FLUXER_S3_STORE_ID');
	}
}

function validateKVConfig(config: MasterConfig): void {
	assertOneOf(config.internal.kv_mode, KV_MODE_NAMES, 'FLUXER_KV_MODE');
	const pool = config.internal.kv_postgres;
	if (pool?.max_connections !== undefined) {
		assertIntegerInRange(pool.max_connections, 'FLUXER_KV_POSTGRES_MAX_CONNECTIONS', 1, 1000);
	}
	if (pool?.max_bytes !== undefined) {
		assertIntegerInRange(pool.max_bytes, 'FLUXER_KV_POSTGRES_MAX_BYTES', 1, Number.MAX_SAFE_INTEGER);
	}
	if (config.internal.kv_mode === 'postgres' && config.database.backend !== 'postgres') {
		throw new Error(
			'FLUXER_KV_MODE=postgres keeps key-value data in the main Postgres database, so FLUXER_DATABASE_BACKEND must be postgres',
		);
	}
}

function validateStorageChangeFeedConfig(config: MasterConfig): void {
	const feed = config.services.api?.storage_change_feed;
	if (!feed?.enabled) {
		return;
	}
	if (feed.stream === undefined || !/^[A-Za-z0-9_-]+$/u.test(feed.stream)) {
		throw new Error(
			'FLUXER_API_STORAGE_CHANGE_FEED_STREAM must be letters, digits, underscores or hyphens when the storage change feed is enabled',
		);
	}
}

function validateCassandraWriteCaptureConfig(config: MasterConfig): void {
	const capture = config.services.api?.cassandra_write_capture;
	if (capture?.mode === undefined) {
		return;
	}
	assertOneOf(capture.mode, ['off', 'behind'], 'FLUXER_CASSANDRA_CAPTURE_MODE');
	if (capture.mode === 'off') {
		return;
	}
	if (config.database.backend !== 'cassandra') {
		throw new Error('FLUXER_CASSANDRA_CAPTURE_MODE needs FLUXER_DATABASE_BACKEND=cassandra');
	}
	if (!capture.nats_url) {
		throw new Error(
			`FLUXER_CASSANDRA_CAPTURE_NATS_URL is required when FLUXER_CASSANDRA_CAPTURE_MODE is ${capture.mode}`,
		);
	}
	if (capture.stream !== undefined && !/^[A-Za-z0-9_-]+$/u.test(capture.stream)) {
		throw new Error('FLUXER_CASSANDRA_CAPTURE_STREAM must be letters, digits, underscores or hyphens');
	}
}

function normalizeAppOriginAliases(config: MasterConfig): void {
	const api = config.services.api;
	api.app_origin_aliases = [
		...new Set(
			api.app_origin_aliases.map((alias, index) => {
				const origin = parseWebOrigin(alias);
				if (!origin) {
					throw new Error(`FLUXER_APP_ORIGIN_ALIASES entry ${index + 1} must be an HTTP(S) origin`);
				}
				return origin.origin;
			}),
		),
	];
}

function validateCachePurgeTarget(
	target: {endpoint: string; token: string; timeout_ms: number},
	envPrefix: string,
	protocols: ReadonlyArray<string>,
): void {
	requireString(target.endpoint, `${envPrefix}_ENDPOINT`);
	const endpoint = URL.parse(target.endpoint);
	if (
		endpoint === null ||
		!protocols.includes(endpoint.protocol) ||
		endpoint.username !== '' ||
		endpoint.password !== ''
	) {
		const schemes = protocols.map((protocol) => protocol.slice(0, -1)).join(' or ');
		throw new Error(`${envPrefix}_ENDPOINT must be an absolute ${schemes} URL without credentials`);
	}
	requireString(target.token, `${envPrefix}_TOKEN`);
	if (!/^[\x21-\x7e]+$/u.test(target.token)) {
		throw new Error(`${envPrefix}_TOKEN must contain only visible ASCII characters`);
	}
	assertIntegerInRange(target.timeout_ms, `${envPrefix}_TIMEOUT_MS`, 1_000, 10_000);
}

function validateCachePurgeConfig(config: MasterConfig): void {
	const cachePurge = config.integrations.cache_purge;
	if (cachePurge.adapter === 'http') {
		validateCachePurgeTarget(cachePurge.http, 'FLUXER_CACHE_PURGE_HTTP', ['http:', 'https:']);
	}
	if (cachePurge.adapter === 'controller') {
		validateCachePurgeTarget(cachePurge.controller, 'FLUXER_CACHE_PURGE_CONTROLLER', ['https:']);
	}
}

const AGE_POLICY_REGION_PATTERN = /^[A-Z]{2}(?:-[A-Z0-9]{1,3})?$/u;

function normalizeAgePolicyRegions(regions: Array<string> | undefined, envName: string): Array<string> | undefined {
	if (regions === undefined) return undefined;
	const normalized = regions.map((region) => region.trim().toUpperCase());
	for (const region of normalized) {
		if (!AGE_POLICY_REGION_PATTERN.test(region)) {
			throw new Error(
				`${envName} entry ${JSON.stringify(region)} must be a country code such as GB or a country and region code such as US-CA`,
			);
		}
	}
	return [...new Set(normalized)];
}

function normalizeAgePolicyConfig(config: MasterConfig): void {
	const agePolicy = config.instance.age_policy;
	if (agePolicy.enabled !== undefined) {
		assertBoolean(agePolicy.enabled, 'FLUXER_AGE_POLICY_ENABLED');
	}
	config.instance.age_policy = {
		enabled: agePolicy.enabled,
		restricted_regions: normalizeAgePolicyRegions(agePolicy.restricted_regions, 'FLUXER_AGE_POLICY_RESTRICTED_REGIONS'),
	};
}

function validateDomain(value: string, envName: string): void {
	if (value === '') return;
	const parsed = URL.parse(`http://${value}/`);
	const hasPort = value.startsWith('[') ? !value.endsWith(']') : value.includes(':');
	if (
		!parsed ||
		hasPort ||
		/[\s\p{Cc}/\\?#@%]/u.test(value) ||
		!parsed.hostname ||
		parsed.port ||
		parsed.username ||
		parsed.password ||
		parsed.pathname !== '/' ||
		parsed.search ||
		parsed.hash
	) {
		throw new Error(`${envName} must be a hostname without a scheme, port, credentials, or path`);
	}
}

function trimEndpointSlashes(endpoints: DerivedEndpoints): DerivedEndpoints {
	const trimmed = {...endpoints};
	for (const key of Object.keys(trimmed) as Array<keyof DerivedEndpoints>) {
		const value = trimmed[key];
		if (typeof value === 'string') trimmed[key] = value.replace(/\/+$/u, '');
	}
	return trimmed;
}

function validatePublicEndpoints(endpoints: DerivedEndpoints): void {
	for (const [key, value] of Object.entries(endpoints)) {
		const envName = `FLUXER_${key.toUpperCase()}_ENDPOINT`;
		requireString(value, envName);
		const gateway = key === 'gateway';
		const parsed = URL.parse(value);
		if (parsed?.port === '0') throw new Error(`${envName} must not use port 0`);
		const authority = /^[a-z]+:\/\/([^/?#]+)/i.exec(value)?.[1];
		const allowedProtocols = gateway ? ['ws:', 'wss:'] : ['http:', 'https:'];
		if (
			!parsed ||
			!authority ||
			!allowedProtocols.includes(parsed.protocol) ||
			!parsed.hostname ||
			/[\s\p{Cc}\\]/u.test(value) ||
			authority.includes('@') ||
			authority.endsWith(':') ||
			value.includes('#') ||
			(!gateway && value.includes('?'))
		) {
			const expected = gateway
				? 'ws/wss URL without credentials or a fragment'
				: 'http/https base URL without credentials, a query, or a fragment';
			throw new Error(`${envName} must be an absolute ${expected}`);
		}
	}
}

function normalizeConfig(config: MasterConfig): MasterConfig {
	assertOneOf(config.env, ['development', 'production', 'test'], 'FLUXER_ENV');
	assertOneOf(config.domain.public_scheme, ['http', 'https'], 'FLUXER_PUBLIC_SCHEME');
	assertOneOf(config.database.backend, ['postgres', 'cassandra'], 'FLUXER_DATABASE_BACKEND');
	assertOneOf(config.integrations.email.provider, ['smtp', 'none'], 'FLUXER_EMAIL_PROVIDER');
	if (config.integrations.email.delivery !== undefined) {
		assertOneOf(config.integrations.email.delivery, ['off', 'smtp'], 'FLUXER_EMAIL_DELIVERY');
	}
	assertOneOf(config.integrations.search.engine, ['elasticsearch', 'meilisearch', 'none'], 'FLUXER_SEARCH_ENGINE');
	assertOneOf(config.integrations.cache_purge.adapter, CACHE_PURGE_ADAPTER_NAMES, 'FLUXER_CACHE_PURGE_ADAPTER');
	assertOneOf(
		config.services.api.admin_access.session_tokens,
		ADMIN_ACCESS_MODE_NAMES,
		'FLUXER_API_ADMIN_SESSION_TOKENS',
	);
	validateAdminApiKeyLimits(config);
	assertBoolean(config.services.api.admin_access.operator_socket_enabled, 'FLUXER_OPERATOR_SOCKET_ENABLED');
	validateApiAdminPort(config);
	if (config.instance.tag_style !== null) {
		assertOneOf(config.instance.tag_style, TAG_STYLE_NAMES, 'FLUXER_TAG_STYLE');
	}
	if (config.instance.account_identity !== null) {
		assertOneOf(config.instance.account_identity, ACCOUNT_IDENTITY_MODE_NAMES, 'FLUXER_ACCOUNT_IDENTITY');
	}
	validatePostgresConfig(config);
	validateKVConfig(config);
	validateStorageConfig(config);
	validateApiWorkerConfig(config);
	validateStorageChangeFeedConfig(config);
	validateCassandraWriteCaptureConfig(config);
	validateReportRetentionConfig(config);
	validateCachePurgeConfig(config);
	validateSingleEmail(config.integrations.email.reply_to_email, 'FLUXER_EMAIL_REPLY_TO_EMAIL');
	validateSingleEmail(config.integrations.email.support_alert_email ?? '', 'FLUXER_EMAIL_SUPPORT_ALERT_EMAIL');
	validateSmtpHeaders(config.integrations.email.smtp?.headers, 'FLUXER_EMAIL_SMTP_HEADERS');
	normalizeEmailFallbackConfig(config);
	normalizeEmailOutboxConfig(config);
	normalizeAppOriginAliases(config);
	normalizeAgePolicyConfig(config);
	validateApiMetricsPort(config);
	assertIntegerInRange(config.services.api.max_inflight_requests, 'FLUXER_API_MAX_INFLIGHT_REQUESTS', 1, 100_000);
	assertIntegerInRange(
		config.services.api.max_concurrent_form_uploads,
		'FLUXER_API_MAX_CONCURRENT_FORM_UPLOADS',
		1,
		10_000,
	);
	assertIntegerInRange(
		config.services.api.automated_message_deletion_delay_days,
		'FLUXER_API_AUTOMATED_MESSAGE_DELETION_DELAY_DAYS',
		1,
		365,
	);
	assertIntegerInRange(config.services.api.headers_timeout_ms, 'FLUXER_API_HEADERS_TIMEOUT_MS', 1_000, 3_600_000);
	assertIntegerInRange(config.services.api.request_timeout_ms, 'FLUXER_API_REQUEST_TIMEOUT_MS', 1_000, 3_600_000);
	assertIntegerInRange(config.domain.public_port, 'FLUXER_PUBLIC_PORT', 1, 65_535);
	requireString(config.domain.base_domain, 'FLUXER_BASE_DOMAIN');
	for (const key of ['base_domain', 'static_cdn_domain', 'invite_domain', 'gift_domain'] as const) {
		validateDomain(config.domain[key], `FLUXER_${key.toUpperCase()}`);
	}
	requireString(config.auth.sudo_mode_secret, 'FLUXER_SUDO_MODE_SECRET');
	requireString(config.auth.connection_initiation_secret, 'FLUXER_CONNECTION_INITIATION_SECRET');
	applyProfilePseudonymSecret(config);
	applyAddressHashSecret(config);
	validateVapidConfig(config);
	resolveMediaProxyInternalKeys(config);
	resolveMediaProxyUrlSigningKeys(config);
	validateUploadRelaySecret(config.services.media_proxy.upload_relay.secret_base64);
	validateAttachmentUrlSecrets(config.services.media_proxy.attachment_urls.secrets_base64);
	requireString(config.services.admin.secret_key_base, 'FLUXER_ADMIN_SECRET_KEY_BASE');
	requireString(config.services.admin.oauth_client_secret, 'FLUXER_ADMIN_OAUTH_CLIENT_SECRET');
	assertIntegerInRange(config.services.admin.session_ttl_hours, 'FLUXER_ADMIN_SESSION_TTL_HOURS', 1, 168);
	validateAdminSsoPins(config);
	requireString(config.services.gateway.rpc_auth_token, 'FLUXER_GATEWAY_RPC_AUTH_TOKEN');
	return config;
}

function applySelfHostedEnvDefault(config: MasterConfig, explicitEnv: string | undefined): MasterConfig {
	if (explicitEnv !== undefined || !config.instance.self_hosted) {
		return config;
	}
	return {...config, env: 'production'};
}

function applyPublicOrigin(config: MasterConfig): MasterConfig {
	const raw = config.domain.public_origin;
	if (raw.trim().length === 0 && !/\p{Cc}/u.test(raw)) {
		return config;
	}
	const origin = parsePublicOrigin(raw);
	if (!origin) {
		throw new Error(
			'FLUXER_PUBLIC_ORIGIN must be a scheme, host and optional port such as https://chat.example.com:8443',
		);
	}
	return {
		...config,
		domain: {
			...config.domain,
			base_domain: origin.base_domain,
			public_scheme: origin.public_scheme,
			public_port: origin.public_port,
		},
	};
}

function applyPublicPort(config: MasterConfig, endpoints: DerivedEndpoints): MasterConfig {
	const {base_domain, public_port} = config.domain;
	const comparisonHost = new URL(buildUrl('http', base_domain)).hostname;
	const normalize = (url: string) => normalizePublicEndpoint(url, comparisonHost, public_port);
	const normalizeOptional = (url: string | undefined) => (url === undefined ? undefined : normalize(url));
	const normalizedEndpoints = {...endpoints};
	for (const key of Object.keys(normalizedEndpoints) as Array<keyof DerivedEndpoints>) {
		normalizedEndpoints[key] = normalize(normalizedEndpoints[key]);
	}
	const {bluesky, passkeys} = config.auth;
	const {branding} = config.instance;
	const {email, voice} = config.integrations;
	return {
		...config,
		domain: {
			...config.domain,
			public_origin: buildUrl(config.domain.public_scheme, base_domain, public_port),
		},
		endpoints: normalizedEndpoints,
		s3: config.s3 && {
			...config.s3,
			presigned_url_base: normalizeOptional(config.s3.presigned_url_base),
			fallback: config.s3.fallback && {
				...config.s3.fallback,
				presigned_url_base: normalizeOptional(config.s3.fallback.presigned_url_base),
			},
		},
		services: {
			...config.services,
			media_proxy: {
				...config.services.media_proxy,
				upload_relay: {
					...config.services.media_proxy.upload_relay,
					endpoint: normalize(config.services.media_proxy.upload_relay.endpoint),
				},
			},
		},
		auth: {
			...config.auth,
			passkeys: {
				...passkeys,
				additional_allowed_origins: passkeys.additional_allowed_origins.map(normalize),
			},
			bluesky: {
				...bluesky,
				client_uri: normalize(bluesky.client_uri),
				logo_uri: normalize(bluesky.logo_uri),
				tos_uri: normalize(bluesky.tos_uri),
				policy_uri: normalize(bluesky.policy_uri),
			},
		},
		integrations: {
			...config.integrations,
			email: {...email, app_base_url: normalize(email.app_base_url)},
			voice: {...voice, url: normalize(voice.url)},
		},
		instance: {
			...config.instance,
			branding: {
				...branding,
				icon_url: normalizeOptional(branding.icon_url),
				symbol_url: normalizeOptional(branding.symbol_url),
				logo_url: normalizeOptional(branding.logo_url),
				wordmark_url: normalizeOptional(branding.wordmark_url),
				favicon_url: normalizeOptional(branding.favicon_url),
				favicon_dark_url: normalizeOptional(branding.favicon_dark_url),
				sign_in_backdrop_url: normalizeOptional(branding.sign_in_backdrop_url),
				status_page_url: normalizeOptional(branding.status_page_url),
				status_page_incident_history_url: normalizeOptional(branding.status_page_incident_history_url),
			},
		},
	};
}

function normalizePasskeyOrigin(origin: string, index: number): string {
	const webOrigin = parseWebOrigin(origin);
	if (webOrigin) {
		return webOrigin.origin;
	}
	const fingerprint = /^android:apk-key-hash:([A-Za-z0-9_-]{43})$/.exec(origin)?.[1];
	if (fingerprint) {
		const bytes = Buffer.from(fingerprint, 'base64url');
		if (bytes.length === 32 && bytes.toString('base64url') === fingerprint) {
			return origin;
		}
	}
	throw new Error(
		`FLUXER_PASSKEY_ADDITIONAL_ALLOWED_ORIGINS entry ${index + 1} must be an HTTP(S) origin or a canonical Android signing-certificate origin`,
	);
}

function normalizePasskeys(config: MasterConfig, useDefaultOrigins: boolean): void {
	const passkeys = config.auth.passkeys;
	passkeys.additional_allowed_origins = passkeys.additional_allowed_origins.map(normalizePasskeyOrigin);
	if (passkeys.rp_id.trim().length === 0) {
		passkeys.rp_id = config.domain.base_domain;
	}
	if (useDefaultOrigins || passkeys.additional_allowed_origins.length === 0) {
		passkeys.additional_allowed_origins = [
			...new Set([...passkeys.additional_allowed_origins, new URL(config.endpoints.app).origin]),
		];
	}
	passkeys.additional_allowed_origins = [
		...new Set([...passkeys.additional_allowed_origins, ...OFFICIAL_ANDROID_PASSKEY_ORIGINS]),
	];
}

export async function loadConfig(): Promise<MasterConfig> {
	if (cachedConfig) {
		return cachedConfig;
	}
	const overrides = buildNamedFluxerEnvOverrides(process.env);
	const merged = applySelfHostedEnvDefault(
		applyPublicOrigin(mergeConfig(defaultConfig(), overrides)),
		readEnvValue(process.env, 'FLUXER_ENV'),
	);
	const normalized = normalizeConfig(merged);
	const derived = deriveEndpointsFromDomain(normalized.domain);
	const endpoints = trimEndpointSlashes({...derived, ...(normalized.endpoint_overrides ?? {})});
	validatePublicEndpoints(endpoints);
	const withPublicPort = applyPublicPort(normalized, endpoints);
	normalizePasskeys(
		withPublicPort,
		readEnvValue(process.env, 'FLUXER_PASSKEY_ADDITIONAL_ALLOWED_ORIGINS') === undefined,
	);
	cachedConfig = withPublicPort;
	return cachedConfig;
}

export function resetConfig(): void {
	cachedConfig = null;
}
