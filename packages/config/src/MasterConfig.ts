// SPDX-License-Identifier: AGPL-3.0-or-later

import type {DerivedEndpoints} from '@fluxer/config/src/EndpointDerivation';

type RuntimeEnv = 'development' | 'production' | 'test';
type DatabaseBackend = 'postgres' | 'cassandra';
export const KV_MODE_NAMES = ['standalone', 'cluster', 'postgres'] as const;
type KVModeName = (typeof KV_MODE_NAMES)[number];
export const STORAGE_BACKEND_NAMES = ['s3', 'filesystem'] as const;
type StorageBackendName = (typeof STORAGE_BACKEND_NAMES)[number];
type PublicScheme = 'http' | 'https';
export const CACHE_PURGE_ADAPTER_NAMES = ['none', 'http', 'controller'] as const;
export type CachePurgeAdapterName = (typeof CACHE_PURGE_ADAPTER_NAMES)[number];
export const ADMIN_ACCESS_MODE_NAMES = ['allow', 'log', 'refuse'] as const;
export type AdminAccessMode = (typeof ADMIN_ACCESS_MODE_NAMES)[number];
export const STORE_PRODUCT_SLOT_NAMES = ['monthly', 'yearly', 'gift_1_month', 'gift_6_month', 'gift_1_year'] as const;
export type StoreProductSlotName = (typeof STORE_PRODUCT_SLOT_NAMES)[number];
export const ACCOUNT_IDENTITY_MODE_NAMES = ['email', 'username'] as const;
type AccountIdentityModeName = (typeof ACCOUNT_IDENTITY_MODE_NAMES)[number];
export const TAG_STYLE_NAMES = ['none', 'random'] as const;
type TagStyleName = (typeof TAG_STYLE_NAMES)[number];
type SmtpTlsModeName = 'implicit' | 'starttls' | 'opportunistic' | 'none';

export interface VoiceTurnServerConfig {
	host: string;
	port: number;
	protocol: 'udp' | 'tcp' | 'tls';
	username?: string;
	credential?: string;
	secret?: string;
	ttl?: number;
}

interface SmtpConfig {
	host: string;
	port: number;
	username: string;
	password: string;
	tls_mode?: SmtpTlsModeName;
	secure?: boolean;
}

interface InstanceBrandingConfig {
	product_name: string;
	icon_url?: string;
	symbol_url?: string;
	logo_url?: string;
	wordmark_url?: string;
	favicon_url?: string;
	favicon_dark_url?: string;
	sign_in_backdrop_url?: string;
	theme_color?: string;
	status_page_url?: string;
	status_page_incident_history_url?: string;
}

export interface MasterConfig {
	env: RuntimeEnv;
	domain: {
		base_domain: string;
		public_origin: string;
		public_scheme: PublicScheme;
		public_port: number;
		static_cdn_domain: string;
		invite_domain: string;
		gift_domain: string;
	};
	endpoint_overrides?: Partial<DerivedEndpoints>;
	endpoints: DerivedEndpoints;
	internal: {
		kv: string;
		kv_mode: KVModeName;
		kv_postgres?: {
			max_connections?: number;
			max_bytes?: number;
		};
		media_proxy: string;
	};
	database: {
		backend: DatabaseBackend;
		cassandra: {
			hosts: Array<string>;
			port: number;
			keyspace: string;
			local_dc: string;
			consistency: string;
			serial_consistency: string;
			username: string;
			password: string;
		};
		postgres: {
			url: string;
			host: string;
			port: number;
			database: string;
			username: string;
			password: string;
			ssl: boolean;
			ssl_ca: string;
			max_connections: number;
			kv_table: string;
			prepared_statements: boolean;
		};
	};
	storage: {
		backend: StorageBackendName;
		root: string;
		uploads_ttl: string;
		read_only: boolean;
	};
	s3?: {
		endpoint: string;
		presigned_url_base?: string;
		force_path_style: boolean;
		region: string;
		access_key_id: string;
		secret_access_key: string;
		buckets: {
			cdn: string;
			uploads: string;
			reports: string;
			harvests: string;
		};
		store_id: string;
		dual_store_enabled: boolean;
		fallback_reads_enabled: boolean;
		fallback?: {
			store_id: string;
			endpoint: string;
			presigned_url_base?: string;
			force_path_style: boolean;
			region: string;
			access_key_id: string;
			secret_access_key: string;
			bucket_map: string;
		};
	};
	services: {
		api: {
			port: number;
			host?: string;
			metrics_port?: number;
			headers_timeout_ms: number;
			request_timeout_ms: number;
			max_inflight_requests: number;
			max_concurrent_form_uploads: number;
			automated_message_deletion_delay_days: number;
			ip_ban_exempt_ips: Array<string>;
			donation_proxy_key: string;
			trusted_callers: Array<{
				name: string;
				key: string;
				buckets: Array<string>;
			}>;
			presigned_attachment_uploads_enabled: boolean;
			presigned_harvest_downloads_enabled: boolean;
			unfurl_ignored_hosts: Array<string>;
			app_origin_aliases: Array<string>;
			discovery_public_endpoint: string;
			discovery_transport_endpoint: string;
			admin_access: {
				session_tokens: AdminAccessMode;
				api_key_max_days: number;
				service_api_key_ids: Array<string>;
			};
			worker?: {
				mode?: 'all_lanes' | 'single_lane' | 'single_task';
				lane?: 'realtime' | 'unfurl' | 'lifecycle' | 'batch' | 'crosspost' | 'email';
				task?: string;
				enable_cron_scheduler?: boolean;
				metrics_port?: number;
				embedded?: boolean;
				lane_concurrency_overrides?: {
					realtime?: number;
					unfurl?: number;
					lifecycle?: number;
					batch?: number;
					crosspost?: number;
					email?: number;
				};
			};
			storage_change_feed?: {
				enabled?: boolean;
				stream?: string;
				skip_buckets?: Array<string>;
			};
			cassandra_write_capture?: {
				mode?: 'off' | 'behind';
				nats_url?: string;
				auth_token?: string;
				stream?: string;
			};
		};
		nats?: {
			core_url?: string;
			jetstream_url?: string;
			auth_token?: string;
		};
		media_proxy: {
			secret_key: string;
			upload_relay: {
				endpoint: string;
				secret_base64: string;
				max_body_bytes: number;
				token_ttl_secs: number;
				keep_direct_countries: Array<string>;
			};
			attachment_urls: {
				secrets_base64: Array<string>;
			};
		};
		gateway: {
			rpc_auth_token?: string;
		};
		admin: {
			secret_key_base: string;
			oauth_client_secret: string;
			session_ttl_hours: number;
			sso: {
				issuer: string;
				client_id: string;
			};
		};
	};
	auth: {
		sudo_mode_secret: string;
		connection_initiation_secret: string;
		profile_pseudonym_secret: string;
		address_hash_secret: string;
		sso_allow_private_addresses: boolean;
		sso: {
			enabled: boolean | null;
			enforced: boolean | null;
			auto_provision: boolean | null;
			issuer: string;
			client_id: string;
			client_secret: string;
			scope: string;
			display_name: string;
			allowed_domains: Array<string>;
		};
		passkeys: {
			rp_name: string;
			rp_id: string;
			additional_allowed_origins: Array<string>;
		};
		vapid: {
			public_key: string;
			private_key: string;
			email: string;
		};
		bluesky: {
			enabled: boolean;
			client_name: string;
			client_uri: string;
			logo_uri: string;
			tos_uri: string;
			policy_uri: string;
			keys: Array<{
				kid: string;
				private_key?: string;
				private_key_path?: string;
			}>;
		};
	};
	integrations: {
		email: {
			enabled: boolean;
			provider: 'smtp' | 'none';
			delivery?: 'off' | 'smtp';
			from_email: string;
			from_name: string;
			reply_to_email: string;
			support_alert_email?: string;
			app_base_url: string;
			webhook_secret?: string;
			smtp?: SmtpConfig;
			outbox_templates?: Array<string>;
			fallback?: {
				domains: Array<string>;
				failover?: boolean;
				smtp: SmtpConfig & {headers?: Record<string, string>};
			};
		};
		voice: {
			enabled: boolean;
			api_key: string;
			api_secret: string;
			url: string;
			internal_url: string;
			bundled?: boolean;
			default_region?: {
				id: string;
				name: string;
				emoji: string;
				latitude: number;
				longitude: number;
			};
			p2p_stun_urls?: Array<string>;
			turn_servers?: Array<VoiceTurnServerConfig>;
			join_allow_private_endpoints?: boolean;
			health_interval_ms?: number;
			participant_sweep_enabled?: boolean;
			participant_sweep_dry_run?: boolean;
			stage_relay_url?: string;
			stage_relay_secret?: string;
		};
		search: {
			engine: 'elasticsearch' | 'meilisearch' | 'none';
			url: string;
			api_key: string;
			username: string;
			password: string;
			tls_reject_unauthorized: boolean;
		};
		stripe: {
			enabled: boolean;
			secret_key: string;
			webhook_secret: string;
			prices?: Record<string, string | undefined>;
			legacy_prices?: Record<string, Array<string> | undefined>;
			gift_max_quantity?: number;
		};
		clamav: {
			enabled: boolean;
			host: string;
			port: number;
			fail_open: boolean;
		};
		klipy: {
			api_key: string;
		};
		youtube: {
			api_key: string;
		};
		unfurl: {
			enabled: boolean;
		};
		cache_purge: {
			adapter: CachePurgeAdapterName;
			http: {
				endpoint: string;
				token: string;
				timeout_ms: number;
			};
			controller: {
				endpoint: string;
				token: string;
				timeout_ms: number;
			};
		};
		blocklist_feeds: {
			enabled?: boolean;
			bucket?: string;
		};
		breached_password_check: {
			enabled?: boolean;
		};
		app_store: {
			enabled: boolean;
			issuer_id?: string;
			key_id?: string;
			private_key?: string;
			private_key_path?: string;
			apps?: Array<{
				bundle_id: string;
				app_apple_id: number;
			}>;
			products?: Record<string, StoreProductSlotName>;
		};
		google_play: {
			enabled: boolean;
			packages?: Array<string>;
			client_email?: string;
			private_key?: string;
			private_key_path?: string;
			service_account_json_path?: string;
			token_uri?: string;
			products?: Record<string, StoreProductSlotName>;
			push_audience?: string;
			push_service_account_email?: string;
			self_service_refunds: boolean;
		};
		store_billing: {
			sandbox_user_ids?: Array<string>;
			sandbox_entitles_all: boolean;
			sandbox_subscriptions: boolean;
		};
	};
	instance: {
		self_hosted: boolean;
		auto_join_invite_code?: string;
		visionaries_guild_id?: string;
		visionaries_guild_visionary_role_id?: string;
		branding: InstanceBrandingConfig;
		setup: {
			configured: boolean;
			token?: string;
			install_method?: string;
			command?: string;
		};
		account_identity: AccountIdentityModeName | null;
		tag_style: TagStyleName | null;
		age_policy: {
			enabled?: boolean;
			restricted_regions?: Array<string>;
		};
	};
	payment_disputes: {
		closure_effective_at?: string;
	};
	operator_pass: {
		now_override?: string;
		labs_guild_id?: string;
		labs_operator_role_id?: string;
		labs_visionary_role_id?: string;
		labs_operators_channel_id?: string;
		release_lists?: string;
		withdrawal_countries?: string;
		localized_prices_enabled?: Partial<Record<string, boolean>>;
		wall_tiers?: string;
		max_quantity?: number;
	};
	dev: {
		relax_registration_rate_limits: boolean;
		disable_rate_limits: boolean;
		test_mode_enabled: boolean;
		test_harness_token?: string;
		validate_responses?: boolean;
	};
	geoip: {
		maxmind_db_path: string;
	};
	proxy: {
		trust_client_ip_header: boolean;
		client_ip_header: string;
	};
	discovery: {
		enabled: boolean;
		min_member_count: number;
	};
	attachment_decay_enabled: boolean;
	deletion_grace_period_hours: number;
	inactivity_deletion_threshold_days?: number;
	report_retention: {
		days: number;
		dry_run: boolean;
	};
}
