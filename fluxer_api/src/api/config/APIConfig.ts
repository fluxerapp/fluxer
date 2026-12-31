// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AdminServiceAccounts} from '@app/api/admin/AdminServiceAccounts';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {
	AdminAccessMode,
	CachePurgeAdapterName,
	VoiceDirectTurnConfig,
	VoiceTurnServerConfig,
} from '@fluxer/config/src/MasterConfig';
import type {AccountIdentityMode, TagStyle} from '@fluxer/constants/src/AccountIdentityConstants';
import type {SmtpTlsMode} from '@fluxer/constants/src/SmtpConstants';
import type {GeoEntry} from '@fluxer/schema/src/domains/geolocation/GeolocationSchemas';
import type {InstallMethod} from '@fluxer/schema/src/domains/instance/InstanceSchemas';
import type {CassandraConsistencyName, CassandraSerialConsistencyName} from '@pkgs/cassandra/src/Client';

export type APIWorkerMode = 'all_lanes' | 'single_lane' | 'single_task';
export type APIWorkerLaneName = 'realtime' | 'unfurl' | 'lifecycle' | 'batch' | 'crosspost' | 'email';

export interface AgePolicyConfig {
	restricted: Array<GeoEntry>;
}

export interface TrustedCallerConfig {
	name: string;
	key: string;
	buckets: Array<string>;
}

interface SmtpConfig {
	host: string;
	port: number;
	username: string;
	password: string;
	tlsMode: SmtpTlsMode | null;
	headers?: Record<string, string>;
}

interface APICachePurgeTarget {
	endpoint: string;
	token: string;
	timeoutMs: number;
}

export interface APICachePurgeConfig {
	adapter: CachePurgeAdapterName;
	http: APICachePurgeTarget;
	controller: APICachePurgeTarget;
}

interface APIGeoipFilesystemConfig {
	mode: 'filesystem';
	maxmindDbPath?: string;
}

interface APIGeoipS3Config {
	mode: 's3';
	maxmindDbPath: string;
	s3Bucket: string;
	s3Key: string;
}

type APIGeoipConfig = APIGeoipFilesystemConfig | APIGeoipS3Config;

export interface APIConfig {
	nodeEnv: 'development' | 'production';
	port: number;
	host?: string;
	metricsPort?: number;
	adminPort?: number;
	headersTimeoutMs: number;
	requestTimeoutMs: number;
	maxInflightRequests: number;
	maxConcurrentFormUploads: number;
	automatedMessageDeletionDelayDays: number;
	ipBanExemptIps: Array<string>;
	cassandra: {
		hosts: string;
		port: number;
		keyspace: string;
		localDc: string;
		consistency: CassandraConsistencyName;
		serialConsistency: CassandraSerialConsistencyName;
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
		sslCa: string;
		maxConnections: number;
		kvTable: string;
		preparedStatements: boolean;
	};
	database: {
		backend: 'cassandra' | 'postgres';
	};
	kv: {
		url: string;
		mode: 'standalone' | 'cluster' | 'postgres';
		postgresMaxConnections: number;
		postgresMaxBytes: number;
	};
	storage: {
		backend: 's3' | 'filesystem';
		root: string;
		uploadsTtlMs: number | null;
		readOnly: boolean;
	};
	nats: {
		coreUrl: string;
		jetStreamUrl: string;
		authToken: string;
	};
	storageChangeFeed: {
		enabled: boolean;
		stream: string;
		skipBuckets: Array<string>;
	};
	cassandraWriteCapture: {
		mode: 'off' | 'behind';
		natsUrl: string;
		authToken: string;
		stream: string;
	};
	search: {
		engine: 'elasticsearch' | 'meilisearch' | 'none';
		url: string;
		apiKey: string;
		username: string;
		password: string;
		tlsRejectUnauthorized: boolean;
	};
	mediaProxy: {
		host: string;
		port: number;
		internalKey: string;
		urlSigningKey: string;
		uploadRelay: {
			endpoint: string;
			relaySecretBase64: string;
			maxBodyBytes: number;
			tokenTtlSecs: number;
			keepDirectCountries: Array<string>;
		};
		attachmentUrls: {
			secretsBase64: Array<string>;
		};
	};
	geoip: APIGeoipConfig;
	proxy: {
		trust_client_ip_header: boolean;
		client_ip_header: string;
	};
	endpoints: {
		apiPublic: string;
		apiPublicDiscovery: string;
		apiTransportDiscovery: string | null;
		apiClient: string;
		webApp: string;
		webAppOrigins: Array<string>;
		gateway: string;
		media: string;
		staticCdn: string;
		marketing: string;
		admin: string;
		invite: string;
		gift: string;
	};
	internal: {
		gatewayRpcAuthToken: string;
		trustedCallers: Array<TrustedCallerConfig>;
	};
	hosts: {
		marketing: string;
		unfurlIgnored: Array<string>;
	};
	s3: {
		endpoint: string;
		presignedUrlBase: string | undefined;
		forcePathStyle: boolean;
		region: string;
		accessKeyId: string;
		secretAccessKey: string;
		buckets: {
			cdn: string;
			uploads: string;
			reports: string;
			harvests: string;
		};
		storeId: string;
		dualStoreEnabled: boolean;
		fallbackReadsEnabled: boolean;
		fallback:
			| {
					storeId: string;
					endpoint: string;
					presignedUrlBase: string | undefined;
					forcePathStyle: boolean;
					region: string;
					accessKeyId: string;
					secretAccessKey: string;
					bucketMap: string;
			  }
			| undefined;
	};
	email: {
		enabled: boolean;
		provider: 'smtp' | 'none';
		webhookSecret?: string;
		sendgridWebhookPublicKey?: string;
		fromEmail: string;
		fromName: string;
		replyToEmail: string;
		supportAlertEmail: string | null;
		appBaseUrl: string;
		smtp?: SmtpConfig;
		outboxTemplates: ReadonlyArray<string>;
		fallback?: {
			domains: Array<string>;
			failover: boolean;
			smtp: SmtpConfig;
		};
	};
	blocklistFeeds: {
		enabled: boolean;
	};
	breachedPasswordCheck: {
		enabled: boolean;
	};
	unfurl: {
		enabled: boolean;
	};
	voice: {
		enabled: boolean;
		apiKey?: string;
		apiSecret?: string;
		url?: string;
		internalUrl?: string;
		bundled: boolean;
		defaultRegion?: {
			id: string;
			name: string;
			emoji: string;
			latitude: number;
			longitude: number;
		};
		p2pStunUrls?: Array<string>;
		turnServers: Array<VoiceTurnServerConfig>;
		directTurn: VoiceDirectTurnConfig | null;
		joinAllowPrivateEndpoints: boolean;
		healthIntervalMs: number;
		participantSweepEnabled: boolean;
		participantSweepDryRun: boolean;
		stageRelayUrl?: string;
		stageRelaySecret?: string;
	};
	stripe: {
		enabled: boolean;
		secretKey?: string;
		webhookSecret?: string;
		prices?: Record<string, string | undefined>;
		legacyPrices?: Record<string, Array<string> | undefined>;
		giftMaxQuantity?: number;
		defaultCurrency?: string;
		countryCurrencies?: Record<string, string | undefined>;
		paymentMethods?: Record<string, Array<string> | undefined>;
		automaticTax?: boolean;
		taxIdCollection?: boolean;
		termsConsentRequired?: boolean;
		adaptivePricing?: boolean;
		checkoutNotices?: Record<string, string | undefined>;
		billingEmails?: boolean;
		sellerLine?: string | Record<string, string | undefined>;
		sellerAddress?: string | Record<string, string | undefined>;
		sellerDetails?: string | Record<string, string | undefined>;
		sellerEmail?: string;
		lifetimeGiftCodes?: boolean;
	};
	cachePurge: APICachePurgeConfig;
	clamav: {
		enabled: boolean;
		host: string;
		port: number;
		failOpen: boolean;
	};
	adminAccess: {
		sessionTokens: AdminAccessMode;
		publicPort: AdminAccessMode;
		apiKeysEnabled: boolean;
		serviceAccounts: AdminServiceAccounts | null;
		apiKeyMaxDays: number;
		serviceApiKeyIds: ReadonlySet<string>;
		operatorSocketEnabled: boolean;
	};
	admin: {
		oauthClientSecret?: string;
		sessionTtlHours: number;
		sso: {
			issuer: string;
			clientId: string;
			subjects: ReadonlyMap<string, string>;
			maxAuthAgeSeconds: number;
		};
	};
	auth: {
		sudoModeSecret: string;
		connectionInitiationSecret: string;
		profilePseudonymSecret: string;
		addressHashSecret: string;
		ssoAllowPrivateAddresses: boolean;
		sso: {
			enabled: boolean | null;
			enforced: boolean | null;
			autoProvision: boolean | null;
			issuer: string;
			clientId: string;
			clientSecret: string;
			scope: string;
			displayName: string;
			allowedDomains: Array<string>;
			sessionLifetimeMode: string;
			sessionLifetimeDays: number | null;
		};
		passkeys: {
			rpName: string;
			rpId: string;
			allowedOrigins: Array<string>;
		};
		bluesky: BlueskyOAuthConfig;
	};
	klipy: {
		apiKey?: string;
	};
	youtube: {
		apiKey?: string;
	};
	instance: {
		selfHosted: boolean;
		baseDomain: string;
		autoJoinInviteCode?: string;
		branding: {
			productName: string;
			premiumProductName?: string;
			premiumInfoUrl?: string;
			premiumUpiMandateDescription?: string;
			iconUrl?: string;
			symbolUrl?: string;
			logoUrl?: string;
			wordmarkUrl?: string;
			faviconUrl?: string;
			faviconDarkUrl?: string;
			signInBackdropUrl?: string;
			themeColor?: string;
			statusPageUrl?: string;
			statusPageIncidentHistoryUrl?: string;
		};
		setup: {
			configured: boolean;
			token: string | null;
			installMethod: InstallMethod | null;
			command: string | null;
		};
		accountIdentity: AccountIdentityMode | null;
		tagStyle: TagStyle | null;
		agePolicy: AgePolicyConfig;
	};
	discovery: {
		enabled: boolean;
		minMemberCount: number;
		applicationsPaused: boolean;
	};
	paymentDisputes: {
		closureEffectiveAt: Date | null;
	};
	dev: {
		relaxRegistrationRateLimits: boolean;
		disableRateLimits: boolean;
		testModeEnabled: boolean;
		testHarnessToken?: string;
		validateResponses: boolean;
	};
	presignedAttachmentUploadsEnabled: boolean;
	presignedHarvestDownloadsEnabled: boolean;
	attachmentDecayEnabled: boolean;
	deletionGracePeriodHours: number;
	reportRetention: {
		days: number;
		dryRun: boolean;
	};
	inactivityDeletionThresholdDays?: number;
	push: {
		publicVapidKey?: string;
	};
	worker: {
		mode: APIWorkerMode;
		laneName?: APIWorkerLaneName;
		taskName?: WorkerTaskName;
		enableCronScheduler?: boolean;
		metricsPort?: number;
		embedded: boolean;
		laneConcurrencyOverrides: {
			realtime?: number;
			unfurl?: number;
			lifecycle?: number;
			batch?: number;
			crosspost?: number;
			email?: number;
		};
	};
}

export interface BlueskyOAuthKeyConfig {
	kid: string;
	private_key?: string;
	private_key_path?: string;
}

export interface BlueskyOAuthConfig {
	enabled: boolean;
	client_name: string;
	client_uri: string;
	logo_uri: string;
	tos_uri: string;
	policy_uri: string;
	keys: Array<BlueskyOAuthKeyConfig>;
}
