// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	EmailRevertToken,
	EmailVerificationToken,
	IpAuthorizationToken,
	MfaBackupCode,
	PasswordResetToken,
	UserID,
} from '@app/api/BrandedTypes';

export interface AuthSessionRow {
	user_id: UserID;
	session_id_hash: Buffer;
	created_at: Date;
	approx_last_used_at: Date;
	client_ip: string;
	client_user_agent: string | null;
	client_os: string | null;
	client_country: string | null;
	app_platform: string | null;
	app_version: string | null;
	app_release_channel: string | null;
	app_build_number: number | null;
	app_beta_number: number | null;
	auth_method: string | null;
	version: number;
}

export interface AuthSessionByAppChannelRow {
	app_platform: string;
	app_release_channel: string;
	session_id_hash: Buffer;
	user_id: UserID;
}

export interface AuthSessionTombstoneRow {
	user_id: UserID;
	session_id_hash: Buffer;
	created_at: Date;
	approx_last_used_at: Date;
	client_ip: string;
	client_user_agent: string | null;
	client_os: string | null;
	client_country: string | null;
	deleted_at: Date;
	version: number;
}

export interface MfaBackupCodeRow {
	user_id: UserID;
	code: MfaBackupCode;
	consumed: boolean;
}

export interface UserRecoveryKitRow {
	user_id: UserID;
	secret_hash: string;
	created_at: Date;
}

export interface EmailVerificationTokenRow {
	token_: EmailVerificationToken;
	user_id: UserID;
	email: string;
}

export interface PasswordResetTokenRow {
	token_: PasswordResetToken;
	user_id: UserID;
	email: string | null;
}

export interface EmailRevertTokenRow {
	token_: EmailRevertToken;
	user_id: UserID;
	email: string;
}

export interface IpAuthorizationTokenRow {
	token_: IpAuthorizationToken;
	user_id: UserID;
	email: string;
}

export interface UserSsoIdentityRow {
	provider_id: string;
	subject: string;
	user_id: UserID;
	claimed_at: Date;
}

export interface LegacyAuthorizedIpRow {
	user_id: UserID;
	ip: string;
}

export interface LegacyAuthorizedIpTrustKeyRow {
	user_id: UserID;
	trust_key: string;
}

export interface AuthorizedNetworkRow {
	user_id: UserID;
	network_hash: string;
	last_used_at: Date;
}

export interface WebAuthnCredentialRow {
	user_id: UserID;
	credential_id: string;
	public_key: Buffer;
	counter: bigint;
	transports: Set<string> | null;
	name: string;
	created_at: Date;
	last_used_at: Date | null;
	version: number;
	rp_id: string | null;
	superseded_by: string | null;
}

export interface EmailChangeTicketRow {
	ticket: string;
	user_id: UserID;
	require_original: boolean;
	original_email: string | null;
	original_verified: boolean;
	original_proof: string | null;
	original_code: string | null;
	original_code_sent_at: Date | null;
	original_code_expires_at: Date | null;
	new_email: string | null;
	new_code: string | null;
	new_code_sent_at: Date | null;
	new_code_expires_at: Date | null;
	status: string;
	created_at: Date;
	updated_at: Date;
}

export interface EmailChangeTokenRow {
	token_: string;
	user_id: UserID;
	new_email: string;
	expires_at: Date;
	created_at: Date;
}

export const AUTH_SESSION_COLUMNS = [
	'user_id',
	'session_id_hash',
	'created_at',
	'approx_last_used_at',
	'client_ip',
	'client_user_agent',
	'client_os',
	'client_country',
	'app_platform',
	'app_version',
	'app_release_channel',
	'app_build_number',
	'app_beta_number',
	'auth_method',
	'version',
] as const satisfies ReadonlyArray<keyof AuthSessionRow>;
export const AUTH_SESSION_BY_APP_CHANNEL_COLUMNS = [
	'app_platform',
	'app_release_channel',
	'session_id_hash',
	'user_id',
] as const satisfies ReadonlyArray<keyof AuthSessionByAppChannelRow>;
export const AUTH_SESSION_TOMBSTONE_COLUMNS = [
	'user_id',
	'session_id_hash',
	'created_at',
	'approx_last_used_at',
	'client_ip',
	'client_user_agent',
	'client_os',
	'client_country',
	'deleted_at',
	'version',
] as const satisfies ReadonlyArray<keyof AuthSessionTombstoneRow>;
export const MFA_BACKUP_CODE_COLUMNS = ['user_id', 'code', 'consumed'] as const satisfies ReadonlyArray<
	keyof MfaBackupCodeRow
>;
export const USER_RECOVERY_KIT_COLUMNS = ['user_id', 'secret_hash', 'created_at'] as const satisfies ReadonlyArray<
	keyof UserRecoveryKitRow
>;
export const EMAIL_VERIFICATION_TOKEN_COLUMNS = ['token_', 'user_id', 'email'] as const satisfies ReadonlyArray<
	keyof EmailVerificationTokenRow
>;
export const PASSWORD_RESET_TOKEN_COLUMNS = ['token_', 'user_id', 'email'] as const satisfies ReadonlyArray<
	keyof PasswordResetTokenRow
>;
export const EMAIL_REVERT_TOKEN_COLUMNS = ['token_', 'user_id', 'email'] as const satisfies ReadonlyArray<
	keyof EmailRevertTokenRow
>;
export const IP_AUTHORIZATION_TOKEN_COLUMNS = ['token_', 'user_id', 'email'] as const satisfies ReadonlyArray<
	keyof IpAuthorizationTokenRow
>;
export const USER_SSO_IDENTITY_COLUMNS = [
	'provider_id',
	'subject',
	'user_id',
	'claimed_at',
] as const satisfies ReadonlyArray<keyof UserSsoIdentityRow>;
export const LEGACY_AUTHORIZED_IP_COLUMNS = ['user_id', 'ip'] as const satisfies ReadonlyArray<
	keyof LegacyAuthorizedIpRow
>;
export const LEGACY_AUTHORIZED_IP_TRUST_KEY_COLUMNS = ['user_id', 'trust_key'] as const satisfies ReadonlyArray<
	keyof LegacyAuthorizedIpTrustKeyRow
>;
export const AUTHORIZED_NETWORK_COLUMNS = ['user_id', 'network_hash', 'last_used_at'] as const satisfies ReadonlyArray<
	keyof AuthorizedNetworkRow
>;
export const WEBAUTHN_CREDENTIAL_COLUMNS = [
	'user_id',
	'credential_id',
	'public_key',
	'counter',
	'transports',
	'name',
	'created_at',
	'last_used_at',
	'version',
	'rp_id',
	'superseded_by',
] as const satisfies ReadonlyArray<keyof WebAuthnCredentialRow>;

export interface PasswordChangeTicketRow {
	ticket: string;
	user_id: UserID;
	code: string | null;
	code_sent_at: Date | null;
	code_expires_at: Date | null;
	verified: boolean;
	verification_proof: string | null;
	status: string;
	created_at: Date;
	updated_at: Date;
}

export const PASSWORD_CHANGE_TICKET_COLUMNS = [
	'ticket',
	'user_id',
	'code',
	'code_sent_at',
	'code_expires_at',
	'verified',
	'verification_proof',
	'status',
	'created_at',
	'updated_at',
] as const satisfies ReadonlyArray<keyof PasswordChangeTicketRow>;
export const EMAIL_CHANGE_TICKET_COLUMNS = [
	'ticket',
	'user_id',
	'require_original',
	'original_email',
	'original_verified',
	'original_proof',
	'original_code',
	'original_code_sent_at',
	'original_code_expires_at',
	'new_email',
	'new_code',
	'new_code_sent_at',
	'new_code_expires_at',
	'status',
	'created_at',
	'updated_at',
] as const satisfies ReadonlyArray<keyof EmailChangeTicketRow>;
export const EMAIL_CHANGE_TOKEN_COLUMNS = [
	'token_',
	'user_id',
	'new_email',
	'expires_at',
	'created_at',
] as const satisfies ReadonlyArray<keyof EmailChangeTokenRow>;
