// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomBytes, randomUUID} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import {singleLineText} from '@electron/common/BidiIsolation';
import {createChildLogger} from '@electron/common/Logger';
import {
	getDesktopOutboundHTTP,
	parseDesktopHTTPTarget,
	readBoundedMessage,
	readMessageContentLength,
} from '@electron/main/DesktopOutboundHTTP';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import {httpOriginSource, type LocalAppRuntimePlan} from '@electron/main/LocalAppRuntimePlans';
import {getDesktopSelectedInstanceClient} from '@electron/main/SelectedInstanceFetch';
import {DEFAULT_API_VERSION} from '@fluxer/constants/src/AppConstants';
import type {DesktopAccountRecord} from '@fluxer/desktop_ipc/src/AccountContract';
import {isOfficialInstanceHost, OFFICIAL_INSTANCE_DISPLAY_HOST} from '@fluxer/instance_bootstrap/src/OfficialInstance';

const log = createChildLogger('AccountBinding');

const PERSISTED_PARTITION_PREFIX = 'persist:';
const ACCOUNT_PARTITION_NAME_PREFIX = 'fx-';
const ACCOUNT_PARTITION_PATTERN = /^fx-[0-9a-f]{16}$/u;
const PENDING_PARTITION_PREFIX = 'login:';
const PARTITIONS_DIRECTORY = 'Partitions';
const ACCOUNT_KEY_SEPARATOR = '::';
const VERIFY_TIMEOUT_MS = 15_000;
const RAIL_IMAGE_TIMEOUT_MS = 10_000;
const AVATAR_SIZE = 96;
const RAIL_IMAGE_MAX_BYTES = 512 * 1024;
const RAIL_IMAGE_MAX_CHUNKS = 256;
const AVATAR_CONTEXT = 'account rail avatar';
const INSTANCE_ICON_CONTEXT = 'account rail instance icon';

export interface VerifiedAccountIdentity {
	readonly userId: string;
	readonly username: string;
	readonly globalName: string | null;
	readonly avatar: string | null;
}

export interface AccountLabel {
	readonly userId: string;
	readonly displayName: string;
	readonly username: string;
	readonly host: string;
	readonly selfHosted: boolean;
	readonly avatar: string | null;
}

export function newAccountPartition(): string {
	return `${PERSISTED_PARTITION_PREFIX}${ACCOUNT_PARTITION_NAME_PREFIX}${randomBytes(8).toString('hex')}`;
}

export function newPendingPartition(): string {
	return `${PENDING_PARTITION_PREFIX}${randomUUID()}`;
}

export function isAccountPartition(value: unknown): value is string {
	return (
		typeof value === 'string' &&
		value.startsWith(PERSISTED_PARTITION_PREFIX) &&
		ACCOUNT_PARTITION_PATTERN.test(value.slice(PERSISTED_PARTITION_PREFIX.length))
	);
}

function partitionDirectory(userDataPath: string, partition: string): string | null {
	if (!isAccountPartition(partition)) return null;
	return path.join(userDataPath, PARTITIONS_DIRECTORY, partition.slice(PERSISTED_PARTITION_PREFIX.length));
}

export function deletePartitionDirectories(userDataPath: string, partitions: ReadonlyArray<string>): Array<string> {
	const deleted: Array<string> = [];
	for (const partition of partitions) {
		const directory = partitionDirectory(userDataPath, partition);
		if (directory === null) continue;
		try {
			fs.rmSync(directory, {recursive: true, force: true});
			deleted.push(partition);
		} catch (error) {
			log.warn('Failed to delete an account partition directory', {error});
		}
	}
	return deleted;
}

export function findOrphanPartitions(userDataPath: string, known: ReadonlySet<string>): Array<string> {
	let names: Array<string>;
	try {
		names = fs.readdirSync(path.join(userDataPath, PARTITIONS_DIRECTORY));
	} catch {
		return [];
	}
	return names
		.filter((name) => ACCOUNT_PARTITION_PATTERN.test(name))
		.map((name) => `${PERSISTED_PARTITION_PREFIX}${name}`)
		.filter((partition) => !known.has(partition));
}

export async function wipeAccountSession(session: Electron.Session): Promise<void> {
	await Promise.allSettled([
		session.clearStorageData(),
		session.clearCache(),
		session.clearAuthCache(),
		session.clearCodeCaches({urls: []}),
	]);
}

export function accountKeyInstance(accountKey: string): string | null {
	const separator = accountKey.lastIndexOf(ACCOUNT_KEY_SEPARATOR);
	if (separator <= 0) return null;
	return accountKey.slice(0, separator);
}

export function accountKeyFor(instanceKey: string, userId: string): string {
	return `${instanceKey}${ACCOUNT_KEY_SEPARATOR}${userId}`;
}

function asRecord(value: unknown): Record<string, unknown> | null {
	return typeof value === 'object' && value !== null && !Array.isArray(value)
		? (value as Record<string, unknown>)
		: null;
}

function nonEmptyString(value: unknown): string | null {
	return typeof value === 'string' && value.trim().length > 0 ? value : null;
}

function displayHost(instanceKey: string): string {
	if (isOfficialInstanceHost(instanceKey)) return OFFICIAL_INSTANCE_DISPLAY_HOST;
	try {
		return new URL(instanceKey).host;
	} catch {
		return instanceKey;
	}
}

function singleLineLabel(value: unknown): string | null {
	const text = nonEmptyString(value);
	return text === null ? null : nonEmptyString(singleLineText(text).trim());
}

export function readAccountLabel(stored: DesktopAccountRecord): AccountLabel | null {
	const record = asRecord(stored.record);
	const instanceKey = accountKeyInstance(stored.storageKey);
	const userId = nonEmptyString(record?.userId);
	if (record === null || instanceKey === null || userId === null) return null;
	if (accountKeyFor(instanceKey, userId) !== stored.storageKey) return null;
	const userData = asRecord(record.userData);
	const username = singleLineLabel(userData?.username) ?? userId;
	return {
		userId,
		displayName: singleLineLabel(userData?.globalName) ?? username,
		username,
		host: displayHost(instanceKey),
		selfHosted: !isOfficialInstanceHost(instanceKey),
		avatar: nonEmptyString(userData?.avatar),
	};
}

export async function verifyAccountToken(
	instanceKey: string,
	token: string,
	signal: AbortSignal,
): Promise<VerifiedAccountIdentity | null> {
	const plan = getDesktopLocalAppProtocol().findPlanForRoute(instanceKey);
	if (plan === null) {
		log.warn('Refused to bind a view to an instance without a known runtime plan');
		return null;
	}
	const apiBase = (plan.endpoints.apiTransportEndpoint ?? plan.endpoints.apiEndpoint).replace(/\/+$/u, '');
	const expectedOrigin = httpOriginSource(apiBase);
	if (expectedOrigin === null) return null;
	try {
		const response = await getDesktopSelectedInstanceClient().fetch({
			url: `${apiBase}/v${DEFAULT_API_VERSION}/users/@me`,
			expectedOrigin,
			headers: {Authorization: token, Accept: 'application/json'},
			signal,
			timeoutMs: VERIFY_TIMEOUT_MS,
		});
		if (!response.ok || response.body === null) {
			log.warn('The instance refused the sign-in token while binding a view', {status: response.status});
			return null;
		}
		const user = asRecord(JSON.parse(response.body.toString('utf8')));
		const userId = nonEmptyString(user?.id);
		const username = nonEmptyString(user?.username);
		if (userId === null || username === null) return null;
		return {
			userId,
			username,
			globalName: nonEmptyString(user?.global_name),
			avatar: nonEmptyString(user?.avatar),
		};
	} catch (error) {
		log.warn('Failed to verify a sign-in token while binding a view', {error});
		return null;
	}
}

export async function revokeAccountToken(instanceKey: string, token: string, signal: AbortSignal): Promise<boolean> {
	const plan = getDesktopLocalAppProtocol().findPlanForRoute(instanceKey);
	if (plan === null) {
		log.warn('Could not sign out on the instance because it has no known runtime plan');
		return false;
	}
	const apiBase = (plan.endpoints.apiTransportEndpoint ?? plan.endpoints.apiEndpoint).replace(/\/+$/u, '');
	const expectedOrigin = httpOriginSource(apiBase);
	if (expectedOrigin === null) return false;
	try {
		const response = await getDesktopSelectedInstanceClient().fetch({
			url: `${apiBase}/v${DEFAULT_API_VERSION}/auth/logout`,
			method: 'POST',
			expectedOrigin,
			headers: {Authorization: token},
			signal,
			timeoutMs: VERIFY_TIMEOUT_MS,
		});
		if (response.ok || response.status === 401) return true;
		log.warn('The instance refused to sign out a session', {status: response.status});
		return false;
	} catch (error) {
		log.warn('Failed to sign out a session on the instance', {error});
		return false;
	}
}

export function readAccountToken(stored: DesktopAccountRecord | null): string | null {
	return nonEmptyString(asRecord(stored?.record)?.token);
}

const PLAN_PINNED_ENDPOINTS = Object.freeze([
	'apiEndpoint',
	'apiPublicEndpoint',
	'gatewayEndpoint',
	'mediaEndpoint',
	'staticCdnEndpoint',
	'uploadRelayEndpoint',
	'webAppEndpoint',
	'inviteEndpoint',
	'giftEndpoint',
] as const);

function endpointOrigin(value: unknown): string | null {
	if (typeof value !== 'string' || value.length === 0) return null;
	try {
		const origin = new URL(value).origin;
		return origin === 'null' ? null : origin;
	} catch {
		return null;
	}
}

export function accountRecordMatchesPlan(stored: DesktopAccountRecord, plan: LocalAppRuntimePlan): boolean {
	if (accountKeyInstance(stored.storageKey) !== plan.instanceKey) return false;
	const instance = asRecord(asRecord(stored.record)?.instance);
	if (instance === null) return false;
	return PLAN_PINNED_ENDPOINTS.every((key) => {
		const expected = plan.endpoints[key];
		const actual = instance[key];
		if (expected === null) return actual === null || actual === undefined;
		const expectedOrigin = endpointOrigin(expected);
		return expectedOrigin !== null && endpointOrigin(actual) === expectedOrigin;
	});
}

const IMAGE_CONTENT_TYPE_PATTERN = /^image\/(webp|png|jpeg|gif|svg\+xml)$/u;

async function fetchImageDataUrl(url: URL | null, context: string, signal?: AbortSignal): Promise<string | null> {
	if (url === null) return null;
	try {
		const response = await getDesktopOutboundHTTP().get({context, timeoutMs: RAIL_IMAGE_TIMEOUT_MS, url, signal});
		const contentType = String(response.headers['content-type'] ?? '')
			.split(';')[0]
			?.trim()
			.toLowerCase();
		if (response.status !== 200 || contentType === undefined || !IMAGE_CONTENT_TYPE_PATTERN.test(contentType)) {
			response.message.destroy();
			return null;
		}
		const body = await readBoundedMessage({
			declaredBytes: readMessageContentLength(response, context),
			description: context,
			maxBytes: RAIL_IMAGE_MAX_BYTES,
			maxChunks: RAIL_IMAGE_MAX_CHUNKS,
			message: response.message,
		});
		return `data:${contentType};base64,${body.toString('base64')}`;
	} catch {
		return null;
	}
}

export function fetchAvatarDataUrl(
	label: AccountLabel,
	mediaEndpoint: string,
	signal: AbortSignal,
): Promise<string | null> {
	if (label.avatar === null) return Promise.resolve(null);
	const hash = label.avatar.replace(/^a_/u, '');
	const url = parseDesktopHTTPTarget(
		`${mediaEndpoint.replace(/\/+$/u, '')}/avatars/${encodeURIComponent(label.userId)}/${encodeURIComponent(hash)}.webp?size=${AVATAR_SIZE}`,
	);
	return fetchImageDataUrl(url, AVATAR_CONTEXT, signal);
}

export function fetchInstanceIconDataUrl(iconUrl: string): Promise<string | null> {
	return fetchImageDataUrl(parseDesktopHTTPTarget(iconUrl), INSTANCE_ICON_CONTEXT);
}
