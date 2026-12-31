// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, timingSafeEqual} from 'node:crypto';
import {readFileSync} from 'node:fs';
import {isAbsolute} from 'node:path';
import {AdminACLs, filterKnownAdminACLs} from '@fluxer/constants/src/AdminACLs';
import {z} from 'zod';

const ID = z.string().regex(/^[a-z][a-z0-9-]{0,47}$/);
const CREDENTIAL = /^fas_([a-z][a-z0-9-]{0,47})\.([a-z][a-z0-9-]{0,47})\.[A-Za-z0-9_-]{43}$/;
const DENIED_ACLS: ReadonlySet<string> = new Set([
	AdminACLs.WILDCARD,
	AdminACLs.ACL_SET_USER,
	AdminACLs.ADMIN_API_KEY_MANAGE,
	AdminACLs.AUTHENTICATE,
]);

const Grant = z.strictObject({
	route: z
		.string()
		.max(256)
		.regex(/^(GET|PUT|POST|PATCH|DELETE) \/admin\/[a-z][a-z0-9-]*(?:\/(?:[a-z][a-z0-9-]*|:id))*$/),
	acls: z.array(z.string()).min(1).max(64),
});

const File = z.strictObject({
	version: z.literal(1),
	accounts: z
		.array(
			z.strictObject({
				name: ID,
				keys: z
					.array(
						z.strictObject({
							id: ID,
							sha256: z.string().regex(/^[a-f0-9]{64}$/),
							expires_at: z.iso.datetime().optional(),
						}),
					)
					.min(1)
					.max(2),
				grants: z.array(Grant).min(1).max(128),
			}),
		)
		.max(128),
});

export interface AdminServicePrincipal {
	readonly name: string;
	readonly key: string;
	readonly acls: ReadonlySet<string>;
}

interface Account {
	keys: Map<string, {digest: Buffer; expires: number}>;
	grants: Map<string, ReadonlySet<string>>;
}

export class AdminServiceAccounts {
	private readonly accounts = new Map<string, Account>();

	constructor(input: unknown) {
		const parsed = File.safeParse(input);
		if (!parsed.success) throw new Error('Invalid admin service account policy');
		const digests = new Set<string>();
		for (const {name, keys, grants} of parsed.data.accounts) {
			if (this.accounts.has(name)) throw new Error('Duplicate admin service account');
			const account: Account = {keys: new Map(), grants: new Map()};
			for (const {id, sha256, expires_at} of keys) {
				if (account.keys.has(id) || digests.has(sha256)) throw new Error('Duplicate admin service key');
				digests.add(sha256);
				account.keys.set(id, {
					digest: Buffer.from(sha256, 'hex'),
					expires: expires_at ? Date.parse(expires_at) : Infinity,
				});
			}
			for (const {route, acls} of grants) {
				if (account.grants.has(route) || / \/admin\/(?:api-keys|sso)(?:\/|$)/.test(route)) {
					throw new Error('Invalid or duplicate admin service route');
				}
				const allowed = new Set(filterKnownAdminACLs(acls));
				if (allowed.size !== acls.length || acls.some((acl) => DENIED_ACLS.has(acl))) {
					throw new Error('Invalid admin service ACL');
				}
				account.grants.set(route, allowed);
			}
			this.accounts.set(name, account);
		}
	}

	authenticate(token: string, method: string, path: string): AdminServicePrincipal | null {
		const match = CREDENTIAL.exec(token);
		if (!match) return null;
		const [, name, key] = match;
		const account = this.accounts.get(name);
		const verifier = account?.keys.get(key);
		if (!account || !verifier || !(Date.now() < verifier.expires)) return null;
		if (!timingSafeEqual(createHash('sha256').update(token).digest(), verifier.digest)) return null;
		if (!/^\/admin\/[a-z][a-z0-9-]*(?:\/[a-z0-9][a-z0-9-]*)*$/.test(path)) return null;
		const route = `${method} ${path.replace(/\/[1-9][0-9]{0,19}(?=\/|$)/g, '/:id')}`;
		const acls = account.grants.get(route);
		return acls ? {name, key, acls} : null;
	}
}

export function loadAdminServiceAccounts(file: string): AdminServiceAccounts | null {
	if (!file) return null;
	if (!isAbsolute(file)) throw new Error('FLUXER_API_ADMIN_SERVICE_ACCOUNTS_FILE must be an absolute path');
	let input: unknown;
	try {
		const data = readFileSync(file);
		if (data.length > 1024 * 1024) throw new Error();
		input = JSON.parse(data.toString('utf8'));
	} catch {
		throw new Error('Unable to read FLUXER_API_ADMIN_SERVICE_ACCOUNTS_FILE as JSON');
	}
	return new AdminServiceAccounts(input);
}
