// SPDX-License-Identifier: AGPL-3.0-or-later

export const STANDALONE_ROUTE_PREFIXES: ReadonlyArray<string> = [
	'/login',
	'/register',
	'/forgot',
	'/reset',
	'/recover',
	'/verify',
	'/authorize-ip',
	'/wasntme',
	'/oauth2/',
	'/auth/sso/callback',
	'/report',
	'/premium-callback',
	'/connection-callback',
	'/invite/',
	'/gift/',
	'/theme/',
	'/__notfound',
];

export function isStandaloneRoutePath(pathname: string): boolean {
	return STANDALONE_ROUTE_PREFIXES.some((prefix) => pathname.startsWith(prefix));
}
