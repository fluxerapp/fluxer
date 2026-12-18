// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChildLogger} from '@electron/common/Logger';
import {installDesktopCertificateVerifier} from '@electron/main/DesktopSystemTrustVerifier';
import {getDesktopLocalAppProtocol, type LocalAppViewScope} from '@electron/main/LocalAppProtocol';
import {runtimePlanTrustedHTTPOrigins} from '@electron/main/LocalAppRuntimePlans';
import {isActiveOrLeaseHolderContents} from '@electron/main/TabsViewLookup';
import {forgetAppSessionPolicies, installAppSessionPolicies} from '@electron/main/Window';
import {DESKTOP_LOCAL_APP_SCHEME} from '@fluxer/desktop_ipc/src/LocalAppRouteContract';

const log = createChildLogger('AccountViewSession');

const installedSessions = new WeakSet<Electron.Session>();

interface AccountSessionInstall {
	forgotten: boolean;
	stopCertificateVerifier: (() => void) | null;
}

const accountSessions = new Map<Electron.Session, AccountSessionInstall>();

function hostsForInstance(instanceKey: string | null): ReadonlySet<string> {
	if (instanceKey === null) return new Set();
	const plan = getDesktopLocalAppProtocol().findPlanForRoute(instanceKey);
	if (plan === null) return new Set();
	const hosts = new Set<string>();
	for (const origin of runtimePlanTrustedHTTPOrigins(plan)) {
		try {
			hosts.add(new URL(origin).hostname);
		} catch {}
	}
	return hosts;
}

export function installAccountSession(session: Electron.Session, scope: LocalAppViewScope): void {
	if (installedSessions.has(session)) return;
	installedSessions.add(session);
	const install: AccountSessionInstall = {forgotten: false, stopCertificateVerifier: null};
	accountSessions.set(session, install);
	installAppSessionPolicies(session, isActiveOrLeaseHolderContents);
	getDesktopLocalAppProtocol().registerViewSession(session, scope);
	installDesktopCertificateVerifier(session, (hostname) => hostsForInstance(scope.allowedInstanceKey()).has(hostname))
		.then((stop) => {
			if (install.forgotten) stop();
			else install.stopCertificateVerifier = stop;
		})
		.catch((error: unknown) => {
			log.error('Failed to install the certificate verifier for an account session', {error});
		});
	void session.clearStorageData({storages: ['serviceworkers']}).catch((error: unknown) => {
		log.warn('Failed to clear service workers for an account session', {error});
	});
}

export function forgetAccountSession(session: Electron.Session): void {
	const install = accountSessions.get(session);
	if (install === undefined) return;
	accountSessions.delete(session);
	installedSessions.delete(session);
	install.forgotten = true;
	install.stopCertificateVerifier?.();
	install.stopCertificateVerifier = null;
	forgetAppSessionPolicies(session);
	getDesktopLocalAppProtocol().unregisterViewSession(session);
}

export function installShellSession(session: Electron.Session, servesRail: boolean): void {
	if (installedSessions.has(session)) return;
	installedSessions.add(session);
	session.setPermissionRequestHandler((_contents, _permission, callback) => callback(false));
	session.setPermissionCheckHandler(() => false);
	session.webRequest.onBeforeRequest((details, callback) => {
		let allowed = false;
		try {
			const protocol = new URL(details.url).protocol;
			allowed = protocol === 'data:' || (servesRail && protocol === `${DESKTOP_LOCAL_APP_SCHEME}:`);
		} catch {}
		callback({cancel: !allowed});
	});
	if (servesRail) {
		getDesktopLocalAppProtocol().registerRailSession(session);
	}
}
