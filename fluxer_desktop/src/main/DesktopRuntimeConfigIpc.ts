// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChildLogger} from '@electron/common/Logger';
import {desktopRuntimeInitialInput} from '@electron/main/DesktopRuntimeDiscovery';
import {DesktopRuntimeResolutionRegistry} from '@electron/main/DesktopRuntimeResolutionRegistry';
import {DesktopRuntimeTransactionRegistry} from '@electron/main/DesktopRuntimeTransactionRegistry';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import {
	addLocalAppUploadProgressSubscriber,
	clearLocalAppUploadProgressSubscribers,
} from '@electron/main/LocalAppProxyClient';
import {SINGLE_RUNTIME_SCOPE} from '@electron/main/LocalAppRuntimePlans';
import {createPrivilegedRendererDocumentOwners} from '@electron/main/PrivilegedRendererDocuments';
import {getTabsViewLookup, isTabsModeActive, tabsBindingFor} from '@electron/main/TabsViewLookup';
import {LOCAL_APP_UPLOAD_PROGRESS_CHANNELS} from '@fluxer/desktop_ipc/src/LocalAppRouteContract';
import {DESKTOP_RUNTIME_CONFIG_CHANNELS} from '@fluxer/desktop_ipc/src/LocalAppRuntimeContract';
import {ipcMain} from 'electron';

const log = createChildLogger('DesktopRuntimeConfig');

const rendererDocuments = createPrivilegedRendererDocumentOwners('DesktopRuntimeConfig');

const resolutions = new DesktopRuntimeResolutionRegistry(rendererDocuments);
const transactionsByScope = new Map<string, DesktopRuntimeTransactionRegistry>();
let registered = false;

function runtimeScopeFor(sender: Electron.WebContents): string {
	if (!isTabsModeActive()) {
		return SINGLE_RUNTIME_SCOPE;
	}
	const binding = tabsBindingFor(sender);
	if (binding === null) {
		throw new Error('Desktop runtime config is only reachable from an account view');
	}
	return binding.viewId;
}

function transactionsFor(event: Electron.IpcMainInvokeEvent): DesktopRuntimeTransactionRegistry {
	const scope = runtimeScopeFor(event.sender);
	let registry = transactionsByScope.get(scope);
	if (registry === undefined) {
		registry = new DesktopRuntimeTransactionRegistry(rendererDocuments, scope);
		registry.initialize();
		transactionsByScope.set(scope, registry);
	}
	return registry;
}

export function releaseRuntimeConfigScope(runtimeScope: string): void {
	const registry = transactionsByScope.get(runtimeScope);
	transactionsByScope.delete(runtimeScope);
	registry?.cleanup();
	getDesktopLocalAppProtocol().forgetRuntimeScope(runtimeScope);
}

export function registerDesktopRuntimeConfigHandlers(): void {
	if (registered) {
		return;
	}
	registered = true;
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.initialInput, (event) => {
		rendererDocuments.requireExecutingCurrentMainFrameForRead(event, 'Desktop runtime config initial input');
		return desktopRuntimeInitialInput();
	});
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.resolve, async (event, request: unknown) => {
		const plan = await resolutions.resolve(event, request);
		getTabsViewLookup()?.noteSignInInstance(event.sender, plan.instanceKey);
		return plan;
	});
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.cancelResolution, (event, request: unknown) =>
		resolutions.cancel(event, request),
	);
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.prepare, (event, request: unknown) =>
		transactionsFor(event).prepare(event, request),
	);
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.commit, (event, request: unknown) =>
		transactionsFor(event).commit(event, request),
	);
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.abort, (event, request: unknown) =>
		transactionsFor(event).abort(event, request),
	);
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.finalize, (event, request: unknown) =>
		transactionsFor(event).finalize(event, request),
	);
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.rollback, (event, request: unknown) =>
		transactionsFor(event).rollback(event, request),
	);
	ipcMain.handle(DESKTOP_RUNTIME_CONFIG_CHANNELS.deactivate, (event, request: unknown) =>
		transactionsFor(event).deactivate(event, request),
	);
	ipcMain.on(LOCAL_APP_UPLOAD_PROGRESS_CHANNELS.subscribe, (event) => {
		try {
			rendererDocuments.capture(event, 'Local app upload progress subscription');
		} catch (error) {
			log.warn('Rejected a local app upload progress subscription', {error});
			return;
		}
		let progressScope: string;
		try {
			progressScope = runtimeScopeFor(event.sender);
		} catch (error) {
			log.warn('Rejected a local app upload progress subscription', {error});
			return;
		}
		addLocalAppUploadProgressSubscriber(event.sender, progressScope);
	});
}

export function cleanupDesktopRuntimeConfigHandlers(): void {
	if (!registered) {
		return;
	}
	registered = false;
	for (const channel of Object.values(DESKTOP_RUNTIME_CONFIG_CHANNELS)) {
		ipcMain.removeHandler(channel);
	}
	ipcMain.removeAllListeners(LOCAL_APP_UPLOAD_PROGRESS_CHANNELS.subscribe);
	resolutions.cleanup();
	for (const registry of transactionsByScope.values()) {
		registry.cleanup();
	}
	transactionsByScope.clear();
	clearLocalAppUploadProgressSubscribers();
}
