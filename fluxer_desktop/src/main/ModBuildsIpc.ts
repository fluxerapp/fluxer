// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChildLogger} from '@electron/common/Logger';
import {IS_OFFLINE_BUILD} from '@electron/common/OfflineBuild';
import {ModBuildsError} from '@electron/main/ModBuildGitHub';
import {
	addModBuildSource,
	confirmModBuildStarted,
	downloadModBuild,
	findModBuild,
	getModBuildsState,
	isHomeRepo,
	listModBuilds,
	listSharedLibrary,
	parseNewSource,
	readSharedLibraryFile,
	removeModBuild,
	removeModBuildSource,
	selectModBuild,
} from '@electron/main/ModBuilds';
import {requirePrivilegedRendererDocumentSender} from '@electron/main/PrivilegedRendererDocuments';
import {restartApp} from '@electron/main/Troubleshooting';
import {getMainWindow} from '@electron/main/Window';
import {MOD_BUILDS_CHANNELS, type ModBuildsResult} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {BrowserWindow, dialog, type IpcMainInvokeEvent, ipcMain} from 'electron';

const logger = createChildLogger('ModBuildsIpc');

async function toResult<T>(run: () => Promise<T>): Promise<ModBuildsResult<T>> {
	try {
		return {ok: true, value: await run()};
	} catch (error) {
		const reason = error instanceof ModBuildsError ? error.reason : 'invalid';
		if (reason !== 'cancelled') logger.warn('A builds request failed', {reason, error});
		return {ok: false, reason};
	}
}

/** Asked by the desktop app itself, so no interface code can add a person or install their build unseen. */
async function askToTrust(event: IpcMainInvokeEvent, message: string, detail: string, accept: string): Promise<void> {
	const parent = BrowserWindow.fromWebContents(event.sender) ?? getMainWindow();
	const options = {
		type: 'warning' as const,
		message,
		detail,
		buttons: [accept, 'Cancel'],
		defaultId: 1,
		cancelId: 1,
		noLink: true,
	};
	const {response} = parent ? await dialog.showMessageBox(parent, options) : await dialog.showMessageBox(options);
	if (response !== 0) throw new ModBuildsError('cancelled');
}

export function registerModBuildsHandlers(): void {
	if (!IS_OFFLINE_BUILD) return;
	const handle = <T>(
		channel: string,
		run: (event: IpcMainInvokeEvent, ...args: Array<unknown>) => T | Promise<T>,
	): void => {
		ipcMain.handle(channel, (event, ...args: Array<unknown>) => {
			requirePrivilegedRendererDocumentSender(event, channel);
			return run(event, ...args);
		});
	};
	handle(MOD_BUILDS_CHANNELS.getState, () => getModBuildsState());
	handle(MOD_BUILDS_CHANNELS.confirmStarted, () => confirmModBuildStarted());
	handle(MOD_BUILDS_CHANNELS.addSource, (event, value) =>
		toResult(async () => {
			const repo = parseNewSource(value);
			if (!isHomeRepo(repo)) {
				await askToTrust(
					event,
					`Add ${repo}?`,
					'Their builds and themes will show up in your lists. Nothing is installed until you pick it.',
					'Add',
				);
			}
			await addModBuildSource(repo);
			return getModBuildsState();
		}),
	);
	handle(MOD_BUILDS_CHANNELS.removeSource, (_event, repo) => {
		removeModBuildSource(repo);
		return getModBuildsState();
	});
	handle(MOD_BUILDS_CHANNELS.listBuilds, (_event, repo) => toResult(() => listModBuilds(repo)));
	handle(MOD_BUILDS_CHANNELS.install, (event, repo, tag) =>
		toResult(async () => {
			const build = await findModBuild(repo, tag);
			if (!isHomeRepo(build.repo)) {
				await askToTrust(
					event,
					`Download “${build.title}” from ${build.repo}?`,
					'A build runs inside your signed-in Fluxer. Whoever made it could read your messages or act as you. Only continue if you trust them.',
					'Download',
				);
			}
			return await downloadModBuild(build, (progress) => {
				if (!event.sender.isDestroyed()) event.sender.send(MOD_BUILDS_CHANNELS.progress, progress);
			});
		}),
	);
	handle(MOD_BUILDS_CHANNELS.activate, (_event, id) =>
		toResult(async () => {
			selectModBuild(id);
			await restartApp();
			return null;
		}),
	);
	handle(MOD_BUILDS_CHANNELS.remove, async (_event, id) => {
		await removeModBuild(id);
		return getModBuildsState();
	});
	handle(MOD_BUILDS_CHANNELS.listShared, (_event, repo) => toResult(() => listSharedLibrary(repo)));
	handle(MOD_BUILDS_CHANNELS.readShared, (_event, file) => toResult(() => readSharedLibraryFile(file)));
}
