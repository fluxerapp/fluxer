// SPDX-License-Identifier: AGPL-3.0-or-later

import {errorMessage as describeFailure} from '@electron/common/ErrorMessage';
import {type DesktopUpdateCheck, publishDesktopUpdateCheck} from '@electron/main/DesktopUpdateGate';
import type {ModuleLaunchAttempt} from '@electron/main/ModuleStore';
import type {ShellUpdateCapability, ShellUpdatePlan} from '@electron/main/ShellUpdateCapability';

export interface DesktopUpdateProbe {
	readonly shellLatestVersion: string;
	readonly shellNewer: boolean;
	readonly modulesChanged: boolean;
}

interface ShellSelfUpdateResult {
	readonly reason: string;
	readonly detail: string | null;
}

export interface DesktopUpdateTakeover {
	readonly reloadInPlace: (launchAttempt: ModuleLaunchAttempt) => Promise<void>;
}

interface DesktopUpdateLogger {
	readonly info: (message: string, details?: unknown) => void;
	readonly warn: (message: string, details?: unknown) => void;
	readonly error: (message: string, details?: unknown) => void;
}

interface DesktopUpdateRunOptions {
	readonly probe: (manual: boolean) => Promise<DesktopUpdateProbe>;
	readonly stageModules: () => Promise<boolean>;
	readonly activateStagedModules: () => Promise<ModuleLaunchAttempt | null>;
	readonly shellUpdatePlan: ShellUpdatePlan;
	readonly takeover: DesktopUpdateTakeover;
	readonly openDownloadsPage: () => Promise<void>;
	readonly reportFailure?: (failure: ShellSelfUpdateResult) => void;
	readonly logger: DesktopUpdateLogger;
	readonly now?: () => number;
}

const SHELL_STAGE_RETRY_BASE_MS = 10 * 60_000;
const SHELL_STAGE_RETRY_CAP_MS = 6 * 60 * 60_000;
const BOOT_STATE_FLUSH_TIMEOUT_MS = 1500;

type ShellSelfUpdatePlan = Extract<ShellUpdatePlan, {capability: typeof ShellUpdateCapability.SELF_UPDATE}>;

interface ShellStageBackoff {
	readonly version: string;
	readonly failures: number;
	readonly retryAt: number;
}

export class DesktopUpdateRun {
	private readonly options: DesktopUpdateRunOptions;
	private readonly now: () => number;
	private readonly shellPlan: ShellSelfUpdatePlan | null;
	private launchSettled = false;
	private shellStageBackoff: ShellStageBackoff | null = null;
	private shellInstallFailed = false;
	private lastCheck: DesktopUpdateCheck = {shellReady: false, modulesReady: false};

	public constructor(options: DesktopUpdateRunOptions) {
		this.options = options;
		this.now = options.now ?? Date.now;
		const plan = options.shellUpdatePlan;
		this.shellPlan = 'updater' in plan ? plan : null;
	}

	public markLaunchSettled(): void {
		this.launchSettled = true;
	}

	public async check({manual = false}: {readonly manual?: boolean} = {}): Promise<DesktopUpdateCheck> {
		const {logger} = this.options;
		if (manual) {
			this.shellStageBackoff = null;
		}
		const startedAt = this.now();
		const probe = await this.options.probe(manual);
		const modulesReady = probe.modulesChanged && (await this.options.stageModules());
		const shellReady = await this.stageShell(probe);
		const check = {shellReady, modulesReady};
		if (shellReady || modulesReady) {
			logger.info('Staged the desktop update in the background', {...check, elapsedMs: this.now() - startedAt});
		}
		this.lastCheck = check;
		return check;
	}

	public async start(): Promise<void> {
		const {logger} = this.options;
		const startedAt = this.now();
		if (!this.launchSettled) {
			logger.warn('Ignoring a desktop update start before the renderer confirmed its launch');
			return;
		}
		const check = this.lastCheck;
		if (check.shellReady) {
			if (this.shellInstallFailed && !check.modulesReady) {
				logger.warn('The shell update failed to install this session, opening the downloads page instead');
				await this.options.openDownloadsPage();
				return;
			}
			if (!(await this.confirmEndingCall())) return;
			await this.applyShell(check, startedAt);
			return;
		}
		if (check.modulesReady) {
			if (!(await this.confirmEndingCall())) return;
			await this.applyModulesInPlace(check, startedAt);
		}
	}

	private async confirmEndingCall(): Promise<boolean> {
		const {getAccountViewRegistry} = await import('@electron/main/AccountViewRegistry');
		const confirmed = (await getAccountViewRegistry()?.confirmRestartEndingCall('update')) ?? true;
		if (!confirmed) this.options.logger.info('Kept the update staged until the call ends');
		return confirmed;
	}

	private async stageShell(probe: DesktopUpdateProbe): Promise<boolean> {
		const plan = this.shellPlan;
		if (plan == null || !probe.shellNewer) {
			this.shellStageBackoff = null;
			return false;
		}
		if (this.isShellStageBackingOff(probe.shellLatestVersion)) {
			return false;
		}
		const {stageShellUpdate} = await import('@electron/main/ShellSelfUpdate');
		const result = await stageShellUpdate(plan);
		if (result.status === 'staged') {
			this.shellStageBackoff = null;
			return true;
		}
		this.backOffShellStage(probe.shellLatestVersion);
		return false;
	}

	private backOffShellStage(version: string): void {
		const previous = this.shellStageBackoff;
		const failures = previous != null && previous.version === version ? previous.failures + 1 : 1;
		const retryInMs = Math.min(SHELL_STAGE_RETRY_BASE_MS * 2 ** (failures - 1), SHELL_STAGE_RETRY_CAP_MS);
		this.shellStageBackoff = {version, failures, retryAt: this.now() + retryInMs};
		this.options.logger.warn('Backing off before staging the shell update again', {version, failures, retryInMs});
	}

	private async applyShell(check: DesktopUpdateCheck, startedAt: number): Promise<void> {
		const {logger} = this.options;
		await this.flushBootState();
		const {applyStagedShellUpdate} = await import('@electron/main/ShellSelfUpdate');
		const failure = applyStagedShellUpdate();
		if (failure == null) {
			logger.info('Applying the staged shell update, the app restarts now', {elapsedMs: this.now() - startedAt});
			return;
		}
		logger.error('The staged shell update failed to apply', failure);
		if (failure.reason === 'install-failed') {
			this.shellInstallFailed = true;
		}
		this.publish({shellReady: false, modulesReady: check.modulesReady});
		this.options.reportFailure?.(failure);
	}

	private async applyModulesInPlace(check: DesktopUpdateCheck, startedAt: number): Promise<void> {
		const {logger, takeover} = this.options;
		await this.flushBootState();
		let launchAttempt: ModuleLaunchAttempt | null;
		try {
			launchAttempt = await this.options.activateStagedModules();
		} catch (error) {
			logger.error(
				'The staged module update failed to activate, the app keeps running on the installed modules',
				error,
			);
			this.publish({shellReady: check.shellReady, modulesReady: false});
			this.options.reportFailure?.({reason: 'install-failed', detail: describeFailure(error)});
			return;
		}
		this.publish({shellReady: check.shellReady, modulesReady: false});
		logger.info('Activated the staged module update in place', {
			activated: launchAttempt != null,
			elapsedMs: this.now() - startedAt,
		});
		if (launchAttempt != null) {
			const {prepareBootStateReload} = await import('@electron/main/BootState');
			await prepareBootStateReload();
			await takeover.reloadInPlace(launchAttempt);
		}
	}

	private async flushBootState(): Promise<void> {
		const [{requestBootStateFlush}, {getAppContents}, {getAccountViewRegistry}] = await Promise.all([
			import('@electron/main/BootState'),
			import('@electron/main/Window'),
			import('@electron/main/AccountViewRegistry'),
		]);
		const registry = getAccountViewRegistry();
		if (registry !== null) {
			await registry.flushBootStateAll(BOOT_STATE_FLUSH_TIMEOUT_MS);
			this.options.logger.info('Flushed the boot state of every loaded account view before applying the update');
			return;
		}
		const result = await requestBootStateFlush(getAppContents(), BOOT_STATE_FLUSH_TIMEOUT_MS);
		this.options.logger.info('Flushed the boot state before applying the update', {result});
	}

	private isShellStageBackingOff(version: string): boolean {
		const backoff = this.shellStageBackoff;
		return backoff != null && backoff.version === version && this.now() < backoff.retryAt;
	}

	private publish(check: DesktopUpdateCheck): void {
		this.lastCheck = check;
		publishDesktopUpdateCheck(check);
	}
}
