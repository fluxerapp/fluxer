// SPDX-License-Identifier: AGPL-3.0-or-later

import {spawn} from 'node:child_process';
import {existsSync} from 'node:fs';
import {createRequire} from 'node:module';
import path from 'node:path';
import {errorMessage} from '@electron/common/ErrorMessage';
import {getDesktopDistributionPath} from '@electron/main/DesktopDistributionPath';
import {
	type FluxerVoiceImportedPreviewTexture,
	FluxerVoicePreviewSurfaces,
	type FluxerVoicePreviewTextureInfo,
	type FluxerVoiceSurfaceReceiver,
} from '@electron/main/FluxerVoicePreviewSurfaces';
import {FLUXER_VOICE_VIRTUAL_AUDIO_ENV, getVoiceVirtualAudioConfig} from '@electron/main/LaunchOptions';
import {getLinuxSessionType} from '@electron/main/LinuxSession';
import type {FluxerVoiceScreenAudioTarget} from '@electron/main/NativeAudioSink';
import {
	type NativeBinaryIdentity,
	nativeBinaryIdentity,
	readNativeProbePass,
	recordNativeProbePass,
} from '@electron/main/NativeProbeCache';
import {
	createPrivilegedRendererDocumentOwners,
	requirePrivilegedRendererDocumentSender,
} from '@electron/main/PrivilegedRendererDocuments';
import {isSameRendererDocument, type RendererDocumentOwner} from '@electron/main/RendererDocumentOwnership';
import {setStreamingPriorityVoiceHosts} from '@electron/main/StreamingPriority';
import {isActiveOrLeaseHolderContents} from '@electron/main/TabsViewLookup';
import {getMainWindow, isAppDocumentWindowContents} from '@electron/main/Window';
import {
	FLUXER_VOICE_HOST_ENGINE_METHODS,
	FLUXER_VOICE_HOST_OUTPUT_FILE_NAME,
	FLUXER_VOICE_HOST_SERVICE_NAME,
	type FluxerVoicePortalSelection,
	type FluxerVoiceRestoreTokenUpdate,
	type MainToFluxerVoiceHostMessage,
	readFluxerVoiceHostWarmed,
	readFluxerVoicePreviewSlot,
	readFluxerVoiceRestoreTokenUpdate,
} from '@electron/voice-host/FluxerVoiceHostProtocol';
import {
	FLUXER_VOICE_CHANNELS,
	FluxerVoiceHardwareProbe,
	type FluxerVoiceHostExit,
	FluxerVoiceHostExitCode,
	type FluxerVoiceNativeCapabilities,
	type FluxerVoicePortDelivery,
	FluxerVoicePortRefusal,
	type FluxerVoicePortResult,
	parseFluxerVoiceNativeCapabilities,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import {
	app,
	type ForkOptions,
	ipcMain,
	MessageChannelMain,
	type MessagePortMain,
	sharedTexture,
	utilityProcess,
} from 'electron';
import log from 'electron-log';

const FLUXER_VOICE_ADDON_PACKAGE = '@fluxer/fluxer-voice';
const FLUXER_VOICE_SKIP_NATIVE_PROBE_ENV = 'FLUXER_VOICE_SKIP_NATIVE_PROBE';
const FLUXER_VOICE_RESTART_BUDGET = 1;
const FLUXER_VOICE_CALL_CONNECTIONS_MAX = 1;
const FLUXER_VOICE_MIC_TEST_CONNECTIONS_MAX = 1;
const FLUXER_VOICE_OWN_STREAM_CONNECTIONS_MAX = 1;
const FLUXER_VOICE_WATCHED_STREAM_CONNECTIONS_MAX = 16;
const FLUXER_VOICE_DOCUMENT_CONNECTIONS_MAX =
	FLUXER_VOICE_CALL_CONNECTIONS_MAX +
	FLUXER_VOICE_MIC_TEST_CONNECTIONS_MAX +
	FLUXER_VOICE_OWN_STREAM_CONNECTIONS_MAX +
	FLUXER_VOICE_WATCHED_STREAM_CONNECTIONS_MAX;
const FLUXER_VOICE_HOSTS_PER_CONNECTION_MAX = 2;
const FLUXER_VOICE_DOCUMENT_HOSTS_MAX = FLUXER_VOICE_HOSTS_PER_CONNECTION_MAX * FLUXER_VOICE_DOCUMENT_CONNECTIONS_MAX;
const FLUXER_VOICE_HOST_SHUTDOWN_TIMEOUT_MS = 2_000;
const FLUXER_VOICE_PROBE_TIMEOUT_MS = 20_000;
const FLUXER_VOICE_PROBE_OUTPUT_MAX_CHARS = 64 * 1024;
const FLUXER_VOICE_MANIFEST_PROBE_WAIT_MS = 5_000;
const FLUXER_VOICE_SPARE_IDLE_MS = 3 * 60_000;
const FLUXER_VOICE_PROBE_SURFACE = [...FLUXER_VOICE_HOST_ENGINE_METHODS, 'getSettledCapabilities'];

const FLUXER_VOICE_PROBE_SCRIPT = `
const modulePath = process.argv[1];
function finish(code, record) {
	require('node:fs').writeSync(1, JSON.stringify(record) + '\\n');
	process.exit(code);
}
let addon;
try {
	addon = require(modulePath);
} catch (error) {
	finish(2, {ok: false, stage: 'require', message: String(error && error.message ? error.message : error)});
}
if (addon.loadError) {
	finish(3, {ok: false, stage: 'load', message: String(addon.loadError.message || addon.loadError)});
}
if (typeof addon.FluxerVoiceNative !== 'function') {
	finish(3, {ok: false, stage: 'load', message: 'no FluxerVoiceNative class'});
}
let engine;
try {
	engine = new addon.FluxerVoiceNative();
} catch (error) {
	finish(4, {ok: false, stage: 'construct', message: String(error && error.message ? error.message : error)});
}
const missing = ${JSON.stringify(FLUXER_VOICE_PROBE_SURFACE)}.filter((method) => typeof engine[method] !== 'function');
if (missing.length > 0) {
	finish(5, {ok: false, stage: 'surface', message: 'missing ' + missing.join(', ')});
}
let capabilities;
try {
	capabilities = engine.getSettledCapabilities();
} catch (error) {
	finish(4, {ok: false, stage: 'capabilities', message: String(error && error.message ? error.message : error)});
}
finish(0, {ok: true, capabilities});
`;

interface FluxerVoiceHostProcess {
	postMessage(message: MainToFluxerVoiceHostMessage, transfer?: ReadonlyArray<unknown>): void;
	onExit(listener: (code: number) => void): void;
	onMessage(listener: (message: unknown) => void): void;
	onSpawn(listener: () => void): void;
	pid(): number | null;
	kill(): void;
}

interface FluxerVoiceRendererLink {
	parentWindow(): string;
	createPortPair(): {readonly host: unknown; readonly renderer: unknown};
	deliver(port: unknown, delivery: FluxerVoicePortDelivery): boolean;
	notifyExit(exit: FluxerVoiceHostExit): void;
	isCurrent(): boolean;
	isSameDocument(other: FluxerVoiceRendererLink): boolean;
	watchInvalidation(onInvalidated: () => void): {dispose(): void};
	sendPreviewTexture(texture: FluxerVoiceImportedPreviewTexture, portId: number, slot: number): Promise<void>;
}

interface FluxerVoicePreviewSurfaceReceiverHandle {
	readonly endpoint: string;
	deliver(
		hostPid: number | null,
		surface: unknown,
		send: (texture: FluxerVoiceImportedPreviewTexture, slot: number) => Promise<void>,
	): Promise<boolean>;
	close(): void;
}

interface FluxerVoicePreviewSurfaceSink {
	open(hostPid: number | null): FluxerVoicePreviewSurfaceReceiverHandle | null;
	discard(surface: unknown): void;
}

interface FluxerVoiceHostControllerDependencies {
	readonly fork: () => FluxerVoiceHostProcess;
	readonly nativeAvailable: () => Promise<boolean>;
	readonly unavailableReason?: () => FluxerVoicePortRefusal;
	readonly log: (level: 'info' | 'warn' | 'error', message: string, detail?: unknown) => void;
	readonly setTimeout: (callback: () => void, delayMs: number) => unknown;
	readonly clearTimeout: (timer: unknown) => void;
	readonly previewSurfaces?: FluxerVoicePreviewSurfaceSink;
	readonly cachedCapabilities?: () => FluxerVoiceNativeCapabilities | null;
	readonly hostProcessesChanged?: (processIds: ReadonlyArray<number>, exitedProcessIds: ReadonlyArray<number>) => void;
}

interface FluxerVoiceHostEntry {
	readonly process: FluxerVoiceHostProcess;
	link: FluxerVoiceRendererLink;
	portId: number;
	readonly exited: Promise<void>;
	readonly markExited: () => void;
	watcher: {dispose(): void} | null;
	killTimer: unknown;
	hasExited: boolean;
	processId: number | null;
	preview: FluxerVoicePreviewSurfaceReceiverHandle | null;
}

function refuse(reason: FluxerVoicePortRefusal): FluxerVoicePortResult {
	return {ok: false, reason};
}

class FluxerVoiceHostController {
	private readonly deps: FluxerVoiceHostControllerDependencies;
	private readonly attached: Array<FluxerVoiceHostEntry> = [];
	private spare: FluxerVoiceHostEntry | null = null;
	private spareTimer: unknown = null;
	private readonly retiring = new Set<FluxerVoiceHostEntry>();
	private readonly restoreTokens = new Map<FluxerVoicePortalSelection, string>();
	private crashes = 0;
	private nextPortId = 1;
	private stopping = false;
	private publishedProcessIds: ReadonlyArray<number> = [];

	constructor(deps: FluxerVoiceHostControllerDependencies) {
		this.deps = deps;
	}

	get crashCount(): number {
		return this.crashes;
	}

	async prewarm(link: FluxerVoiceRendererLink): Promise<boolean> {
		if (!(await this.admits(link))) {
			return false;
		}
		const spare = this.spare;
		if (spare !== null) {
			if (spare.link.isSameDocument(link)) {
				this.armSpareIdle(spare);
				return true;
			}
			this.retire(spare);
		}
		const entry = this.forkEntry(link);
		if (entry === null) {
			return false;
		}
		this.spare = entry;
		entry.process.postMessage({type: 'warm'});
		entry.watcher = link.watchInvalidation(() => this.retire(entry));
		this.armSpareIdle(entry);
		return true;
	}

	async requestPort(link: FluxerVoiceRendererLink): Promise<FluxerVoicePortResult> {
		if (this.stopping) {
			return refuse(FluxerVoicePortRefusal.SHUTTING_DOWN);
		}
		const available = await this.deps.nativeAvailable();
		if (this.stopping) {
			return refuse(FluxerVoicePortRefusal.SHUTTING_DOWN);
		}
		if (!available) {
			return refuse(this.deps.unavailableReason?.() ?? FluxerVoicePortRefusal.UNAVAILABLE);
		}
		if (this.crashes > FLUXER_VOICE_RESTART_BUDGET) {
			return refuse(FluxerVoicePortRefusal.RESTART_BUDGET_SPENT);
		}
		if (!link.isCurrent()) {
			return refuse(FluxerVoicePortRefusal.STALE_DOCUMENT);
		}
		if (this.attachedTo(link) >= FLUXER_VOICE_DOCUMENT_HOSTS_MAX) {
			this.deps.log('warn', 'The renderer document already has every voice host it may have', {
				hosts: FLUXER_VOICE_DOCUMENT_HOSTS_MAX,
			});
			return refuse(FluxerVoicePortRefusal.HOST_LIMIT);
		}
		const entry = this.adoptSpare(link) ?? this.forkEntry(link);
		if (entry === null) {
			return refuse(FluxerVoicePortRefusal.FORK_FAILED);
		}
		entry.link = link;
		entry.portId = this.nextPortId++;
		this.attached.push(entry);
		this.publishHostProcesses();
		const pair = link.createPortPair();
		const cachedCapabilities = this.deps.cachedCapabilities?.() ?? null;
		entry.process.postMessage(
			{
				type: 'attach',
				parentWindow: link.parentWindow(),
				restoreTokens: Object.fromEntries(this.restoreTokens),
				...(cachedCapabilities === null ? {} : {cachedCapabilities}),
			},
			[pair.host],
		);
		if (!link.deliver(pair.renderer, {portId: entry.portId})) {
			this.retire(entry);
			return refuse(FluxerVoicePortRefusal.STALE_DOCUMENT);
		}
		entry.watcher = link.watchInvalidation(() => this.retire(entry));
		return {ok: true, portId: entry.portId};
	}

	private async admits(link: FluxerVoiceRendererLink): Promise<boolean> {
		if (this.stopping) {
			return false;
		}
		const available = await this.deps.nativeAvailable();
		return available && !this.stopping && this.crashes <= FLUXER_VOICE_RESTART_BUDGET && link.isCurrent();
	}

	private forkEntry(link: FluxerVoiceRendererLink): FluxerVoiceHostEntry | null {
		let child: FluxerVoiceHostProcess;
		try {
			child = this.deps.fork();
		} catch (error) {
			this.crashes += 1;
			this.deps.log('error', 'The voice host could not start', {error: errorMessage(error), crashes: this.crashes});
			return null;
		}
		let markExited!: () => void;
		const exited = new Promise<void>((resolve) => {
			markExited = resolve;
		});
		const entry: FluxerVoiceHostEntry = {
			process: child,
			link,
			portId: 0,
			exited,
			markExited,
			watcher: null,
			killTimer: null,
			hasExited: false,
			processId: null,
			preview: null,
		};
		child.onExit((code) => this.handleExit(entry, code));
		child.onMessage((message) => this.handleMessage(entry, message));
		child.onSpawn(() => this.publishHostProcesses());
		return entry;
	}

	private adoptSpare(link: FluxerVoiceRendererLink): FluxerVoiceHostEntry | null {
		const spare = this.spare;
		if (spare === null) {
			return null;
		}
		if (!spare.link.isSameDocument(link)) {
			this.retire(spare);
			return null;
		}
		this.releaseSpare(spare);
		spare.watcher?.dispose();
		spare.watcher = null;
		return spare;
	}

	private armSpareIdle(entry: FluxerVoiceHostEntry): void {
		this.clearSpareTimer();
		this.spareTimer = this.deps.setTimeout(() => {
			this.spareTimer = null;
			if (this.spare === entry) {
				this.deps.log('info', 'The spare voice host idled out');
				this.retire(entry);
			}
		}, FLUXER_VOICE_SPARE_IDLE_MS);
	}

	private clearSpareTimer(): void {
		if (this.spareTimer !== null) {
			this.deps.clearTimeout(this.spareTimer);
			this.spareTimer = null;
		}
	}

	private releaseSpare(entry: FluxerVoiceHostEntry): void {
		if (this.spare !== entry) {
			return;
		}
		this.spare = null;
		this.clearSpareTimer();
	}

	screenAudioTarget(): FluxerVoiceScreenAudioTarget | null {
		const entry = this.newest();
		if (entry === null) {
			return null;
		}
		return {
			postScreenAudio: ({sampleRate, channels, samples}) => {
				if (!this.isLive(entry)) {
					return false;
				}
				try {
					entry.process.postMessage({type: 'screenAudioPcm', sampleRate, channels, samples});
				} catch (error) {
					this.deps.log('warn', 'The voice host did not take a screen audio frame', errorMessage(error));
					return false;
				}
				return true;
			},
			attachScreenAudioPort: (port) => {
				if (!this.isLive(entry)) {
					return false;
				}
				try {
					entry.process.postMessage({type: 'screenAudioPort'}, [port]);
				} catch (error) {
					this.deps.log('warn', 'The voice host did not take a screen audio port', errorMessage(error));
					return false;
				}
				return true;
			},
		};
	}

	shutdown(): Promise<void> {
		this.stopping = true;
		if (this.spare !== null) {
			this.retire(this.spare);
		}
		for (const entry of [...this.attached]) {
			this.retire(entry);
		}
		return Promise.all(Array.from(this.retiring, (entry) => entry.exited)).then(() => undefined);
	}

	private servesMedia(entry: FluxerVoiceHostEntry): boolean {
		return !entry.hasExited && !this.retiring.has(entry);
	}

	private processIdOf(entry: FluxerVoiceHostEntry): number | null {
		if (entry.processId === null && !entry.hasExited) {
			entry.processId = entry.process.pid();
		}
		return entry.processId;
	}

	private publishHostProcesses(exited: FluxerVoiceHostEntry | null = null): void {
		const processIds: Array<number> = [];
		for (const entry of this.attached) {
			const processId = this.servesMedia(entry) ? this.processIdOf(entry) : null;
			if (processId !== null && !processIds.includes(processId)) {
				processIds.push(processId);
			}
		}
		const exitedProcessId = exited === null ? null : this.processIdOf(exited);
		const exitedProcessIds =
			exitedProcessId !== null && this.publishedProcessIds.includes(exitedProcessId) ? [exitedProcessId] : [];
		const unchanged =
			processIds.length === this.publishedProcessIds.length &&
			processIds.every((processId, index) => this.publishedProcessIds[index] === processId);
		if (unchanged && exitedProcessIds.length === 0) {
			return;
		}
		this.publishedProcessIds = processIds;
		this.deps.hostProcessesChanged?.(processIds, exitedProcessIds);
	}

	private isLive(entry: FluxerVoiceHostEntry): boolean {
		return this.attached.includes(entry) && !entry.hasExited && !this.stopping && entry.link.isCurrent();
	}

	private attachedTo(link: FluxerVoiceRendererLink): number {
		return this.attached.filter((entry) => entry.link.isSameDocument(link)).length;
	}

	private newest(): FluxerVoiceHostEntry | null {
		const entry = this.attached.at(-1);
		return entry !== undefined && this.isLive(entry) ? entry : null;
	}

	private detach(entry: FluxerVoiceHostEntry): boolean {
		const index = this.attached.indexOf(entry);
		if (index === -1) {
			return false;
		}
		this.attached.splice(index, 1);
		return true;
	}

	private handleMessage(entry: FluxerVoiceHostEntry, message: unknown): void {
		const type = (message as {type?: unknown} | null)?.type;
		if (entry.hasExited) {
			if (type === 'previewSurface') {
				this.deps.previewSurfaces?.discard((message as {surface?: unknown}).surface);
			}
			return;
		}
		if (type === 'previewSurface') {
			this.deliverPreviewSurface(entry, (message as {surface?: unknown}).surface);
			return;
		}
		if (type === 'previewEndpointRequest') {
			this.openPreview(entry);
			return;
		}
		const restoreToken = readFluxerVoiceRestoreTokenUpdate(message);
		if (restoreToken !== null) {
			this.storeRestoreToken(entry, restoreToken);
			return;
		}
		const warmed = readFluxerVoiceHostWarmed(message);
		if (warmed !== null) {
			this.deps.log(warmed.ok ? 'info' : 'warn', 'The spare voice host finished loading the native engine', warmed);
		}
	}

	private storeRestoreToken(from: FluxerVoiceHostEntry, update: FluxerVoiceRestoreTokenUpdate): void {
		if (update.token === null) {
			this.restoreTokens.delete(update.selection);
		} else {
			this.restoreTokens.set(update.selection, update.token);
		}
		for (const entry of this.attached) {
			if (entry === from || entry.hasExited || this.retiring.has(entry)) {
				continue;
			}
			try {
				entry.process.postMessage(update);
			} catch (error) {
				this.deps.log('warn', 'The voice host did not take a portal restore token', errorMessage(error));
			}
		}
	}

	private deliverPreviewSurface(entry: FluxerVoiceHostEntry, surface: unknown): void {
		const slot = readFluxerVoicePreviewSlot((surface as {slot?: unknown} | null)?.slot);
		if (slot === null) {
			this.deps.previewSurfaces?.discard(surface);
			return;
		}
		const refuse = (): void => {
			if (entry.hasExited) {
				return;
			}
			try {
				entry.process.postMessage({type: 'previewSurfaceRefused', slot});
			} catch (error) {
				this.deps.log('warn', 'The voice host did not take a preview surface refusal', errorMessage(error));
			}
		};
		const preview = entry.preview;
		if (preview === null || !this.isLive(entry)) {
			this.deps.previewSurfaces?.discard(surface);
			refuse();
			return;
		}
		void preview
			.deliver(entry.process.pid(), surface, (texture, delivered) =>
				entry.link.sendPreviewTexture(texture, entry.portId, delivered),
			)
			.then((delivered) => {
				if (!delivered) {
					refuse();
				}
			});
	}

	private openPreview(entry: FluxerVoiceHostEntry): void {
		if (!this.isLive(entry)) {
			return;
		}
		entry.preview ??= this.deps.previewSurfaces?.open(this.processIdOf(entry)) ?? null;
		try {
			entry.process.postMessage({type: 'previewEndpoint', endpoint: entry.preview?.endpoint ?? ''});
		} catch (error) {
			this.deps.log('warn', 'The voice host did not take its preview endpoint', errorMessage(error));
		}
	}

	private closePreview(entry: FluxerVoiceHostEntry): void {
		const preview = entry.preview;
		entry.preview = null;
		preview?.close();
	}

	private retire(entry: FluxerVoiceHostEntry): void {
		this.detach(entry);
		this.closePreview(entry);
		this.releaseSpare(entry);
		entry.watcher?.dispose();
		entry.watcher = null;
		if (entry.hasExited || this.retiring.has(entry)) {
			this.publishHostProcesses();
			return;
		}
		this.retiring.add(entry);
		this.publishHostProcesses();
		try {
			entry.process.postMessage({type: 'shutdown'});
		} catch (error) {
			this.deps.log('warn', 'The voice host did not take the shutdown request', errorMessage(error));
		}
		entry.killTimer = this.deps.setTimeout(() => {
			entry.killTimer = null;
			this.deps.log('warn', 'The voice host did not exit in time, killing it', {portId: entry.portId});
			entry.process.kill();
		}, FLUXER_VOICE_HOST_SHUTDOWN_TIMEOUT_MS);
	}

	private handleExit(entry: FluxerVoiceHostEntry, code: number): void {
		if (entry.hasExited) {
			return;
		}
		entry.hasExited = true;
		if (entry.killTimer !== null) {
			this.deps.clearTimeout(entry.killTimer);
			entry.killTimer = null;
		}
		entry.watcher?.dispose();
		entry.watcher = null;
		this.retiring.delete(entry);
		entry.markExited();
		this.closePreview(entry);
		const attached = this.detach(entry);
		this.publishHostProcesses(entry);
		if (this.spare === entry) {
			this.releaseSpare(entry);
			if (code !== FluxerVoiceHostExitCode.CLEAN) {
				this.crashes += 1;
				this.deps.log('warn', 'The spare voice host exited unexpectedly', {code, crashes: this.crashes});
			}
			return;
		}
		if (!attached) {
			return;
		}
		if (code === FluxerVoiceHostExitCode.CLEAN) {
			this.deps.log('info', 'The voice host exited after its port closed', {portId: entry.portId});
			if (entry.link.isCurrent()) {
				entry.link.notifyExit({
					portId: entry.portId,
					code,
					restartable: this.crashes <= FLUXER_VOICE_RESTART_BUDGET,
				});
			}
			return;
		}
		this.crashes += 1;
		const restartable = this.crashes <= FLUXER_VOICE_RESTART_BUDGET;
		this.deps.log('warn', 'The voice host exited unexpectedly', {
			portId: entry.portId,
			code,
			crashes: this.crashes,
			restartable,
		});
		if (entry.link.isCurrent()) {
			entry.link.notifyExit({portId: entry.portId, code, restartable});
		}
	}
}

function fluxerVoiceAddonFileName(platform: NodeJS.Platform, arch: string): string | null {
	if (arch !== 'x64' && arch !== 'arm64') {
		return null;
	}
	switch (platform) {
		case 'darwin':
			return `fluxer-voice.darwin-${arch}.node`;
		case 'win32':
			return `fluxer-voice.win32-${arch}-msvc.node`;
		case 'linux':
			return `fluxer-voice.linux-${arch}-gnu.node`;
		default:
			return null;
	}
}

function fluxerVoiceAddonPath(packageEntry: string, platform: NodeJS.Platform, arch: string): string | null {
	const fileName = fluxerVoiceAddonFileName(platform, arch);
	if (fileName === null) {
		return null;
	}
	const asarSegment = `${path.sep}app.asar${path.sep}`;
	const packageDir = path.dirname(packageEntry);
	const nativeDir = packageDir.includes(asarSegment)
		? packageDir.replace(asarSegment, `${path.sep}app.asar.unpacked${path.sep}`)
		: packageDir;
	return path.join(nativeDir, fileName);
}

interface FluxerVoiceProbeRun {
	readonly code: number | null;
	readonly signal: string | null;
	readonly stdout: string;
	readonly stderr: string;
	readonly error: string | null;
}

interface FluxerVoiceNativeProbeDependencies {
	readonly resolvePackageEntry: () => string | null;
	readonly exists: (filePath: string) => boolean;
	readonly run: (modulePath: string, env: NodeJS.ProcessEnv) => Promise<FluxerVoiceProbeRun>;
	readonly virtualAudioConfig?: string | null;
	readonly refuseVirtualAudio?: () => void;
	readonly env?: NodeJS.ProcessEnv;
	readonly identify: (addonPath: string) => NativeBinaryIdentity | null;
	readonly cachedPass: (addonPath: string, identity: NativeBinaryIdentity) => unknown;
	readonly recordPass: (addonPath: string, identity: NativeBinaryIdentity, capabilities: unknown) => void;
	readonly remember: (capabilities: FluxerVoiceNativeCapabilities) => void;
	readonly platform: NodeJS.Platform;
	readonly arch: string;
	readonly log: (level: 'info' | 'warn' | 'error', message: string, detail?: unknown) => void;
}

function fluxerVoiceHostEnv(env: NodeJS.ProcessEnv, virtualAudioConfig: string | null): NodeJS.ProcessEnv {
	const {[FLUXER_VOICE_VIRTUAL_AUDIO_ENV]: _inherited, ...rest} = env;
	return virtualAudioConfig === null ? rest : {...rest, [FLUXER_VOICE_VIRTUAL_AUDIO_ENV]: virtualAudioConfig};
}

function reportsVirtualAudio(capabilities: FluxerVoiceNativeCapabilities): boolean {
	const {virtualAudio, audioBackend} = capabilities as {virtualAudio?: unknown; audioBackend?: unknown};
	if (virtualAudio !== true || typeof audioBackend !== 'object' || audioBackend === null) {
		return false;
	}
	const {input, output} = audioBackend as {input?: unknown; output?: unknown};
	return input === 'virtual' && output === 'virtual';
}

function lastJsonLine(stdout: string): unknown {
	const lines = stdout.trim().split('\n');
	for (let index = lines.length - 1; index >= 0; index -= 1) {
		const line = lines[index].trim();
		if (line.length === 0) continue;
		try {
			return JSON.parse(line);
		} catch {
			return null;
		}
	}
	return null;
}

async function probeFluxerVoiceNative(deps: FluxerVoiceNativeProbeDependencies): Promise<boolean> {
	if ((deps.virtualAudioConfig ?? null) === null) {
		return probeFluxerVoiceNativeOnce(deps);
	}
	let available = false;
	try {
		available = await probeFluxerVoiceNativeOnce(deps);
	} finally {
		if (!available) {
			deps.log(
				'error',
				'[FluxerVoice] --fluxer-voice-virtual-audio is set and the native engine is unavailable, refusing native and web calls',
				{virtualAudioConfig: deps.virtualAudioConfig},
			);
			deps.refuseVirtualAudio?.();
		}
	}
	return available;
}

async function probeFluxerVoiceNativeOnce(deps: FluxerVoiceNativeProbeDependencies): Promise<boolean> {
	const packageEntry = deps.resolvePackageEntry();
	if (packageEntry === null) {
		deps.log('info', '[FluxerVoice] The native addon is not installed');
		return false;
	}
	const addonPath = fluxerVoiceAddonPath(packageEntry, deps.platform, deps.arch);
	if (addonPath === null || !deps.exists(addonPath)) {
		deps.log('info', '[FluxerVoice] The native addon has no binary for this platform', {addonPath});
		return false;
	}
	const virtualAudioConfig = deps.virtualAudioConfig ?? null;
	const identity = deps.identify(addonPath);
	const cached =
		identity === null || virtualAudioConfig !== null
			? null
			: parseFluxerVoiceNativeCapabilities(deps.cachedPass(addonPath, identity));
	if (cached?.daveReady === true && cached.hardwareProbe !== FluxerVoiceHardwareProbe.PENDING) {
		deps.log('info', '[FluxerVoice] The native addon passed its probe for this binary before', cached);
		deps.remember(cached);
		return true;
	}
	const result = await deps.run(packageEntry, fluxerVoiceHostEnv(deps.env ?? process.env, virtualAudioConfig));
	const record = lastJsonLine(result.stdout) as {ok?: unknown; capabilities?: unknown} | null;
	const capabilities = record?.ok === true ? parseFluxerVoiceNativeCapabilities(record.capabilities) : null;
	if (result.code !== 0 || capabilities === null || !capabilities.daveReady) {
		deps.log('warn', '[FluxerVoice] The native addon probe failed, the web engine serves calls', {
			code: result.code,
			signal: result.signal,
			error: result.error,
			record,
			stderr: result.stderr,
		});
		return false;
	}
	if (virtualAudioConfig !== null) {
		if (!reportsVirtualAudio(capabilities)) {
			deps.log(
				'error',
				'[FluxerVoice] --fluxer-voice-virtual-audio is set but the native addon does not run on virtual audio devices, refusing native calls',
				{virtualAudioConfig, capabilities},
			);
			return false;
		}
		deps.remember(capabilities);
		deps.log('info', '[FluxerVoice] The native addon runs on virtual audio devices', capabilities);
		return true;
	}
	if (identity !== null) {
		deps.recordPass(addonPath, identity, capabilities);
	}
	deps.remember(capabilities);
	deps.log('info', '[FluxerVoice] The native addon probe passed', capabilities);
	return true;
}

function appendBounded(current: string, chunk: Buffer): string {
	return current.length >= FLUXER_VOICE_PROBE_OUTPUT_MAX_CHARS
		? current
		: (current + chunk.toString('utf8')).slice(0, FLUXER_VOICE_PROBE_OUTPUT_MAX_CHARS);
}

function runFluxerVoiceProbe(modulePath: string, env: NodeJS.ProcessEnv): Promise<FluxerVoiceProbeRun> {
	return new Promise((resolve) => {
		let stdout = '';
		let stderr = '';
		let settled = false;
		const settle = (run: FluxerVoiceProbeRun): void => {
			if (settled) return;
			settled = true;
			clearTimeout(timer);
			resolve(run);
		};
		const child = spawn(process.execPath, ['-e', FLUXER_VOICE_PROBE_SCRIPT, modulePath], {
			env: {...env, ELECTRON_RUN_AS_NODE: '1', [FLUXER_VOICE_SKIP_NATIVE_PROBE_ENV]: '1'},
			stdio: ['ignore', 'pipe', 'pipe'],
			windowsHide: true,
		});
		const timer = setTimeout(() => {
			child.kill();
			settle({
				code: null,
				signal: null,
				stdout,
				stderr,
				error: `probe timed out after ${FLUXER_VOICE_PROBE_TIMEOUT_MS} ms`,
			});
		}, FLUXER_VOICE_PROBE_TIMEOUT_MS);
		child.stdout.on('data', (chunk: Buffer) => {
			stdout = appendBounded(stdout, chunk);
		});
		child.stderr.on('data', (chunk: Buffer) => {
			stderr = appendBounded(stderr, chunk);
		});
		child.on('error', (error) => settle({code: null, signal: null, stdout, stderr, error: error.message}));
		child.on('close', (code, signal) => settle({code, signal, stdout, stderr, error: null}));
	});
}

const requireModule = createRequire(import.meta.url);

let nativeProbe: Promise<boolean> | null = null;
let nativeAvailability: Promise<boolean> | null = null;
let nativeManifest: FluxerVoiceNativeCapabilities | null = null;
let controller: FluxerVoiceHostController | null = null;
let nativeRefusal: FluxerVoicePortRefusal = FluxerVoicePortRefusal.UNAVAILABLE;

function launchVirtualAudioConfig(): string | null {
	return getVoiceVirtualAudioConfig(process.argv, app.isPackaged);
}

function startFluxerVoiceNativeProbe(): Promise<boolean> {
	nativeProbe ??= probeFluxerVoiceNative({
		resolvePackageEntry: () => {
			try {
				return requireModule.resolve(FLUXER_VOICE_ADDON_PACKAGE);
			} catch {
				return null;
			}
		},
		exists: existsSync,
		run: runFluxerVoiceProbe,
		virtualAudioConfig: launchVirtualAudioConfig(),
		refuseVirtualAudio: refuseVirtualAudioCalls,
		identify: (addonPath) => nativeBinaryIdentity(addonPath),
		cachedPass: (addonPath, identity) => readNativeProbePass(addonPath, identity)?.capabilities ?? null,
		recordPass: (addonPath, identity, capabilities) => recordNativeProbePass(addonPath, identity, {capabilities}),
		remember: (capabilities) => {
			nativeManifest = capabilities;
		},
		platform: process.platform,
		arch: process.arch,
		log: (level, message, detail) => (detail === undefined ? log[level](message) : log[level](message, detail)),
	}).catch((error: unknown) => {
		log.warn('[FluxerVoice] The native addon probe threw', error);
		return false;
	});
	return nativeProbe;
}

function settleWithin(probe: Promise<boolean>, waitMs: number, onLate: () => void): Promise<boolean> {
	return new Promise((resolve) => {
		const timer = setTimeout(() => {
			onLate();
			resolve(false);
		}, waitMs);
		void probe.then((available) => {
			clearTimeout(timer);
			resolve(available);
		});
	});
}

function settleFluxerVoiceNative(
	probe: Promise<boolean>,
	virtualAudio: boolean,
	refuseVirtualAudio: () => void,
	logLate: (level: 'warn' | 'error', message: string) => void,
): Promise<boolean> {
	if (!virtualAudio) {
		return settleWithin(probe, FLUXER_VOICE_MANIFEST_PROBE_WAIT_MS, () =>
			logLate(
				'warn',
				'[FluxerVoice] The native addon probe did not finish in time, the web engine serves calls this session',
			),
		);
	}
	return settleWithin(probe, FLUXER_VOICE_PROBE_TIMEOUT_MS, () => {
		refuseVirtualAudio();
		logLate(
			'error',
			'[FluxerVoice] The native addon probe did not finish in time under --fluxer-voice-virtual-audio, refusing native and web calls',
		);
	});
}

function refuseVirtualAudioCalls(): void {
	nativeRefusal = FluxerVoicePortRefusal.VIRTUAL_AUDIO_UNAVAILABLE;
}

export function resolveFluxerVoiceNative(): Promise<boolean> {
	nativeAvailability ??= settleFluxerVoiceNative(
		startFluxerVoiceNativeProbe(),
		launchVirtualAudioConfig() !== null,
		refuseVirtualAudioCalls,
		(level, message) => log[level](message),
	);
	return nativeAvailability;
}

function hostEnvOverride(
	env: NodeJS.ProcessEnv,
	virtualAudioConfig: string | null,
): {readonly env?: NodeJS.ProcessEnv} {
	if (virtualAudioConfig === null && env[FLUXER_VOICE_VIRTUAL_AUDIO_ENV] === undefined) {
		return {};
	}
	return {env: fluxerVoiceHostEnv(env, virtualAudioConfig)};
}

function fluxerVoiceHostForkOptions(
	platform: NodeJS.Platform,
	isPackaged: boolean,
	virtualAudioConfig: string | null = null,
	env: NodeJS.ProcessEnv = process.env,
): ForkOptions {
	return {
		serviceName: FLUXER_VOICE_HOST_SERVICE_NAME,
		stdio: 'pipe',
		...hostEnvOverride(env, isPackaged ? null : virtualAudioConfig),
		...(platform === 'darwin' && !isPackaged ? {allowLoadingUnsignedLibraries: true} : {}),
	};
}

function forkFluxerVoiceHost(): FluxerVoiceHostProcess {
	const child = utilityProcess.fork(
		getDesktopDistributionPath('voice-host', FLUXER_VOICE_HOST_OUTPUT_FILE_NAME),
		[],
		fluxerVoiceHostForkOptions(process.platform, app.isPackaged, launchVirtualAudioConfig()),
	);
	child.stdout?.on('data', (chunk: Buffer) => log.info('[FluxerVoiceHost]', chunk.toString('utf8').trimEnd()));
	child.stderr?.on('data', (chunk: Buffer) => log.warn('[FluxerVoiceHost]', chunk.toString('utf8').trimEnd()));
	return {
		postMessage: (message, transfer) => child.postMessage(message, (transfer ?? []) as Array<MessagePortMain>),
		onExit: (listener) => {
			child.on('exit', listener);
		},
		onMessage: (listener) => {
			child.on('message', listener);
		},
		onSpawn: (listener) => {
			child.once('spawn', listener);
		},
		pid: () => child.pid ?? null,
		kill: () => {
			child.kill();
		},
	};
}

interface FluxerVoiceParentWindowSource {
	readonly platform: NodeJS.Platform;
	readonly linuxSession: string;
	readonly ozonePlatform: string;
	readonly handle: Buffer | null;
}

function fluxerVoiceParentWindow(source: FluxerVoiceParentWindowSource): string {
	if (source.platform !== 'linux' || source.handle === null) {
		return '';
	}
	const x11Window =
		source.ozonePlatform === 'x11' || (source.ozonePlatform !== 'wayland' && source.linuxSession !== 'wayland');
	if (!x11Window || (source.handle.length !== 4 && source.handle.length !== 8)) {
		return '';
	}
	return source.handle.every((byte) => byte === 0) ? '' : source.handle.toString('hex');
}

function mainWindowParentWindow(): string {
	if (process.platform !== 'linux') {
		return '';
	}
	const window = getMainWindow();
	return fluxerVoiceParentWindow({
		platform: process.platform,
		linuxSession: getLinuxSessionType(),
		ozonePlatform: app.commandLine.getSwitchValue('ozone-platform'),
		handle: window === null || window.isDestroyed() ? null : window.getNativeWindowHandle(),
	});
}

const rendererLinkOwners = new WeakMap<FluxerVoiceRendererLink, RendererDocumentOwner>();

function rendererLink(owner: RendererDocumentOwner): FluxerVoiceRendererLink {
	const link: FluxerVoiceRendererLink = {
		parentWindow: mainWindowParentWindow,
		createPortPair: () => {
			const {port1, port2} = new MessageChannelMain();
			return {host: port1, renderer: port2};
		},
		deliver: (port, delivery) => {
			if (!owner.isCurrent()) {
				(port as MessagePortMain).close();
				return false;
			}
			owner.frame.postMessage(FLUXER_VOICE_CHANNELS.port, delivery, [port as MessagePortMain]);
			return true;
		},
		notifyExit: (exit) => {
			if (owner.isCurrent()) {
				owner.frame.postMessage(FLUXER_VOICE_CHANNELS.hostExited, exit);
			}
		},
		isCurrent: () => owner.isCurrent(),
		isSameDocument: (other) => {
			const otherOwner = rendererLinkOwners.get(other);
			return otherOwner !== undefined && isSameRendererDocument(owner, otherOwner);
		},
		watchInvalidation: (onInvalidated) => owner.watchInvalidation(() => onInvalidated()),
		sendPreviewTexture: (texture, portId, slot) => {
			if (!owner.isCurrent()) {
				return Promise.reject(new Error('The voice renderer document changed'));
			}
			return sharedTexture.sendSharedTexture(
				{frame: owner.frame, importedSharedTexture: texture as Electron.SharedTextureImported},
				portId,
				slot,
			);
		},
	};
	rendererLinkOwners.set(link, owner);
	return link;
}

interface FluxerVoiceSurfaceReceiverClass {
	new (peerPid: number): FluxerVoiceSurfaceReceiver;
}

function loadSurfaceReceiver(hostPid: number): FluxerVoiceSurfaceReceiver | null {
	const addon = requireModule(FLUXER_VOICE_ADDON_PACKAGE) as {
		FluxerVoiceSurfaceReceiver?: unknown;
		loadError?: unknown;
	};
	if (addon.loadError instanceof Error || typeof addon.FluxerVoiceSurfaceReceiver !== 'function') {
		return null;
	}
	return new (addon.FluxerVoiceSurfaceReceiver as FluxerVoiceSurfaceReceiverClass)(hostPid);
}

function discardPreviewHandle(ntHandle: number): void {
	const addon = requireModule(FLUXER_VOICE_ADDON_PACKAGE) as {discardPreviewHandle?: unknown};
	if (typeof addon.discardPreviewHandle === 'function') {
		(addon.discardPreviewHandle as (ntHandle: number) => void)(ntHandle);
	}
}

function createPreviewSurfaces(): FluxerVoicePreviewSurfaces {
	return new FluxerVoicePreviewSurfaces({
		receiver: loadSurfaceReceiver,
		importTexture: (info: FluxerVoicePreviewTextureInfo) =>
			sharedTexture.importSharedTexture({textureInfo: info as Electron.SharedTextureImportTextureInfo}),
		discardHandle: discardPreviewHandle,
		log: (message, detail) => log.warn(`[FluxerVoice] ${message}`, detail),
	});
}

export function registerFluxerVoiceHost(): void {
	if (controller !== null) {
		return;
	}
	const host = new FluxerVoiceHostController({
		fork: forkFluxerVoiceHost,
		nativeAvailable: resolveFluxerVoiceNative,
		unavailableReason: () => nativeRefusal,
		log: (level, message, detail) =>
			detail === undefined ? log[level](`[FluxerVoice] ${message}`) : log[level](`[FluxerVoice] ${message}`, detail),
		setTimeout: (callback, delayMs) => setTimeout(callback, delayMs),
		clearTimeout: (timer) => clearTimeout(timer as ReturnType<typeof setTimeout>),
		previewSurfaces: createPreviewSurfaces(),
		cachedCapabilities: () => nativeManifest,
		hostProcessesChanged: setStreamingPriorityVoiceHosts,
	});
	controller = host;
	const owners = createPrivilegedRendererDocumentOwners('FluxerVoiceHost');
	ipcMain.handle(FLUXER_VOICE_CHANNELS.requestPort, async (event): Promise<FluxerVoicePortResult> => {
		requirePrivilegedRendererDocumentSender(event, FLUXER_VOICE_CHANNELS.requestPort);
		if (!isFluxerVoiceAppContents(event.sender)) {
			return refuse(FluxerVoicePortRefusal.NOT_MAIN_WINDOW);
		}
		const owner = owners.capture(event, FLUXER_VOICE_CHANNELS.requestPort);
		return host.requestPort(rendererLink(owner));
	});
	ipcMain.handle(FLUXER_VOICE_CHANNELS.prewarm, async (event): Promise<boolean> => {
		requirePrivilegedRendererDocumentSender(event, FLUXER_VOICE_CHANNELS.prewarm);
		if (!isFluxerVoiceAppContents(event.sender)) {
			return false;
		}
		const owner = owners.capture(event, FLUXER_VOICE_CHANNELS.prewarm);
		return host.prewarm(rendererLink(owner));
	});
	ipcMain.handle(FLUXER_VOICE_CHANNELS.enableNative, async (event): Promise<boolean> => {
		requirePrivilegedRendererDocumentSender(event, FLUXER_VOICE_CHANNELS.enableNative);
		if (!isFluxerVoiceAppContents(event.sender)) {
			return false;
		}
		return resolveFluxerVoiceNative();
	});
}

function isFluxerVoiceAppContents(contents: Electron.WebContents): boolean {
	return isAppDocumentWindowContents(contents) && isActiveOrLeaseHolderContents(contents);
}

export function fluxerVoiceScreenAudioTarget(sender: Electron.WebContents): FluxerVoiceScreenAudioTarget | null {
	if (controller === null || !isFluxerVoiceAppContents(sender)) {
		return null;
	}
	return controller.screenAudioTarget();
}

export async function stopFluxerVoiceHost(): Promise<void> {
	const host = controller;
	if (host === null) {
		return;
	}
	controller = null;
	ipcMain.removeHandler(FLUXER_VOICE_CHANNELS.requestPort);
	ipcMain.removeHandler(FLUXER_VOICE_CHANNELS.prewarm);
	await host.shutdown();
}
