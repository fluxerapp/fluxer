// SPDX-License-Identifier: AGPL-3.0-or-later

import {execFileSync} from 'node:child_process';
import * as fs from 'node:fs';
import {createRequire} from 'node:module';
import * as path from 'node:path';
import * as esbuild from 'esbuild';

const ROOT_DIR = path.resolve(import.meta.dirname, '..');
const SRC_DIR = path.join(ROOT_DIR, 'src');
const DIST_DIR = path.join(ROOT_DIR, 'dist');
const BUILD_INFO_FILE_NAME = 'build-info.json';
const BUILD_IN_PROGRESS_FILE_NAME = '.build-in-progress';
const BUILD_IN_PROGRESS_FILE = path.join(DIST_DIR, BUILD_IN_PROGRESS_FILE_NAME);
const NATIVE_DIR = path.join(ROOT_DIR, 'native');
const MONOREPO_ROOT = path.join(ROOT_DIR, '..');
const FLUXER_VOICE_DESKTOP_DIR = path.join(MONOREPO_ROOT, 'fluxer_voice', 'desktop');
const APP_DIST_DIR = path.join(MONOREPO_ROOT, 'fluxer_app', 'dist');
const RENDERER_DIST_ENTRY_NAME = 'renderer';
const RENDERER_DIST_DIR = path.join(DIST_DIR, RENDERER_DIST_ENTRY_NAME);
const SPLASH_SRC_DIR = path.join(SRC_DIR, 'splash');
const SPLASH_DIST_DIR = path.join(DIST_DIR, 'splash');
const SPLASH_PRELOAD_FILE_NAME = 'splash.cjs';
const REQUIRED_RENDERER_ENTRIES = Object.freeze(['index.html', 'assets']);
const BUNDLED_RENDERER_ENTRIES = Object.freeze([...REQUIRED_RENDERER_ENTRIES, 'version.json']);
const BUNDLED_RENDERER_VERSION_PATTERN = /^\d+\.\d+\.\d+$/u;
const FORBIDDEN_RENDERER_ENTRIES = Object.freeze(['sw.js', 'sw.js.map']);
const SUPPORTED_BUILD_ARGUMENTS = Object.freeze(['--shared-assets', '--use-shared-renderer']);
const MAIN_LAUNCH_ENTRY_NAME = 'index';
const MAIN_BOOTSTRAP_ENTRY_NAME = 'Bootstrap';
const MAIN_BOOTSTRAP_OUTPUT_FILE_NAME = `${MAIN_BOOTSTRAP_ENTRY_NAME}.js`;
const MAIN_BOOTSTRAP_OUTPUT_FILE_DEFINE = '__FLUXER_MAIN_BOOTSTRAP_OUTPUT_FILE__';
const MAIN_APP_ENTRY_NAME = 'MainApp';
const MAIN_APP_OUTPUT_FILE_NAME = `${MAIN_APP_ENTRY_NAME}.js`;
const MAIN_APP_OUTPUT_FILE_DEFINE = '__FLUXER_MAIN_APP_OUTPUT_FILE__';
const MAIN_LAUNCH_SOURCE = path.join(SRC_DIR, 'main', 'LaunchEntry.ts');
const MAIN_BOOTSTRAP_SOURCE = path.join(SRC_DIR, 'main', 'Bootstrap.ts');
const MAIN_APP_SOURCE = path.join(SRC_DIR, 'main', 'index.ts');
const CERTIFICATE_WORKER_SOURCE = path.join(SRC_DIR, 'main', 'DesktopTrustedCertificatesWorker.ts');
const SPLASH_WINDOW_SOURCE = path.join(SRC_DIR, 'main', 'SplashWindow.ts');
const DESKTOP_TSCONFIG = path.join(ROOT_DIR, 'tsconfig.json');
const APP_SRC_DIR = path.join(MONOREPO_ROOT, 'fluxer_app', 'src');
const ACCOUNT_ENGINE_SOURCE = path.join(SRC_DIR, 'engine', 'AccountEngineMain.ts');
const ACCOUNT_ENGINE_CORE_SOURCE = path.join(APP_SRC_DIR, 'features', 'account_engine', 'core', 'index.ts');
const ACCOUNT_ENGINE_OUTPUT_FILE_NAME = 'AccountEngine.cjs';
const FAVORITES_COPIER_SOURCE = path.join(SRC_DIR, 'engine', 'FavoritesCopierMain.ts');
const FAVORITES_COPIER_OUTPUT_FILE_NAME = 'FavoritesCopier.cjs';
const FLUXER_VOICE_HOST_SOURCE = path.join(SRC_DIR, 'voice-host', 'FluxerVoiceHost.ts');
const FLUXER_VOICE_HOST_OUTPUT_FILE_NAME = 'FluxerVoiceHost.cjs';
const FLUXER_LOOPBACK_HOST_SOURCE = path.join(SRC_DIR, 'loopback-host', 'FluxerLoopbackHost.ts');
const FLUXER_LOOPBACK_HOST_OUTPUT_FILE_NAME = 'FluxerLoopbackHost.cjs';
const requireModule = createRequire(import.meta.url);
const isProduction =
	process.env.NODE_ENV === 'production' ||
	process.env.FLUXER_DESKTOP_PRODUCTION === 'true' ||
	process.env.GITHUB_ACTIONS === 'true';
const skipNative = process.env.FLUXER_SKIP_NATIVE === 'true';
const RENAMED_BUILD_ENV = {
	PUBLIC_BUILD_VERSION: 'BUILD_VERSION',
	PUBLIC_RELEASE_CHANNEL: 'BUILD_CHANNEL',
	RELEASE_CHANNEL: 'BUILD_CHANNEL',
};
for (const [oldName, newName] of Object.entries(RENAMED_BUILD_ENV)) {
	if (process.env[oldName] && !process.env[newName]) {
		throw new Error(`The desktop build no longer reads ${oldName}. Set ${newName} instead.`);
	}
}
const BUILD_CHANNELS = Object.freeze(['stable', 'canary', 'development']);
const BUILD_CHANNEL_DEFINE = '__FLUXER_BUILD_CHANNEL__';
function resolveBuildChannel() {
	const channel = process.env.BUILD_CHANNEL || 'stable';
	if (!BUILD_CHANNELS.includes(channel)) {
		throw new Error(`BUILD_CHANNEL must be one of ${BUILD_CHANNELS.join(', ')}, got ${JSON.stringify(channel)}.`);
	}
	return channel;
}
const buildChannel = resolveBuildChannel();
const shipsFluxerVoiceAddon = requireModule('./packaged-native-artifacts.cjs').shipsFluxerVoiceAddonOnChannel(
	buildChannel,
);
let embeddedBuildVersion = process.env.BUILD_VERSION || '';
const modulesEnabled = process.env.FLUXER_MODULES === '1' || process.env.FLUXER_MODULES === 'true';
const offlineBuild = process.env.FLUXER_OFFLINE === '1' || process.env.FLUXER_OFFLINE === 'true';
const packageLaunchCommand = process.env.FLUXER_LAUNCH_COMMAND || '';
function buildInfoDefines() {
	return {
		[BUILD_CHANNEL_DEFINE]: JSON.stringify(buildChannel),
		'process.env.BUILD_VERSION': JSON.stringify(embeddedBuildVersion),
		'process.env.FLUXER_MODULES': JSON.stringify(modulesEnabled ? '1' : ''),
		'process.env.FLUXER_OFFLINE': JSON.stringify(offlineBuild ? '1' : ''),
		'process.env.FLUXER_MOD_BUILDS_REPO': JSON.stringify(process.env.GITHUB_REPOSITORY || ''),
		'process.env.FLUXER_LAUNCH_COMMAND': JSON.stringify(packageLaunchCommand),
	};
}
const electronExternals = [
	'electron',
	'electron-log',
	'velopack',
	'@fluxer/app-store',
	'@fluxer/gateway-socket',
	'@fluxer/hardware-encoder',
	'@fluxer/webauthn',
	'hunspell-asm',
];
class UnsupportedDesktopBuildArgumentError extends Error {
	constructor(argument) {
		super(`Unsupported desktop build argument: ${argument}`);
		this.name = 'UnsupportedDesktopBuildArgumentError';
	}
}

class DuplicateDesktopBuildArgumentError extends Error {
	constructor(argument) {
		super(`Duplicate desktop build argument: ${argument}`);
		this.name = 'DuplicateDesktopBuildArgumentError';
	}
}

class SharedRendererConsumerConflictError extends Error {
	constructor() {
		super('--shared-assets produces the shared renderer and cannot be combined with --use-shared-renderer');
		this.name = 'SharedRendererConsumerConflictError';
	}
}

class RendererOutputIncompleteError extends Error {
	constructor(location, missing) {
		super(
			`Renderer output at ${location} is missing ${missing.join(', ')}. Run \`pnpm --filter fluxer_app build:desktop\`.`,
		);
		this.name = 'RendererOutputIncompleteError';
	}
}

class BundledRendererMissingError extends Error {
	constructor(location, missing) {
		super(`The shell bundles its renderer, so ${location} must still hold ${missing.join(', ')} after the prune step.`);
		this.name = 'BundledRendererMissingError';
	}
}

class BundledRendererVersionError extends Error {
	constructor(bundledVersion, buildVersion) {
		super(
			`The bundled renderer reports version ${JSON.stringify(bundledVersion)} and this shell is ${JSON.stringify(buildVersion)}. A shell that loads modules must bundle the renderer built for the same numeric version, because it serves whichever of the two is newer.`,
		);
		this.name = 'BundledRendererVersionError';
	}
}

function readBundledRendererVersion() {
	try {
		const parsed = JSON.parse(fs.readFileSync(path.join(RENDERER_DIST_DIR, 'version.json'), 'utf8'));
		return typeof parsed?.version === 'string' ? parsed.version : '';
	} catch {
		return '';
	}
}

function fallBackToBundledRendererVersion() {
	if (embeddedBuildVersion !== '') {
		return;
	}
	const bundledVersion = readBundledRendererVersion();
	if (BUNDLED_RENDERER_VERSION_PATTERN.test(bundledVersion)) {
		embeddedBuildVersion = bundledVersion;
	}
}

class RendererServiceWorkerPresentError extends Error {
	constructor(present) {
		super(
			`The desktop renderer bundle must not contain a service worker, found ${present.join(', ')} in ${RENDERER_DIST_DIR}.`,
		);
		this.name = 'RendererServiceWorkerPresentError';
	}
}

function findNodeBinary(rootDir) {
	const matches = [];
	for (const entry of fs.readdirSync(rootDir)) {
		if (entry.endsWith('.node')) matches.push(path.join(rootDir, entry));
	}
	return matches;
}

const ROOT_BIN_DIR = path.join(ROOT_DIR, 'node_modules', '.bin');

function toPackagePathParts(packageName) {
	const parts = packageName.split('/');
	if (parts.length === 2 && parts[0].startsWith('@')) {
		return parts;
	}
	return [packageName];
}

function addExistingPackageDir(packageDirs, packageDir) {
	if (!packageDir || !fs.existsSync(path.join(packageDir, 'package.json'))) {
		return;
	}
	const realPath = fs.realpathSync.native(packageDir);
	packageDirs.set(realPath, packageDir);
}

function findInstalledPackageDirs(packageName) {
	const packageDirs = new Map();
	const packagePathParts = toPackagePathParts(packageName);
	try {
		addExistingPackageDir(
			packageDirs,
			path.dirname(requireModule.resolve(`${packageName}/package.json`, {paths: [ROOT_DIR]})),
		);
	} catch {}
	addExistingPackageDir(packageDirs, path.join(ROOT_DIR, 'node_modules', ...packagePathParts));
	const pnpmRoot = path.join(ROOT_DIR, 'node_modules', '.pnpm');
	if (fs.existsSync(pnpmRoot)) {
		for (const entry of fs.readdirSync(pnpmRoot, {withFileTypes: true})) {
			if (!entry.isDirectory()) continue;
			addExistingPackageDir(packageDirs, path.join(pnpmRoot, entry.name, 'node_modules', ...packagePathParts));
		}
	}
	return Array.from(packageDirs.keys());
}

function addFilesFromDirectory(files, packageDir, relativeDir, predicate) {
	const absoluteDir = path.join(packageDir, relativeDir);
	if (!fs.existsSync(absoluteDir)) return;
	for (const entry of fs.readdirSync(absoluteDir, {withFileTypes: true})) {
		const relativePath = path.join(relativeDir, entry.name);
		const absolutePath = path.join(packageDir, relativePath);
		if (entry.isDirectory()) {
			addFilesFromDirectory(files, packageDir, relativePath, predicate);
		} else if (predicate(relativePath, absolutePath)) {
			files.add(relativePath);
		}
	}
}

function collectRuntimeArtifactPaths(packageDir) {
	const artifacts = new Set();
	for (const fileName of [
		'index.js',
		'index.d.ts',
		'binding.js',
		'binding.d.ts',
		'loader-diagnostics.cjs',
		'pure.cjs',
	]) {
		if (fs.existsSync(path.join(packageDir, fileName))) {
			artifacts.add(fileName);
		}
	}
	addFilesFromDirectory(artifacts, packageDir, 'lib', () => true);
	for (const entry of fs.readdirSync(packageDir, {withFileTypes: true})) {
		if (entry.isFile() && isNativeRuntimeSidecar(entry.name)) {
			artifacts.add(entry.name);
		}
	}
	return Array.from(artifacts).sort();
}

function isNativeRuntimeSidecar(fileName) {
	return fileName.endsWith('.node') || /\.so(?:\.|$)/.test(fileName) || /\.(?:dll|exe)$/i.test(fileName);
}

function electronArch() {
	return process.env.ELECTRON_ARCH || process.env.npm_config_arch || process.arch;
}

function primaryWinGameCaptureNodeFileName() {
	const arch = electronArch();
	const tag = platformTag(process.platform, arch);
	if (!tag || process.platform !== 'win32') {
		throw new Error(`Cannot resolve the primary win-game-capture node for ${process.platform}/${arch}`);
	}
	return `win-game-capture.${tag}.node`;
}

function removeStaleWinGameCaptureArtifacts(packageDir, primaryNodeFileName) {
	if (!fs.existsSync(packageDir)) return;
	const stale = fs
		.readdirSync(packageDir, {withFileTypes: true})
		.filter((entry) => {
			if (!entry.isFile()) return false;
			return (
				entry.name.startsWith('fluxer-game-hook.') ||
				entry.name.startsWith('fluxer-inject-helper.') ||
				entry.name.startsWith('fluxer-vulkan-layer.') ||
				(entry.name.startsWith('win-game-capture.') &&
					entry.name.endsWith('.node') &&
					entry.name !== primaryNodeFileName)
			);
		})
		.map((entry) => entry.name)
		.sort();
	for (const fileName of stale) {
		const artifactPath = path.join(packageDir, fileName);
		fs.rmSync(artifactPath);
		console.log(`  Removed stale @fluxer/win-game-capture artifact ${path.relative(ROOT_DIR, artifactPath)}`);
	}
}

function addWinGameCaptureRuntimeArtifacts(artifacts, tag) {
	artifacts.push({
		label: '@fluxer/win-game-capture',
		relativePath: `win-game-capture.${tag}.node`,
	});
}

function copyRuntimeArtifactsToInstalledPackages({label, packageDir}) {
	const primaryNodeFileName = label === '@fluxer/win-game-capture' ? primaryWinGameCaptureNodeFileName() : null;
	if (primaryNodeFileName) {
		removeStaleWinGameCaptureArtifacts(packageDir, primaryNodeFileName);
	}
	const artifacts = collectRuntimeArtifactPaths(packageDir);
	if (artifacts.length === 0) {
		return;
	}
	const sourceRealPath = fs.realpathSync.native(packageDir);
	const installedPackageDirs = findInstalledPackageDirs(label).filter(
		(installedPackageDir) => installedPackageDir !== sourceRealPath,
	);
	if (installedPackageDirs.length === 0) {
		return;
	}
	for (const installedPackageDir of installedPackageDirs) {
		if (primaryNodeFileName) {
			removeStaleWinGameCaptureArtifacts(installedPackageDir, primaryNodeFileName);
		}
		for (const artifact of artifacts) {
			const sourcePath = path.join(packageDir, artifact);
			const targetPath = path.join(installedPackageDir, artifact);
			fs.mkdirSync(path.dirname(targetPath), {recursive: true});
			fs.copyFileSync(sourcePath, targetPath);
		}
		console.log(
			`  Synced ${artifacts.length} runtime artifact(s) for ${label} into ${path.relative(ROOT_DIR, installedPackageDir)}`,
		);
	}
}

function platformTag(platform, arch) {
	if (platform === 'darwin') return `darwin-${arch}`;
	if (platform === 'win32') return `win32-${arch}-msvc`;
	if (platform === 'linux') return `linux-${arch}-gnu`;
	return null;
}

function expectedNativeRuntimeArtifacts(platform = process.platform, arch = electronArch()) {
	if (platform === 'darwin' && arch === 'universal') {
		return [
			...expectedNativeRuntimeArtifactsForArch(platform, 'arm64'),
			...expectedNativeRuntimeArtifactsForArch(platform, 'x64'),
		];
	}
	return expectedNativeRuntimeArtifactsForArch(platform, arch);
}

function expectedNativeRuntimeArtifactsForArch(platform, arch) {
	const tag = platformTag(platform, arch);
	if (!tag) return [];
	const artifacts = [];
	artifacts.push({
		label: '@fluxer/webauthn',
		relativePath: `webauthn.${tag}.node`,
		runtimeFiles: ['index.js', 'loader-diagnostics.cjs', 'pure.cjs'],
	});
	artifacts.push({
		label: '@fluxer/hardware-encoder',
		relativePath: `hardware-encoder.${tag}.node`,
		runtimeFiles: ['index.js'],
	});
	artifacts.push({
		label: '@fluxer/app-store',
		relativePath: `app-store.${tag}.node`,
		runtimeFiles: ['index.js', 'loader-diagnostics.cjs'],
	});
	artifacts.push({
		label: '@fluxer/gateway-socket',
		relativePath: `gateway-socket.${tag}.node`,
		runtimeFiles: ['index.js', 'loader-diagnostics.cjs'],
	});
	if (shipsFluxerVoiceAddon) {
		artifacts.push({
			label: '@fluxer/fluxer-voice',
			relativePath: `fluxer-voice.${tag}.node`,
			runtimeFiles: ['index.js', 'loader-diagnostics.cjs'],
		});
	}
	if (platform === 'darwin') {
		artifacts.push({
			label: '@fluxer/mac-app-audio',
			relativePath: `mac-app-audio.darwin-${arch}.node`,
		});
		artifacts.push({
			label: '@fluxer/mac-screen-capture',
			relativePath: `mac-screen-capture.darwin-${arch}.node`,
		});
		artifacts.push({
			label: '@fluxer/mac-clipboard',
			relativePath: `mac-clipboard.darwin-${arch}.node`,
		});
		artifacts.push({
			label: '@fluxer/mac-sysctl',
			relativePath: `mac-sysctl.darwin-${arch}.node`,
		});
		artifacts.push({
			label: '@fluxer/mac-tcc',
			relativePath: `mac-tcc.darwin-${arch}.node`,
		});
		artifacts.push({
			label: '@fluxer/macos-input-hook',
			relativePath: `macos-input-hook.darwin-${arch}.node`,
		});
		artifacts.push({
			label: '@fluxer/platform-info',
			relativePath: `platform-info.${tag}.node`,
			runtimeFiles: ['index.js', 'loader-diagnostics.cjs'],
		});
	} else if (platform === 'win32') {
		artifacts.push({
			label: '@fluxer/win-process-loopback',
			relativePath: `win-process-loopback.${tag}.node`,
		});
		addWinGameCaptureRuntimeArtifacts(artifacts, tag);
		artifacts.push({
			label: '@fluxer/win-clipboard',
			relativePath: `win-clipboard.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/win-shell',
			relativePath: `win-shell.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/windows-input-hook',
			relativePath: `windows-input-hook.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/platform-info',
			relativePath: `platform-info.${tag}.node`,
			runtimeFiles: ['index.js', 'loader-diagnostics.cjs'],
		});
	} else if (platform === 'linux') {
		artifacts.push({
			label: '@fluxer/linux-audio-capture',
			relativePath: `linux-audio-capture.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/linux-portals',
			relativePath: `linux-portals.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/linux-notifications',
			relativePath: `linux-notifications.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/linux-evdev',
			relativePath: `linux-evdev.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/system-hunspell',
			relativePath: `system-hunspell.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/linux-input-hook',
			relativePath: `linux-input-hook.${tag}.node`,
		});
		artifacts.push({
			label: '@fluxer/platform-info',
			relativePath: `platform-info.${tag}.node`,
			runtimeFiles: ['index.js', 'loader-diagnostics.cjs'],
		});
	}
	return artifacts;
}

function verifyInstalledNativeArtifacts() {
	if (skipNative) return;
	const missing = [];
	for (const artifact of expectedNativeRuntimeArtifacts()) {
		const packageDirs = findInstalledPackageDirs(artifact.label);
		if (packageDirs.length === 0) {
			missing.push(`${artifact.label}: package is not installed`);
			continue;
		}
		for (const packageDir of packageDirs) {
			for (const runtimeFile of artifact.runtimeFiles ?? ['index.js', 'loader-diagnostics.cjs']) {
				const runtimePath = path.join(packageDir, runtimeFile);
				if (!fs.existsSync(runtimePath)) {
					missing.push(`${artifact.label}: missing ${runtimeFile} in ${path.relative(ROOT_DIR, packageDir)}`);
				}
			}
			const artifactPath = path.join(packageDir, artifact.relativePath);
			if (!fs.existsSync(artifactPath)) {
				missing.push(`${artifact.label}: missing ${artifact.relativePath} in ${path.relative(ROOT_DIR, packageDir)}`);
			}
		}
	}
	if (missing.length > 0) {
		throw new Error(`Native runtime artifact sync failed:\n${missing.map((entry) => `  - ${entry}`).join('\n')}`);
	}
}

let fluxerCiBin = process.env.FLUXER_CI_BIN || '';

function compiledFluxerCiBin() {
	if (fluxerCiBin !== '') {
		return fluxerCiBin;
	}
	console.log('Building fluxer-ci without its S3 and HTTP features...');
	const output = execFileSync(
		'cargo',
		['build', '--locked', '--no-default-features', '-p', 'fluxer-ci', '--message-format=json-render-diagnostics'],
		{cwd: MONOREPO_ROOT, encoding: 'utf8', maxBuffer: 256 * 1024 * 1024, stdio: ['ignore', 'pipe', 'inherit']},
	);
	for (const line of output.split('\n')) {
		if (!line.startsWith('{')) continue;
		const message = JSON.parse(line);
		if (message.reason === 'compiler-artifact' && message.target?.name === 'fluxer-ci' && message.executable) {
			fluxerCiBin = message.executable;
		}
	}
	if (fluxerCiBin === '') {
		throw new Error('cargo build -p fluxer-ci did not report an executable');
	}
	return fluxerCiBin;
}

function runFluxerCi(args, {cwd = MONOREPO_ROOT, env = process.env} = {}) {
	console.log(`  $ fluxer-ci ${args.join(' ')}`);
	execFileSync(compiledFluxerCiBin(), args, {cwd, stdio: 'inherit', env});
}

function buildNativeAddon({label, dirName, packageDir = path.join(NATIVE_DIR, dirName)}) {
	if (!fs.existsSync(packageDir)) {
		throw new Error(`Native addon directory missing: ${packageDir}`);
	}
	const startedAt = Date.now();
	console.log(`Building native addon ${label}...`);
	const env = {
		...process.env,
		PATH: `${ROOT_BIN_DIR}${path.delimiter}${process.env.PATH || ''}`,
	};
	if (isProduction) {
		env.NODE_ENV = 'production';
		env.FLUXER_DESKTOP_PRODUCTION = 'true';
	}
	runFluxerCi(['build-desktop-native-addon'], {cwd: packageDir, env});
	const jsEntryPath = path.join(packageDir, 'index.js');
	if (!fs.existsSync(jsEntryPath)) {
		throw new Error(`${label}: JS entry missing at ${jsEntryPath} after build`);
	}
	const nodeBinaries = findNodeBinary(packageDir);
	if (nodeBinaries.length === 0) {
		throw new Error(`${label}: no Rust .node binary produced in the package root`);
	}
	console.log(
		`  ${label} built in ${Date.now() - startedAt}ms (binaries: ${nodeBinaries.map((file) => path.relative(packageDir, file)).join(', ')})`,
	);
	copyRuntimeArtifactsToInstalledPackages({label, packageDir});
}

function buildNativeAddons() {
	if (skipNative) {
		console.log('Skipping native addons (FLUXER_SKIP_NATIVE=true).');
		return;
	}
	buildNativeAddon({
		label: '@fluxer/webauthn',
		dirName: 'webauthn',
	});
	buildNativeAddon({
		label: '@fluxer/hardware-encoder',
		dirName: 'hardware-encoder',
	});
	buildNativeAddon({
		label: '@fluxer/app-store',
		dirName: 'app-store',
	});
	buildNativeAddon({
		label: '@fluxer/gateway-socket',
		dirName: 'gateway-socket',
	});
	if (shipsFluxerVoiceAddon) {
		buildNativeAddon({
			label: '@fluxer/fluxer-voice',
			dirName: 'fluxer-voice',
			packageDir: FLUXER_VOICE_DESKTOP_DIR,
		});
	}
	if (process.platform === 'darwin') {
		buildNativeAddon({
			label: '@fluxer/mac-app-audio',
			dirName: 'mac-app-audio',
		});
		buildNativeAddon({
			label: '@fluxer/mac-screen-capture',
			dirName: 'mac-screen-capture',
		});
		buildNativeAddon({
			label: '@fluxer/mac-clipboard',
			dirName: 'mac-clipboard',
		});
		buildNativeAddon({
			label: '@fluxer/mac-sysctl',
			dirName: 'mac-sysctl',
		});
		buildNativeAddon({
			label: '@fluxer/mac-tcc',
			dirName: 'mac-tcc',
		});
		buildNativeAddon({
			label: '@fluxer/macos-input-hook',
			dirName: 'macos-input-hook',
		});
		buildNativeAddon({
			label: '@fluxer/platform-info',
			dirName: 'platform-info',
		});
		verifyInstalledNativeArtifacts();
		return;
	}
	if (process.platform === 'win32') {
		buildNativeAddon({
			label: '@fluxer/win-process-loopback',
			dirName: 'win-process-loopback',
		});
		buildNativeAddon({
			label: '@fluxer/win-clipboard',
			dirName: 'win-clipboard',
		});
		buildNativeAddon({
			label: '@fluxer/win-shell',
			dirName: 'win-shell',
		});
		buildNativeAddon({
			label: '@fluxer/windows-input-hook',
			dirName: 'windows-input-hook',
		});
		buildNativeAddon({
			label: '@fluxer/win-game-capture',
			dirName: 'win-game-capture',
		});
		buildNativeAddon({
			label: '@fluxer/platform-info',
			dirName: 'platform-info',
		});
		verifyInstalledNativeArtifacts();
		return;
	}
	if (process.platform === 'linux') {
		buildNativeAddon({
			label: '@fluxer/linux-audio-capture',
			dirName: 'linux-audio-capture',
		});
		buildNativeAddon({
			label: '@fluxer/linux-portals',
			dirName: 'linux-portals',
		});
		buildNativeAddon({
			label: '@fluxer/linux-notifications',
			dirName: 'linux-notifications',
		});
		buildNativeAddon({
			label: '@fluxer/linux-evdev',
			dirName: 'linux-evdev',
		});
		buildNativeAddon({
			label: '@fluxer/system-hunspell',
			dirName: 'system-hunspell',
		});
		buildNativeAddon({
			label: '@fluxer/linux-input-hook',
			dirName: 'linux-input-hook',
		});
		buildNativeAddon({
			label: '@fluxer/platform-info',
			dirName: 'platform-info',
		});
		verifyInstalledNativeArtifacts();
		return;
	}
	console.log(`No native audio addon for platform ${process.platform}; skipping.`);
}

async function buildMain() {
	console.log('Building main process...');
	const certificateWorker = await esbuild.build({
		entryPoints: [CERTIFICATE_WORKER_SOURCE],
		bundle: true,
		write: false,
		platform: 'node',
		target: 'node22',
		format: 'cjs',
		minify: isProduction,
		tsconfig: DESKTOP_TSCONFIG,
	});
	const result = await esbuild.build({
		entryPoints: {
			[MAIN_LAUNCH_ENTRY_NAME]: MAIN_LAUNCH_SOURCE,
			[MAIN_BOOTSTRAP_ENTRY_NAME]: MAIN_BOOTSTRAP_SOURCE,
			[MAIN_APP_ENTRY_NAME]: MAIN_APP_SOURCE,
		},
		bundle: true,
		splitting: true,
		platform: 'node',
		target: 'node20',
		format: 'esm',
		outdir: path.join(DIST_DIR, 'main'),
		entryNames: '[name]',
		chunkNames: 'chunks/[name]-[hash]',
		absWorkingDir: ROOT_DIR,
		minify: isProduction,
		sourcemap: true,
		external: electronExternals,
		tsconfig: DESKTOP_TSCONFIG,
		metafile: true,
		define: {
			'process.env.NODE_ENV': JSON.stringify(isProduction ? 'production' : 'development'),
			[MAIN_APP_OUTPUT_FILE_DEFINE]: JSON.stringify(MAIN_APP_OUTPUT_FILE_NAME),
			__FLUXER_CERTIFICATE_WORKER_SOURCE__: JSON.stringify(certificateWorker.outputFiles[0].text),
			[MAIN_BOOTSTRAP_OUTPUT_FILE_DEFINE]: JSON.stringify(MAIN_BOOTSTRAP_OUTPUT_FILE_NAME),
			...buildInfoDefines(),
		},
		banner: {
			js: `import { createRequire as __createRequire } from 'node:module'; const require = __createRequire(import.meta.url);`,
		},
	});
	assertMainProcessEntryOutput(
		result.metafile,
		MAIN_LAUNCH_SOURCE,
		path.join(DIST_DIR, 'main', `${MAIN_LAUNCH_ENTRY_NAME}.js`),
	);
	assertMainProcessEntryOutput(
		result.metafile,
		MAIN_BOOTSTRAP_SOURCE,
		path.join(DIST_DIR, 'main', MAIN_BOOTSTRAP_OUTPUT_FILE_NAME),
	);
	assertMainProcessEntryOutput(
		result.metafile,
		MAIN_APP_SOURCE,
		path.join(DIST_DIR, 'main', MAIN_APP_OUTPUT_FILE_NAME),
	);
	assertSplashBundleOwnership(result.metafile);
	console.log('Main process build complete.');
}

class MainProcessBuildOutputError extends Error {
	constructor(entryPoint, expectedOutput, actualOutputs) {
		super(
			`Main process entry ${entryPoint} must emit ${expectedOutput} but emitted ${actualOutputs.length === 0 ? 'no entry output' : actualOutputs.join(', ')}`,
		);
		this.name = 'MainProcessBuildOutputError';
	}
}

function assertMainProcessEntryOutput(metafile, entryPoint, expectedOutput) {
	const actualOutputs = Object.entries(metafile.outputs)
		.filter(([, output]) => output.entryPoint != null && path.resolve(ROOT_DIR, output.entryPoint) === entryPoint)
		.map(([outputPath]) => path.resolve(ROOT_DIR, outputPath));
	if (actualOutputs.length !== 1 || actualOutputs[0] !== expectedOutput) {
		throw new MainProcessBuildOutputError(entryPoint, expectedOutput, actualOutputs);
	}
}

function entryOutputInputs(metafile, entryPoint) {
	const outputs = Object.entries(metafile.outputs);
	const start = outputs.find(
		([, output]) => output.entryPoint != null && path.resolve(ROOT_DIR, output.entryPoint) === entryPoint,
	);
	const inputs = new Set();
	const seen = new Set();
	const queue = start == null ? [] : [start[0]];
	while (queue.length > 0) {
		const outputPath = queue.shift();
		if (seen.has(outputPath) || metafile.outputs[outputPath] == null) {
			continue;
		}
		seen.add(outputPath);
		const output = metafile.outputs[outputPath];
		for (const input of Object.keys(output.inputs)) {
			inputs.add(path.resolve(ROOT_DIR, input));
		}
		for (const imported of output.imports) {
			queue.push(imported.path);
		}
	}
	return inputs;
}

function assertSplashBundleOwnership(metafile) {
	if (!entryOutputInputs(metafile, MAIN_BOOTSTRAP_SOURCE).has(SPLASH_WINDOW_SOURCE)) {
		throw new Error(`${MAIN_BOOTSTRAP_ENTRY_NAME}.js no longer bundles ${SPLASH_WINDOW_SOURCE}`);
	}
	if (entryOutputInputs(metafile, MAIN_APP_SOURCE).has(SPLASH_WINDOW_SOURCE)) {
		throw new Error(
			`${MAIN_APP_OUTPUT_FILE_NAME} reaches ${SPLASH_WINDOW_SOURCE}, so the splash would load twice with two copies of its state. Talk to the splash through ModuleBootHandoff instead.`,
		);
	}
}

function copySplashAssets() {
	console.log('Copying splash assets...');
	fs.rmSync(SPLASH_DIST_DIR, {force: true, recursive: true});
	fs.cpSync(SPLASH_SRC_DIR, SPLASH_DIST_DIR, {recursive: true});
	fs.copyFileSync(
		path.join(SRC_DIR, 'preload', SPLASH_PRELOAD_FILE_NAME),
		path.join(DIST_DIR, 'preload', SPLASH_PRELOAD_FILE_NAME),
	);
	console.log(`  Splash assets copied to ${path.relative(ROOT_DIR, SPLASH_DIST_DIR)}`);
}

function parseBuildArguments(argumentList) {
	const seen = new Set();
	for (const argument of argumentList) {
		if (argument === '--') {
			continue;
		}
		if (!SUPPORTED_BUILD_ARGUMENTS.includes(argument)) {
			throw new UnsupportedDesktopBuildArgumentError(argument);
		}
		if (seen.has(argument)) {
			throw new DuplicateDesktopBuildArgumentError(argument);
		}
		seen.add(argument);
	}
	const options = Object.freeze({
		sharedAssetsOnly: seen.has('--shared-assets'),
		useSharedRenderer: seen.has('--use-shared-renderer'),
	});
	if (options.sharedAssetsOnly && options.useSharedRenderer) {
		throw new SharedRendererConsumerConflictError();
	}
	return options;
}

function cleanDistDirectory({useSharedRenderer}) {
	if (!fs.existsSync(DIST_DIR)) {
		return;
	}
	for (const entry of fs.readdirSync(DIST_DIR, {withFileTypes: true})) {
		if (useSharedRenderer && entry.name === RENDERER_DIST_ENTRY_NAME) {
			continue;
		}
		if (entry.name === BUILD_IN_PROGRESS_FILE_NAME) {
			continue;
		}
		fs.rmSync(path.join(DIST_DIR, entry.name), {force: true, recursive: true});
	}
}

function findMissingEntries(entries, rootDir) {
	return entries.filter((entry) => !fs.existsSync(path.join(rootDir, entry)));
}

function buildRendererBundle() {
	console.log('Building renderer bundle...');
	execFileSync('pnpm', ['--filter', 'fluxer_app', 'build:desktop'], {
		cwd: MONOREPO_ROOT,
		stdio: 'inherit',
		env: {...process.env, NODE_ENV: 'production', BUILD_CHANNEL: buildChannel, FLUXER_CI_BIN: compiledFluxerCiBin()},
		shell: process.platform === 'win32',
	});
}

function copyRendererIntoDist() {
	const startedAt = Date.now();
	const missing = findMissingEntries(REQUIRED_RENDERER_ENTRIES, APP_DIST_DIR);
	if (missing.length > 0) {
		throw new RendererOutputIncompleteError(APP_DIST_DIR, missing);
	}
	fs.rmSync(RENDERER_DIST_DIR, {force: true, recursive: true});
	fs.cpSync(APP_DIST_DIR, RENDERER_DIST_DIR, {recursive: true});
	const present = FORBIDDEN_RENDERER_ENTRIES.filter((entry) => fs.existsSync(path.join(RENDERER_DIST_DIR, entry)));
	if (present.length > 0) {
		throw new RendererServiceWorkerPresentError(present);
	}
	console.log(
		`  Renderer assets copied to ${path.relative(ROOT_DIR, RENDERER_DIST_DIR)} in ${Date.now() - startedAt}ms`,
	);
}

function preloadBuildOptions(entryFileName, outputFileName) {
	return {
		entryPoints: [path.join(SRC_DIR, 'preload', entryFileName)],
		bundle: true,
		platform: 'node',
		target: 'node20',
		format: 'cjs',
		outfile: path.join(DIST_DIR, 'preload', outputFileName),
		minify: isProduction,
		sourcemap: true,
		external: electronExternals,
		tsconfig: DESKTOP_TSCONFIG,
		define: {
			'process.env.NODE_ENV': JSON.stringify(isProduction ? 'production' : 'development'),
			...buildInfoDefines(),
		},
	};
}

export function accountEngineBuildOptions({outfile, minify = isProduction, sourcemap = true} = {}) {
	return {
		entryPoints: [ACCOUNT_ENGINE_SOURCE],
		bundle: true,
		platform: 'node',
		target: 'node22',
		format: 'cjs',
		outfile: outfile ?? path.join(DIST_DIR, 'engine', ACCOUNT_ENGINE_OUTPUT_FILE_NAME),
		minify,
		sourcemap,
		external: ['@fluxer/gateway-socket'],
		tsconfig: DESKTOP_TSCONFIG,
		alias: {'@fluxer/account-engine-core': ACCOUNT_ENGINE_CORE_SOURCE},
		plugins: [
			{
				name: 'fluxer-app-source',
				setup(build) {
					build.onResolve({filter: /^@app\//}, (args) => ({
						path: path.join(APP_SRC_DIR, `${args.path.slice('@app/'.length)}.ts`),
					}));
				},
			},
		],
		define: {
			'process.env.NODE_ENV': JSON.stringify(isProduction ? 'production' : 'development'),
			[BUILD_CHANNEL_DEFINE]: JSON.stringify(buildChannel),
		},
	};
}

function fluxerVoiceHostBuildOptions({outfile, minify = isProduction, sourcemap = true} = {}) {
	return {
		entryPoints: [FLUXER_VOICE_HOST_SOURCE],
		bundle: true,
		platform: 'node',
		target: 'node22',
		format: 'cjs',
		outfile: outfile ?? path.join(DIST_DIR, 'voice-host', FLUXER_VOICE_HOST_OUTPUT_FILE_NAME),
		minify,
		sourcemap,
		external: ['electron', '@fluxer/fluxer-voice'],
		tsconfig: DESKTOP_TSCONFIG,
		define: {
			'process.env.NODE_ENV': JSON.stringify(isProduction ? 'production' : 'development'),
			[BUILD_CHANNEL_DEFINE]: JSON.stringify(buildChannel),
		},
	};
}

function fluxerLoopbackHostBuildOptions({outfile, minify = isProduction, sourcemap = true} = {}) {
	return {
		entryPoints: [FLUXER_LOOPBACK_HOST_SOURCE],
		bundle: true,
		platform: 'node',
		target: 'node22',
		format: 'cjs',
		outfile: outfile ?? path.join(DIST_DIR, 'loopback-host', FLUXER_LOOPBACK_HOST_OUTPUT_FILE_NAME),
		minify,
		sourcemap,
		external: ['electron', '@fluxer/win-process-loopback'],
		tsconfig: DESKTOP_TSCONFIG,
		define: {
			'process.env.NODE_ENV': JSON.stringify(isProduction ? 'production' : 'development'),
			[BUILD_CHANNEL_DEFINE]: JSON.stringify(buildChannel),
		},
	};
}

async function buildFluxerLoopbackHost() {
	console.log('Building audio capture host...');
	await esbuild.build(fluxerLoopbackHostBuildOptions());
	console.log('Audio capture host build complete.');
}

async function buildFluxerVoiceHost() {
	console.log('Building voice host...');
	await esbuild.build(fluxerVoiceHostBuildOptions());
	console.log('Voice host build complete.');
}

async function buildAccountEngine() {
	console.log('Building account engine...');
	await esbuild.build(accountEngineBuildOptions());
	console.log('Account engine build complete.');
}

async function buildFavoritesCopier() {
	console.log('Building favorites copier...');
	await esbuild.build({
		entryPoints: [FAVORITES_COPIER_SOURCE],
		bundle: true,
		platform: 'node',
		target: 'node22',
		format: 'cjs',
		outfile: path.join(DIST_DIR, 'engine', FAVORITES_COPIER_OUTPUT_FILE_NAME),
		minify: isProduction,
		sourcemap: true,
		tsconfig: DESKTOP_TSCONFIG,
		define: {'process.env.NODE_ENV': JSON.stringify(isProduction ? 'production' : 'development')},
	});
	console.log('Favorites copier build complete.');
}

async function buildPreload() {
	console.log('Building preload scripts...');
	await Promise.all([
		esbuild.build(preloadBuildOptions('index.ts', 'index.cjs')),
		esbuild.build(preloadBuildOptions('LegacyHarvestPreload.ts', 'legacy-harvest.cjs')),
		esbuild.build(preloadBuildOptions('rail.ts', 'rail.cjs')),
		esbuild.build(preloadBuildOptions('strip.ts', 'strip.cjs')),
		esbuild.build(preloadBuildOptions('overlay.ts', 'overlay.cjs')),
	]);
	console.log('Preload script build complete.');
}

function prunePackedRendererModules() {
	console.log('Pruning on-demand module assets from the bundled renderer...');
	const startedAt = Date.now();
	const env = {...process.env};
	if (!env.WORKDIR && !env.GITHUB_WORKSPACE) {
		env.WORKDIR = MONOREPO_ROOT;
	}
	runFluxerCi(['build-desktop', '--step', 'prune_shell_renderer'], {cwd: ROOT_DIR, env});
	const missing = findMissingEntries(BUNDLED_RENDERER_ENTRIES, RENDERER_DIST_DIR);
	if (missing.length > 0) {
		throw new BundledRendererMissingError(RENDERER_DIST_DIR, missing);
	}
	const bundledVersion = readBundledRendererVersion();
	if (!BUNDLED_RENDERER_VERSION_PATTERN.test(bundledVersion) || bundledVersion !== embeddedBuildVersion) {
		throw new BundledRendererVersionError(bundledVersion, embeddedBuildVersion);
	}
	console.log(`  Bundled renderer pruned in ${Date.now() - startedAt}ms`);
}

async function build() {
	const options = parseBuildArguments(process.argv.slice(2));
	console.log(`Desktop build channel: ${buildChannel}`);
	if (options.sharedAssetsOnly) {
		console.log('Building shared renderer assets...');
		buildRendererBundle();
		cleanDistDirectory(options);
		copyRendererIntoDist();
		console.log('Shared renderer assets complete!');
		return;
	}
	console.log(`Building Electron app (${isProduction ? 'production' : 'development'})...`);
	buildNativeAddons();
	if (!options.useSharedRenderer) {
		buildRendererBundle();
	}
	fs.mkdirSync(DIST_DIR, {recursive: true});
	fs.writeFileSync(BUILD_IN_PROGRESS_FILE, '');
	cleanDistDirectory(options);
	fs.mkdirSync(path.join(DIST_DIR, 'main'), {recursive: true});
	fs.mkdirSync(path.join(DIST_DIR, 'preload'), {recursive: true});
	fs.mkdirSync(path.join(DIST_DIR, 'engine'), {recursive: true});
	fs.mkdirSync(path.join(DIST_DIR, 'voice-host'), {recursive: true});
	fs.mkdirSync(path.join(DIST_DIR, 'loopback-host'), {recursive: true});
	if (!options.useSharedRenderer) {
		copyRendererIntoDist();
	}
	fallBackToBundledRendererVersion();
	if (modulesEnabled) {
		prunePackedRendererModules();
	}
	await Promise.all([
		buildMain(),
		buildPreload(),
		buildAccountEngine(),
		buildFavoritesCopier(),
		buildFluxerVoiceHost(),
		buildFluxerLoopbackHost(),
	]);
	assertBuildChannelDefined();
	copySplashAssets();
	writeBuildInfo();
	fs.rmSync(BUILD_IN_PROGRESS_FILE, {force: true});
	console.log('Build complete!');
}

function assertBuildChannelDefined() {
	for (const bundleDir of ['main', 'preload', 'engine', 'voice-host', 'loopback-host']) {
		for (const entry of fs.readdirSync(path.join(DIST_DIR, bundleDir), {recursive: true})) {
			if (!/\.c?js$/u.test(entry)) continue;
			if (fs.readFileSync(path.join(DIST_DIR, bundleDir, entry), 'utf8').includes(BUILD_CHANNEL_DEFINE)) {
				throw new Error(
					`dist/${bundleDir}/${entry} still references ${BUILD_CHANNEL_DEFINE}, so its esbuild options miss the channel define.`,
				);
			}
		}
	}
}

function writeBuildInfo() {
	fs.writeFileSync(
		path.join(DIST_DIR, BUILD_INFO_FILE_NAME),
		`${JSON.stringify(
			{
				buildVersion: embeddedBuildVersion,
				buildChannel,
				offlineBuild,
				modulesEnabled,
			},
			null,
			'\t',
		)}\n`,
	);
}

if (process.argv[1] != null && path.resolve(process.argv[1]) === path.resolve(import.meta.filename)) {
	build().catch((error) => {
		console.error('Build failed:', error);
		process.exit(1);
	});
}
