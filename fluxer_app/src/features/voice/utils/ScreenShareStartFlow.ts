// SPDX-License-Identifier: AGPL-3.0-or-later

import {handleMediaPermissionBlocked} from '@app/features/permissions/system/commands/MacPermissionsModalCommands';
import {ScreenRecordingPermissionDeniedError} from '@app/features/permissions/system/utils/ScreenRecordingPermissionDeniedError';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isInsecureBrowserContext} from '@app/features/platform/utils/SecureContext';
import {
	getElectronAPI,
	isGamescopeDesktopSession,
	supportsDesktopScreenShareAudioCapture,
} from '@app/features/ui/utils/NativeUtils';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {activeFluxerVoiceNativeScreenShare} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {watchFluxerVoiceScreenCaptureNotices} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceScreenCaptureNotice';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import ScreenShareCodecNegotiation from '@app/features/voice/engine/ScreenShareCodecNegotiation';
import {
	type DisplayScreenShareCaptureContext,
	probeConfiguredFluxerVoiceScreenRate,
	resolveConfiguredScreenShareTarget,
} from '@app/features/voice/engine/voice_screen_share_manager/shared';
import ActiveScreenShareSource, {type ScreenShareIngress} from '@app/features/voice/state/ActiveScreenShareSource';
import {clearDesktopSourceIntent, setDesktopSourceIntent} from '@app/features/voice/state/DesktopSourceIntent';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {
	filterRoutableLinuxAudioSources,
	LINUX_AUDIO_TARGET_OBJECTS_PATTERN_KEY,
	toNativeLinuxAudioPatterns,
} from '@app/features/voice/utils/LinuxAudioSourceRules';
import {
	armNativeAudioForLinuxRouting,
	armNativeAudioForNextCapture,
	armNativeSystemAudioForNextCapture,
	disarmNativeAudio,
	disarmPendingNativeAudio,
	getLastNativeAudioArmFailure,
	getNativeAudioAvailabilityCached,
	NativeShareAudioSlot,
	type NativeShareAudioTarget,
	takeDroppedNativeAudioCapture,
} from '@app/features/voice/utils/NativeAudioCaptureBridge';
import {
	isX11PickerShare,
	type NativeDisplaySession,
	resolveNativeScreenSourceId,
	selectNativeRoomDisplayIngress,
} from '@app/features/voice/utils/NativeDisplayIngress';
import type {ScreenShareAudioCaptureDebugInfo} from '@app/features/voice/utils/ScreenShareAudioCaptureDebugInfo';
import {ScreenShareAudioCaptureError} from '@app/features/voice/utils/ScreenShareAudioCaptureError';
import {showScreenShareAudioUnavailableToast} from '@app/features/voice/utils/ScreenShareAudioNotice';
import {findPairedDeviceShareAudioInput} from '@app/features/voice/utils/ScreenShareAudioSummary';
import {
	type DisplayShareEnvironment,
	getDisplayShareEnvironment,
	usesNativeDisplayShareAudioSelection,
} from '@app/features/voice/utils/ScreenShareEnvironment';
import {
	type BuiltScreenShareOptions,
	buildScreenShareOptions,
	type ScreenShareContext,
	type ScreenShareTarget,
} from '@app/features/voice/utils/ScreenShareOptions';
import {
	isScreenSharePortalUnavailableError,
	ScreenSharePortalUnavailableError,
} from '@app/features/voice/utils/ScreenSharePortalUnavailableError';
import {isScreenShareRollbackIncompleteError} from '@app/features/voice/utils/ScreenShareRollbackIncompleteError';
import {executeScreenShareOperation, handleScreenShareError} from '@app/features/voice/utils/ScreenShareUtils';
import {
	type AppShareAudioRoute,
	resolveWindowShareAudioScope,
	type StreamSettingsShareContext,
	selectAppShareAudioRoute,
	selectDeviceShareLinuxSourceMode,
	type WindowShareAudioScope,
} from '@app/features/voice/utils/StreamSettingsUpdatePolicy';
import {getFluxerVoiceMediaCaps} from '@app/features/voice/utils/VideoQualityEntitlement';
import type {NativeAudioStartOptions, VirtmicNode} from '@app/types/electron.d';
import {capLinuxAudioRulePatterns} from '@fluxer/desktop_ipc/src/LinuxAudioRulePatternCap';
import {
	type NativeScreenShare,
	type NativeScreenShareFactory,
	NativeScreenShareStartError,
	NativeScreenStartErrorKind,
} from '@fluxer/voice_client/livekit';
import type {ScreenShareCaptureOptions, VideoCodec} from 'livekit-client';

const logger = new Logger('ScreenShareStartFlow');

type LinuxNativeAudioRule = NonNullable<NativeAudioStartOptions['linuxRule']>;

interface LinuxAudioLinkOptions {
	ignoreInputMedia: boolean;
	ignoreVirtual: boolean;
	ignoreDevices: boolean;
}

function getLinkOptions(): LinuxAudioLinkOptions {
	return {
		ignoreInputMedia: VoiceSettings.getLinuxAudioCaptureIgnoreInputMedia(),
		ignoreVirtual: VoiceSettings.getLinuxAudioCaptureIgnoreVirtual(),
		ignoreDevices: VoiceSettings.getLinuxAudioCaptureIgnoreDevices(),
	};
}

function getSystemOptions() {
	return {
		...getLinkOptions(),
		onlySpeakers: VoiceSettings.getLinuxAudioCaptureOnlySpeakers(),
		onlyDefaultSpeakers: VoiceSettings.getLinuxAudioCaptureOnlyDefaultSpeakers(),
	};
}

function withNativeAudioExcludes(exclude: Array<VirtmicNode>, options: LinuxAudioLinkOptions): Array<VirtmicNode> {
	const next = toNativeLinuxAudioPatterns(exclude);
	if (options.ignoreVirtual) {
		next.push({'node.virtual': 'true'});
	}
	return next;
}

function buildLiveKitLinuxNativeAudioRule(
	sourceMode: 'system' | 'specific',
	userIncludeSources: Array<VirtmicNode>,
	userExcludeSources: Array<VirtmicNode>,
): LinuxNativeAudioRule {
	const linkOptions = getLinkOptions();
	const nativeIncludeSources = toNativeLinuxAudioPatterns(userIncludeSources);
	if (sourceMode === 'specific' && nativeIncludeSources.length > 0) {
		const includesDeviceTarget = nativeIncludeSources.some(
			(source) => LINUX_AUDIO_TARGET_OBJECTS_PATTERN_KEY in source,
		);
		return {
			include: nativeIncludeSources,
			exclude: withNativeAudioExcludes([], linkOptions),
			ignoreInputMedia: linkOptions.ignoreInputMedia,
			ignoreDevices: includesDeviceTarget ? false : linkOptions.ignoreDevices,
		};
	}
	const systemOptions = getSystemOptions();
	return {
		include: [],
		exclude: withNativeAudioExcludes(userExcludeSources, linkOptions),
		ignoreInputMedia: systemOptions.ignoreInputMedia,
		ignoreDevices: systemOptions.ignoreDevices,
		onlySpeakers: systemOptions.onlySpeakers,
		onlyDefaultSpeakers: systemOptions.onlyDefaultSpeakers,
	};
}

function buildLinuxNativeAudioRule(
	sourceMode: 'system' | 'specific',
	userIncludeSources: Array<VirtmicNode>,
	userExcludeSources: Array<VirtmicNode>,
): LinuxNativeAudioRule {
	if (!isFluxerVoiceCaptureActive()) {
		return buildLiveKitLinuxNativeAudioRule(sourceMode, userIncludeSources, userExcludeSources);
	}
	const linkOptions = getLinkOptions();
	const nativeIncludeSources = capLinuxAudioRulePatterns(toNativeLinuxAudioPatterns(userIncludeSources));
	if (sourceMode === 'specific' && nativeIncludeSources.length > 0) {
		const includesDeviceTarget = nativeIncludeSources.some(
			(source) => LINUX_AUDIO_TARGET_OBJECTS_PATTERN_KEY in source,
		);
		return {
			include: nativeIncludeSources,
			exclude: [],
			ignoreInputMedia: linkOptions.ignoreInputMedia,
			ignoreVirtual: linkOptions.ignoreVirtual,
			ignoreDevices: includesDeviceTarget ? false : linkOptions.ignoreDevices,
		};
	}
	const systemOptions = getSystemOptions();
	return {
		include: [],
		exclude: capLinuxAudioRulePatterns(toNativeLinuxAudioPatterns(userExcludeSources)),
		ignoreInputMedia: systemOptions.ignoreInputMedia,
		ignoreVirtual: systemOptions.ignoreVirtual,
		ignoreDevices: systemOptions.ignoreDevices,
		onlySpeakers: systemOptions.onlySpeakers,
		onlyDefaultSpeakers: systemOptions.onlyDefaultSpeakers,
	};
}

export async function reconfigureActiveLinuxScreenShareAudioLink(
	deviceShareSourceMode?: 'system' | 'specific',
): Promise<boolean> {
	const electronApi = getElectronAPI();
	const virtmicApi = electronApi?.virtmic;
	if (electronApi?.platform !== 'linux') {
		return false;
	}
	const isDeviceShare = deviceShareSourceMode !== undefined;
	const sourceMode = deviceShareSourceMode ?? VoiceSettings.getEffectiveScreenShareAudioSourceMode();
	const userIncludeSources = (
		isDeviceShare
			? VoiceSettings.getScreenShareDeviceAudioIncludeSources()
			: VoiceSettings.getEffectiveScreenShareAudioIncludeSources()
	).map((entry) => ({...entry}));
	const userExcludeSources = (
		isDeviceShare
			? VoiceSettings.getScreenShareDeviceAudioExcludeSources()
			: VoiceSettings.getEffectiveScreenShareAudioExcludeSources()
	).map((entry) => ({...entry}));
	if (sourceMode === 'none') {
		disarmNativeAudio();
		await MediaEngine.releaseNativeScreenShareAudio();
		await virtmicApi?.stop();
		return true;
	}
	const nativeRule = buildLinuxNativeAudioRule(sourceMode, userIncludeSources, userExcludeSources);
	if (await MediaEngine.ensureLinuxScreenShareAudioPublication(nativeRule).catch(() => false)) {
		await virtmicApi?.stop();
		return true;
	}
	disarmNativeAudio();
	return false;
}

async function selectConfiguredDeviceShareLinuxSourceMode(): Promise<'system' | 'specific' | null> {
	const platform = getElectronAPI()?.platform;
	const selectedSources = filterRoutableLinuxAudioSources(VoiceSettings.getScreenShareDeviceAudioIncludeSources());
	return selectDeviceShareLinuxSourceMode({
		platform,
		shareContext: 'device',
		nativeAudioAvailability: platform === 'linux' ? await getNativeAudioAvailabilityCached() : null,
		selectedSourceCount: selectedSources.length,
		deviceAudioSource: VoiceSettings.getScreenShareDeviceAudioSource(),
	});
}

function appShareAudioRouteToSourceMode(route: AppShareAudioRoute | null): 'none' | 'system' | 'specific' | null {
	if (route === 'none') return 'none';
	if (route === 'apps') return 'specific';
	if (route === 'system') return 'system';
	return null;
}

function countRoutableAudioSources(): number {
	return filterRoutableLinuxAudioSources(VoiceSettings.getScreenShareAudioIncludeSources()).length;
}

async function resolveAppShareAudioScope(requestedScope: WindowShareAudioScope): Promise<WindowShareAudioScope> {
	return resolveWindowShareAudioScope({
		shareContext: 'app',
		displayShareEnvironment: await getDisplayShareEnvironment(),
		windowAudioScope: requestedScope,
	});
}

function selectAppShareAudioRouteForScope(scope: WindowShareAudioScope): AppShareAudioRoute {
	return selectAppShareAudioRoute({
		audioSourceMode: VoiceSettings.getEffectiveScreenShareAudioSourceMode(),
		selectedSourceCount: countRoutableAudioSources(),
		windowAudioScope: scope,
	});
}

export async function reconfigureActiveLinuxAppShareAudio(
	requestedWindowAudioScope?: WindowShareAudioScope,
): Promise<boolean> {
	const electronApi = getElectronAPI();
	if (electronApi?.platform !== 'linux') return false;
	if (ActiveScreenShareSource.isOwnWindow()) {
		logger.warn('Refusing to route audio into a Fluxer-owned window share');
		await stopActiveLinuxScreenShareAudioLink();
		return false;
	}
	const scope = await resolveAppShareAudioScope(
		requestedWindowAudioScope ?? ActiveScreenShareSource.getWindowAudioScope(),
	);
	if (selectAppShareAudioRouteForScope(scope) !== 'window') {
		return reconfigureActiveLinuxScreenShareAudioLink();
	}
	const sourceId = ActiveScreenShareSource.getSourceId();
	if (sourceId == null) {
		logger.warn('Cannot route the shared window own audio without a published window source');
		disarmNativeAudio();
		return false;
	}
	if (await MediaEngine.ensureWindowScreenShareAudioPublication(sourceId).catch(() => false)) {
		return true;
	}
	logger.warn('Failed to narrow the live share back to the shared window own audio; dropping its audio instead', {
		sourceId,
	});
	disarmNativeAudio();
	return false;
}

export async function applyLiveScreenShareAudioSourceChange(
	shareContext: StreamSettingsShareContext,
	requestedWindowAudioScope?: WindowShareAudioScope,
): Promise<boolean> {
	if (shareContext === 'device') return reconfigureActiveDeviceShareAudio();
	if (shareContext !== 'app') return reconfigureActiveLinuxScreenShareAudioLink();
	const applied = await reconfigureActiveLinuxAppShareAudio(requestedWindowAudioScope).catch((error) => {
		logger.warn('Failed to apply the window share audio scope', {error, requestedWindowAudioScope});
		return false;
	});
	if (applied && requestedWindowAudioScope != null) {
		ActiveScreenShareSource.setWindowAudioScope(requestedWindowAudioScope);
	}
	return applied;
}

export async function stopActiveLinuxScreenShareAudioLink(): Promise<boolean> {
	const electronApi = getElectronAPI();
	const virtmicApi = electronApi?.virtmic;
	if (electronApi?.platform !== 'linux') {
		return false;
	}
	disarmNativeAudio();
	await MediaEngine.releaseNativeScreenShareAudio();
	await virtmicApi?.stop();
	return true;
}

function didScreenShareStart(): boolean {
	return Boolean(MediaEngine.room?.localParticipant?.isScreenShareEnabled || LocalVoiceState.getSelfStream());
}

function shouldIncludeAudioForShare(
	shareContext: ScreenShareContext,
	displayShareEnvironment: DisplayShareEnvironment,
	sourceId?: string | null,
	preferredDisplaySurface?: 'window' | 'monitor',
): boolean {
	if (shareContext === 'device') {
		return VoiceSettings.getShareDeviceAudio();
	}
	if (displayShareEnvironment === 'web') {
		return supportsDesktopScreenShareAudioCapture();
	}
	if (sourceId?.startsWith('window:')) {
		return supportsDesktopScreenShareAudioCapture() && VoiceSettings.getShareAppAudio();
	}
	if (sourceId?.startsWith('screen:')) {
		return supportsDesktopScreenShareAudioCapture() && VoiceSettings.getShareDesktopAudio();
	}
	if (preferredDisplaySurface === 'window') {
		return supportsDesktopScreenShareAudioCapture() && VoiceSettings.getShareAppAudio();
	}
	if (shareContext === 'display' && usesNativeDisplayShareAudioSelection(displayShareEnvironment)) {
		return supportsDesktopScreenShareAudioCapture() && VoiceSettings.getShareDesktopAudio();
	}
	return supportsDesktopScreenShareAudioCapture() && VoiceSettings.getShareDesktopAudio();
}

function removeAudioFromCaptureOptions(captureOptions: ScreenShareCaptureOptions): void {
	captureOptions.audio = false;
	captureOptions.systemAudio = 'exclude';
	captureOptions.windowAudio = 'exclude';
}

function buildAudioCaptureFailureDebug(
	overrides: {
		platform?: string | null;
		sourceId?: string | null;
		sourceMode?: string | null;
		reason?: string | null;
		detail?: string | null;
	} = {},
): ScreenShareAudioCaptureDebugInfo {
	return {
		platform: overrides.platform ?? getElectronAPI()?.platform ?? null,
		...getLastNativeAudioArmFailure(),
		...overrides,
	};
}

function reportShareAudioUnavailable(
	failure: Parameters<typeof buildAudioCaptureFailureDebug>[0],
): ScreenShareAudioCaptureDebugInfo {
	const debugInfo = buildAudioCaptureFailureDebug(failure);
	logger.warn('Screen share audio capture unavailable; proceeding with video only', debugInfo);
	return debugInfo;
}

function failRequestedAudioCapture(debugInfo: ScreenShareAudioCaptureDebugInfo): never {
	logger.warn('Screen share audio capture was requested but could not start', debugInfo);
	throw new ScreenShareAudioCaptureError(debugInfo);
}

function degradeAudioToVideoOnly(
	captureOptions: ScreenShareCaptureOptions,
	failure: Parameters<typeof buildAudioCaptureFailureDebug>[0],
	logAbort?: (debugInfo: ScreenShareAudioCaptureDebugInfo) => void,
): ScreenShareAudioCaptureDebugInfo {
	if (!isFluxerVoiceCaptureActive()) {
		const debugInfo = buildAudioCaptureFailureDebug(failure);
		logAbort?.(debugInfo);
		failRequestedAudioCapture(debugInfo);
	}
	removeAudioFromCaptureOptions(captureOptions);
	return reportShareAudioUnavailable(failure);
}

function liveKitDisplayCaptureContext(
	sourceId: string | null,
	displayShareEnvironment: DisplayShareEnvironment,
	requireAudio: boolean,
): DisplayScreenShareCaptureContext | undefined {
	if (isFluxerVoiceCaptureActive()) return undefined;
	return {sourceId, displayShareEnvironment, requireAudio};
}

function cleanupNativeAudioAfterCaptureDidNotStart(mode: 'start' | 'switch'): void {
	if (mode === 'switch') {
		disarmPendingNativeAudio();
		return;
	}
	disarmNativeAudio();
}

export interface ScreenShareOptionsBuildInput {
	target: ScreenShareTarget;
	sourceDimensions: {width: number; height: number} | null;
	includeAudio: boolean;
	videoCodec: VideoCodec;
	preferredDisplaySurface?: 'window' | 'monitor';
	useBrowserAudioPicker?: boolean;
}

export function buildConfiguredScreenShareOptions(input: ScreenShareOptionsBuildInput): BuiltScreenShareOptions {
	const {captureOptions, publishOptions} = buildScreenShareOptions({
		resolution: input.target.resolution,
		frameRate: input.target.frameRate,
		maxBitrate: input.target.maxBitrate,
		context: input.target.context,
		includeAudio: input.includeAudio,
		contentHint: input.target.contentHint,
		sourceDimensions: input.sourceDimensions ?? undefined,
		preferredDisplaySurface: input.preferredDisplaySurface,
		useBrowserAudioPicker: input.useBrowserAudioPicker,
		cursor: isFluxerVoiceCaptureActive() ? VoiceSettings.screenShareCursor : 'auto',
		excludeSystemAudio: isFluxerVoiceCaptureActive(),
	});
	publishOptions.videoCodec = input.videoCodec;
	return {captureOptions, publishOptions};
}

interface ConfiguredScreenShareRequest {
	shareContext: ScreenShareContext;
	displayShareEnvironment: DisplayShareEnvironment;
	sourceDimensions?: {width: number; height: number} | null;
	sourceId?: string | null;
	preferredDisplaySurface?: 'window' | 'monitor';
	videoCodec?: VideoCodec;
	includeAudio?: boolean;
}

function resolveConfiguredScreenShareAudio(request: ConfiguredScreenShareRequest): boolean {
	const includeAudio =
		request.includeAudio ??
		shouldIncludeAudioForShare(
			request.shareContext,
			request.displayShareEnvironment,
			request.sourceId,
			request.preferredDisplaySurface,
		);
	if (!includeAudio && request.shareContext !== 'device' && supportsDesktopScreenShareAudioCapture()) {
		logger.debug('Screen share audio not requested for this surface', {
			sourceId: request.sourceId,
			preferredDisplaySurface: request.preferredDisplaySurface,
			shareAppAudio: VoiceSettings.getShareAppAudio(),
			shareDesktopAudio: VoiceSettings.getShareDesktopAudio(),
		});
	}
	return includeAudio;
}

async function getConfiguredScreenShareOptions(
	request: ConfiguredScreenShareRequest,
): Promise<BuiltScreenShareOptions & {includeAudio: boolean; target: ScreenShareTarget}> {
	const includeAudio = resolveConfiguredScreenShareAudio(request);
	const sourceDimensions = request.sourceDimensions ?? null;
	await probeConfiguredFluxerVoiceScreenRate(request.shareContext, sourceDimensions);
	const target = resolveConfiguredScreenShareTarget(request.shareContext, sourceDimensions);
	ActiveScreenShareSource.setTarget(target);
	await ScreenShareCodecNegotiation.refreshSelection();
	const {captureOptions, publishOptions} = buildConfiguredScreenShareOptions({
		target,
		sourceDimensions,
		includeAudio,
		videoCodec:
			request.videoCodec ??
			ScreenShareCodecNegotiation.selectScreenShareCodec(VoiceSettings.getPreferredScreenShareCodec()),
		preferredDisplaySurface: request.preferredDisplaySurface,
		useBrowserAudioPicker: request.displayShareEnvironment === 'web',
	});
	return {captureOptions, publishOptions, includeAudio, target};
}

export interface ConfiguredDisplayScreenShareOptions {
	sourceDimensions?: {
		width: number;
		height: number;
	};
	preferredDisplaySurface?: 'window' | 'monitor';
	isOwnWindow?: boolean;
	includeAudio?: boolean;
	sourceName?: string | null;
}

function nativeScreenStartFailure(share: NativeScreenShare, platform: string): Error | null {
	const error = share.startError;
	if (error === null) return null;
	switch (error.kind) {
		case 'cancelled':
		case 'stopped':
		case 'superseded':
			return null;
		case 'portalUnavailable':
			return new ScreenSharePortalUnavailableError('noBackend', error.message);
		case 'permissionDenied':
			if (platform === 'darwin') return new ScreenRecordingPermissionDeniedError();
			if (platform === 'linux') return new ScreenSharePortalUnavailableError('error', error.message);
			return error;
		default:
			return error;
	}
}

function nativeShareAudioTarget(
	platform: string,
	sourceId: string | null | undefined,
	options: ConfiguredDisplayScreenShareOptions | undefined,
): NativeShareAudioTarget | null {
	if (options?.isOwnWindow === true && sourceId?.startsWith('window:')) {
		logger.warn('Fluxer-owned window audio is excluded from screen share capture; continuing video-only', {
			sourceId,
			platform,
		});
		return null;
	}
	if (platform === 'linux') {
		const sourceMode = VoiceSettings.getEffectiveScreenShareAudioSourceMode();
		if (sourceMode === 'none') return null;
		return {
			kind: 'linux',
			linuxRule: buildLinuxNativeAudioRule(
				sourceMode,
				VoiceSettings.getEffectiveScreenShareAudioIncludeSources().map((entry) => ({...entry})),
				VoiceSettings.getEffectiveScreenShareAudioExcludeSources().map((entry) => ({...entry})),
			),
		};
	}
	if (sourceId?.startsWith('window:')) return {kind: 'window', sourceId, windowsAudio: windowsDesktopAudioSelection()};
	return {kind: 'system', windowsAudio: windowsDesktopAudioSelection()};
}

function windowsDesktopAudioSelection(): {all: boolean; devices: Array<string>} {
	return {all: VoiceSettings.getWindowsDesktopAudioAll(), devices: VoiceSettings.getWindowsDesktopAudioDevices()};
}

async function startRequestedNativeShareAudio(
	target: NativeShareAudioTarget,
	platform: string,
	sourceId: string | null | undefined,
): Promise<{audio: NativeShareAudioSlot | null; degraded: ScreenShareAudioCaptureDebugInfo | null}> {
	const audio = new NativeShareAudioSlot();
	if (await audio.retarget(target)) return {audio, degraded: null};
	audio.stop();
	return {
		audio: null,
		degraded: reportShareAudioUnavailable({
			sourceId,
			platform,
			sourceMode: target.kind === 'window' ? 'specific' : 'system',
			reason: getLastNativeAudioArmFailure()?.reason ?? 'native-share-audio-unavailable',
		}),
	};
}

function createNativeShare(
	nativeScreenShare: NativeScreenShareFactory,
	sourceId: string,
	target: ScreenShareTarget,
	videoCodec: VideoCodec | null,
	audio: NativeShareAudioSlot | null,
): NativeScreenShare {
	let share: NativeScreenShare;
	try {
		share = nativeScreenShare.create(
			{
				sourceId,
				fps: target.frameRate,
				maxBitrate: target.maxBitrate,
				maxWidth: target.width,
				maxHeight: target.height,
				codecs: nativeScreenShare.orderCodecs(videoCodec),
				cursor: VoiceSettings.screenShareCursor,
			},
			getFluxerVoiceMediaCaps(),
		);
	} catch (error) {
		audio?.stop();
		throw error;
	}
	if (audio === null) return share;
	try {
		share.attachAudio(audio);
	} catch (error) {
		share.track.stop();
		throw error;
	}
	return share;
}

async function runNativeDisplayScreenShare(
	nativeScreenShare: NativeScreenShareFactory,
	session: NativeDisplaySession,
	sourceId: string | null | undefined,
	options: ConfiguredDisplayScreenShareOptions | undefined,
	mode: 'start' | 'switch',
): Promise<boolean> {
	const {platform} = session;
	const nativeSourceId = resolveNativeScreenSourceId(
		nativeScreenShare.portalSourceId,
		session,
		sourceId,
		options?.preferredDisplaySurface,
	);
	if (nativeSourceId === null) {
		logger.warn('No desktop source selected for the native display share');
		return false;
	}
	if (mode === 'switch' && !didScreenShareStart()) {
		logger.warn('No active native screen share to switch');
		return false;
	}
	const {publishOptions, target, includeAudio} = await getConfiguredScreenShareOptions({
		shareContext: 'display',
		displayShareEnvironment: await getDisplayShareEnvironment(),
		sourceDimensions: options?.sourceDimensions,
		sourceId,
		preferredDisplaySurface: options?.preferredDisplaySurface,
		includeAudio: options?.includeAudio,
	});
	const audioTarget = includeAudio ? nativeShareAudioTarget(platform, sourceId, options) : null;
	const previousAudio = mode === 'switch' ? MediaEngine.getActiveNativeScreenShareAudio() : null;
	let audio: NativeShareAudioSlot | null = null;
	let audioDegraded: ScreenShareAudioCaptureDebugInfo | null = null;
	if (audioTarget !== null && mode === 'start') {
		({audio, degraded: audioDegraded} = await startRequestedNativeShareAudio(audioTarget, platform, sourceId));
	} else if (audioTarget !== null) {
		audio = new NativeShareAudioSlot();
	}
	const share = createNativeShare(nativeScreenShare, nativeSourceId, target, publishOptions.videoCodec ?? null, audio);
	const windowShare = sourceId?.startsWith('window:') === true || options?.preferredDisplaySurface === 'window';
	const contentSource = windowShare ? 'app' : 'display';
	let captured = false;
	let failure: unknown = null;
	try {
		if (mode === 'switch') {
			captured = await MediaEngine.replaceActiveNativeScreenShare(share, contentSource, publishOptions);
		} else {
			await MediaEngine.startNativeScreenShare(share, contentSource, publishOptions);
			captured = didScreenShareStart();
		}
	} catch (error) {
		failure = error;
	} finally {
		if (!captured) share.track.stop();
	}
	if (!captured) {
		const startFailure = nativeScreenStartFailure(share, platform);
		if (startFailure !== null) throw startFailure;
		if (failure !== null && failure !== share.startError) throw failure;
		return false;
	}
	watchFluxerVoiceScreenCaptureNotices(share);
	if (mode === 'switch') {
		previousAudio?.stop();
		await previousAudio?.whenReleased();
	}
	if (mode === 'switch' && audio !== null && audioTarget !== null && !(await audio.retarget(audioTarget))) {
		audioDegraded = reportShareAudioUnavailable({
			sourceId,
			reason: getLastNativeAudioArmFailure()?.reason ?? 'native-share-audio-unavailable',
		});
		share.audioTrack?.stop();
	}
	if (audioDegraded !== null) showScreenShareAudioUnavailableToast(audioDegraded.reason);
	if (platform === 'linux' || sourceId == null) {
		ActiveScreenShareSource.setPublishedSource('wayland', null, {portalSurface: options?.preferredDisplaySurface});
		ActiveScreenShareSource.setSourceDimensions(null);
	} else {
		ActiveScreenShareSource.setPublishedSource(contentSource, sourceId, {
			isOwnWindow: options?.isOwnWindow === true && windowShare,
			sourceName: options?.sourceName,
		});
		ActiveScreenShareSource.setSourceDimensions(options?.sourceDimensions ?? null);
	}
	ActiveScreenShareSource.setWindowAudioScope('window');
	return true;
}

type RendererTakeover = 'x11-portal-missing' | 'windows-capture-failed';

function rendererIngressTakesOver(
	error: unknown,
	platform: string,
	displayShareEnvironment: DisplayShareEnvironment,
	sourceId: string | null | undefined,
	mode: 'start' | 'switch',
): RendererTakeover | null {
	if (mode !== 'start') return null;
	if (
		isX11PickerShare(platform, displayShareEnvironment, sourceId) &&
		isScreenSharePortalUnavailableError(error) &&
		error.reason === 'noBackend'
	) {
		return 'x11-portal-missing';
	}
	if (
		platform === 'win32' &&
		sourceId != null &&
		error instanceof NativeScreenShareStartError &&
		error.kind === NativeScreenStartErrorKind.FAILED
	) {
		return 'windows-capture-failed';
	}
	return null;
}

async function runConfiguredDisplayScreenShare(
	sourceId?: string | null,
	options?: ConfiguredDisplayScreenShareOptions,
	mode: 'start' | 'switch' = 'start',
): Promise<boolean> {
	const electronApi = getElectronAPI();
	const nativeScreenShare = activeFluxerVoiceNativeScreenShare();
	const displayShareEnvironment = await getDisplayShareEnvironment();
	const session: NativeDisplaySession | null =
		electronApi && nativeScreenShare !== null
			? {
					platform: electronApi.platform,
					displayShareEnvironment,
					gamescopeSession: await isGamescopeDesktopSession(),
					screenCastPortalMissing: ActiveScreenShareSource.isScreenCastPortalMissing(),
					activeIngress: ActiveScreenShareSource.getIngress(),
				}
			: null;
	if (
		electronApi &&
		nativeScreenShare !== null &&
		session !== null &&
		selectNativeRoomDisplayIngress(session, sourceId, mode) === 'native'
	) {
		ActiveScreenShareSource.setIngress('native');
		try {
			return await runNativeDisplayScreenShare(nativeScreenShare, session, sourceId, options, mode);
		} catch (error) {
			const takeover = rendererIngressTakesOver(error, electronApi.platform, displayShareEnvironment, sourceId, mode);
			if (takeover === null) {
				throw error;
			}
			const reason = error instanceof Error ? error.message : String(error);
			if (takeover === 'x11-portal-missing') {
				ActiveScreenShareSource.markScreenCastPortalMissing();
				logger.warn('The ScreenCast portal has no backend on this X11 session, sharing through the Chromium capturer', {
					sourceId,
					reason,
				});
			} else {
				logger.warn('Windows Graphics Capture failed to start, sharing through the Chromium capturer', {
					sourceId,
					reason,
				});
			}
		}
	}
	ActiveScreenShareSource.setIngress('renderer');
	const useWaylandPortal = displayShareEnvironment === 'desktop-wayland';
	const restartWaylandPortalForSwitch = useWaylandPortal && mode === 'switch';
	if (electronApi) {
		if (!useWaylandPortal && !sourceId) {
			logger.warn('No desktop source selected for display share');
			return false;
		}
		if (restartWaylandPortalForSwitch) {
			if (!didScreenShareStart()) {
				logger.warn('No active screen share to restart for Wayland portal source switch');
				return false;
			}
			await MediaEngine.setScreenShareEnabled(false, {
				sendUpdate: false,
				playSound: false,
				preserveStreamAudioPreferences: true,
				keepShareTracking: true,
			});
		}
	}
	const {
		captureOptions,
		publishOptions,
		includeAudio: requestedAudio,
	} = await getConfiguredScreenShareOptions({
		shareContext: 'display',
		displayShareEnvironment,
		sourceDimensions: options?.sourceDimensions,
		sourceId,
		preferredDisplaySurface: options?.preferredDisplaySurface,
		includeAudio: options?.includeAudio,
	});
	if (electronApi) {
		let nativeAudioArmed = false;
		let audioDegraded: ScreenShareAudioCaptureDebugInfo | null = null;
		const isOwnWindowShare = options?.isOwnWindow === true && sourceId?.startsWith('window:');
		if (isOwnWindowShare && requestedAudio) {
			logger.warn('Fluxer-owned window audio is excluded from screen share capture; continuing video-only', {
				sourceId,
				platform: electronApi.platform,
			});
			removeAudioFromCaptureOptions(captureOptions);
		}
		const requestedAppAudioOnLinux =
			requestedAudio && !isOwnWindowShare && electronApi.platform === 'linux' && sourceId?.startsWith('window:');
		const requestedDesktopAudio =
			requestedAudio && (sourceId?.startsWith('screen:') || (useWaylandPortal && VoiceSettings.getShareDesktopAudio()));
		const requestedNativeDesktopAudio =
			requestedDesktopAudio &&
			(electronApi.platform === 'darwin' || electronApi.platform === 'win32') &&
			sourceId?.startsWith('screen:');
		const requestedNativePickerAudioOnLinux = requestedAudio && electronApi.platform === 'linux' && useWaylandPortal;
		const appShareAudioScope = requestedAppAudioOnLinux
			? await resolveAppShareAudioScope(ActiveScreenShareSource.getPendingWindowAudioScope())
			: null;
		const appShareAudioRoute = appShareAudioScope == null ? null : selectAppShareAudioRouteForScope(appShareAudioScope);
		let linuxAudioSourceMode: ReturnType<typeof appShareAudioRouteToSourceMode> = null;
		if (requestedAppAudioOnLinux) {
			linuxAudioSourceMode = appShareAudioRouteToSourceMode(appShareAudioRoute);
		} else if (electronApi.platform === 'linux' && (requestedDesktopAudio || requestedNativePickerAudioOnLinux)) {
			linuxAudioSourceMode = VoiceSettings.getEffectiveScreenShareAudioSourceMode();
		}
		if (requestedAppAudioOnLinux && appShareAudioRoute === 'window') {
			try {
				nativeAudioArmed = await armNativeAudioForNextCapture(sourceId ?? '');
			} catch (error) {
				logger.warn('Failed to arm Linux native per-window audio capture', {
					sourceId,
					error,
				});
			}
			if (!nativeAudioArmed) {
				audioDegraded = degradeAudioToVideoOnly(captureOptions, {
					sourceId,
					reason: getLastNativeAudioArmFailure()?.reason ?? 'linux-window-audio-route-unavailable',
				});
			}
		} else if (requestedNativeDesktopAudio) {
			try {
				nativeAudioArmed = await armNativeSystemAudioForNextCapture(
					electronApi.platform === 'win32'
						? {
								all: VoiceSettings.getWindowsDesktopAudioAll(),
								devices: VoiceSettings.getWindowsDesktopAudioDevices(),
							}
						: undefined,
				);
			} catch (error) {
				logger.warn('Failed to arm native desktop audio capture', {
					sourceId,
					platform: electronApi.platform,
					error,
				});
			}
			if (!nativeAudioArmed) {
				audioDegraded = degradeAudioToVideoOnly(
					captureOptions,
					{
						sourceId,
						sourceMode: 'system',
						platform: electronApi.platform,
						reason: getLastNativeAudioArmFailure()?.reason ?? 'system-audio-route-unavailable',
					},
					(debugInfo) =>
						logger.warn('Desktop audio unavailable; aborting screen share because audio was requested', debugInfo),
				);
			}
		} else if (linuxAudioSourceMode === 'none') {
			removeAudioFromCaptureOptions(captureOptions);
		} else if (linuxAudioSourceMode !== null && electronApi.platform === 'linux') {
			const sourceMode = linuxAudioSourceMode;
			const userIncludeSources = VoiceSettings.getEffectiveScreenShareAudioIncludeSources().map((entry) => ({
				...entry,
			}));
			const userExcludeSources = VoiceSettings.getEffectiveScreenShareAudioExcludeSources().map((entry) => ({
				...entry,
			}));
			if (requestedNativePickerAudioOnLinux && options?.preferredDisplaySurface === 'window') {
				logger.debug(
					'Wayland window share cannot identify the shared window; capturing the desktop mix without Fluxer instead',
					{sourceMode},
				);
			}
			try {
				nativeAudioArmed = await armNativeAudioForLinuxRouting(
					buildLinuxNativeAudioRule(sourceMode, userIncludeSources, userExcludeSources),
				);
			} catch (error) {
				logger.warn('Failed to arm Linux native audio-capture link', {
					sourceMode,
					error,
				});
			}
			if (!nativeAudioArmed) {
				audioDegraded = degradeAudioToVideoOnly(captureOptions, {
					sourceId,
					sourceMode,
					reason: getLastNativeAudioArmFailure()?.reason ?? 'linux-system-audio-route-unavailable',
				});
			}
		}
		if (
			requestedAudio &&
			!isOwnWindowShare &&
			sourceId?.startsWith('window:') &&
			(electronApi.platform === 'darwin' || electronApi.platform === 'win32')
		) {
			try {
				nativeAudioArmed = await armNativeAudioForNextCapture(sourceId);
			} catch (error) {
				logger.warn('Failed to arm native per-window audio capture', {
					sourceId,
					error,
				});
			}
			if (!nativeAudioArmed) {
				audioDegraded = degradeAudioToVideoOnly(
					captureOptions,
					{
						sourceId,
						reason: getLastNativeAudioArmFailure()?.reason ?? 'native-window-audio-route-unavailable',
					},
					(debugInfo) =>
						logger.warn('Per-window audio unavailable; aborting screen share because audio was requested', {
							sourceId,
							platform: electronApi.platform,
							reason: debugInfo.reason,
						}),
				);
			}
		}
		if (
			requestedAudio &&
			sourceId?.startsWith('window:') &&
			!isOwnWindowShare &&
			!nativeAudioArmed &&
			electronApi.platform !== 'darwin' &&
			electronApi.platform !== 'win32' &&
			electronApi.platform !== 'linux'
		) {
			audioDegraded = degradeAudioToVideoOnly(captureOptions, {
				sourceId,
				platform: electronApi.platform,
				reason: getLastNativeAudioArmFailure()?.reason ?? 'window-audio-route-unavailable',
			});
		}
		if (requestedAudio && (nativeAudioArmed || electronApi.platform === 'linux')) {
			removeAudioFromCaptureOptions(captureOptions);
		}
		try {
			if (useWaylandPortal && options?.preferredDisplaySurface) {
				await electronApi.setDisplayMediaPortalPreference?.(options.preferredDisplaySurface);
			}
			if (!useWaylandPortal && sourceId) {
				setDesktopSourceIntent({sourceId, includeAudio: false});
			}
			let operationSucceeded = false;
			if (mode === 'switch' && !restartWaylandPortalForSwitch) {
				operationSucceeded = await MediaEngine.replaceActiveDisplayScreenShare(
					captureOptions,
					publishOptions,
					liveKitDisplayCaptureContext(sourceId ?? null, displayShareEnvironment, requestedAudio && nativeAudioArmed),
				);
			} else {
				await MediaEngine.setScreenShareEnabled(
					true,
					restartWaylandPortalForSwitch ? {...captureOptions, playSound: false} : captureOptions,
					publishOptions,
				);
				operationSucceeded = didScreenShareStart();
			}
			const captured = mode === 'switch' ? operationSucceeded : didScreenShareStart();
			const droppedNativeAudio = nativeAudioArmed ? takeDroppedNativeAudioCapture() : null;
			if (nativeAudioArmed && !captured) {
				cleanupNativeAudioAfterCaptureDidNotStart(mode);
			}
			if (captured && droppedNativeAudio !== null) {
				audioDegraded = reportShareAudioUnavailable({sourceId, ...droppedNativeAudio});
			}
			if (captured && !useWaylandPortal && sourceId) {
				ActiveScreenShareSource.setPublishedSource(sourceId.startsWith('window:') ? 'app' : 'display', sourceId, {
					isOwnWindow: isOwnWindowShare,
					sourceName: options?.sourceName,
				});
				ActiveScreenShareSource.setSourceDimensions(options?.sourceDimensions ?? null);
				ActiveScreenShareSource.setWindowAudioScope(appShareAudioScope ?? 'window');
			}
			if (captured && useWaylandPortal) {
				ActiveScreenShareSource.setPublishedSource('wayland', null, {
					portalSurface: options?.preferredDisplaySurface,
				});
				ActiveScreenShareSource.setSourceDimensions(null);
			}
			if (!captured && useWaylandPortal && mode !== 'switch') {
				logger.warn('Wayland screen share portal did not yield a capturable source', {sourceId});
				throw new ScreenSharePortalUnavailableError('empty');
			}
			if (
				captured &&
				requestedAudio &&
				audioDegraded === null &&
				electronApi.platform === 'linux' &&
				linuxAudioSourceMode !== null &&
				linuxAudioSourceMode !== 'none'
			) {
				const audioRelinked = await reconfigureActiveLinuxScreenShareAudioLink().catch((error) => {
					logger.warn('Failed to link Linux screen-share audio after capture start', {mode, error});
					return false;
				});
				if (!audioRelinked) {
					const failure = {
						sourceMode: linuxAudioSourceMode,
						platform: electronApi.platform,
						reason: getLastNativeAudioArmFailure()?.reason ?? 'linux-system-audio-route-unavailable',
					};
					if (isFluxerVoiceCaptureActive()) {
						audioDegraded = reportShareAudioUnavailable(failure);
						logger.warn('Linux screen-share capture succeeded, but audio link did not complete', {mode});
					} else {
						logger.warn('Linux screen-share capture succeeded, but audio link did not complete', {
							...buildAudioCaptureFailureDebug(failure),
							mode,
						});
						audioDegraded = reportShareAudioUnavailable(failure);
						removeAudioFromCaptureOptions(captureOptions);
					}
				}
			}
			if (captured && audioDegraded !== null && isFluxerVoiceCaptureActive()) {
				showScreenShareAudioUnavailableToast(audioDegraded.reason);
			}
			return captured;
		} catch (error) {
			if (isScreenSharePortalUnavailableError(error)) {
				throw error;
			}
			const capturedAfterError = didScreenShareStart();
			if (nativeAudioArmed) takeDroppedNativeAudioCapture();
			if (nativeAudioArmed && !capturedAfterError) {
				cleanupNativeAudioAfterCaptureDidNotStart(mode);
			}
			if (useWaylandPortal && !capturedAfterError && mode !== 'switch') {
				logger.warn('Wayland screen share portal capture failed to start', {
					sourceId,
					error,
				});
				throw new ScreenSharePortalUnavailableError('error', error instanceof Error ? error.message : undefined);
			}
			throw error;
		} finally {
			if (!useWaylandPortal) {
				clearDesktopSourceIntent();
			}
		}
	}
	let operationSucceeded = false;
	if (mode === 'switch') {
		operationSucceeded = await MediaEngine.replaceActiveDisplayScreenShare(
			captureOptions,
			publishOptions,
			liveKitDisplayCaptureContext(null, displayShareEnvironment, false),
		);
	} else {
		await MediaEngine.setScreenShareEnabled(true, captureOptions, publishOptions);
		operationSucceeded = didScreenShareStart();
	}
	const captured = mode === 'switch' ? operationSucceeded : didScreenShareStart();
	if (captured) {
		ActiveScreenShareSource.setPublishedSource('web', null);
		ActiveScreenShareSource.setSourceDimensions(null);
	}
	return captured;
}

interface ConfiguredScreenShareMutationRequest {
	execute: () => Promise<boolean>;
	promise: Promise<boolean>;
	resolve: (result: boolean) => void;
	reject: (error: unknown) => void;
}

let configuredScreenShareMutationActive = false;
let pendingConfiguredScreenShareMutation: ConfiguredScreenShareMutationRequest | null = null;

function createConfiguredScreenShareMutationRequest(
	execute: () => Promise<boolean>,
): ConfiguredScreenShareMutationRequest {
	let resolveRequest: ((result: boolean) => void) | undefined;
	let rejectRequest: ((error: unknown) => void) | undefined;
	const promise = new Promise<boolean>((resolve, reject) => {
		resolveRequest = resolve;
		rejectRequest = reject;
	});
	if (!resolveRequest || !rejectRequest) {
		throw new Error('Configured screen share mutation deferred was not initialized');
	}
	return {execute, promise, resolve: resolveRequest, reject: rejectRequest};
}

async function drainConfiguredScreenShareMutations(
	initialRequest: ConfiguredScreenShareMutationRequest,
): Promise<void> {
	let request: ConfiguredScreenShareMutationRequest | null = initialRequest;
	while (request) {
		try {
			request.resolve(await request.execute());
		} catch (error) {
			request.reject(error);
		}
		request = pendingConfiguredScreenShareMutation;
		pendingConfiguredScreenShareMutation = null;
	}
	configuredScreenShareMutationActive = false;
}

function restoreCommittedScreenShareTarget(
	committed: ScreenShareTarget | null,
	committedIngress: ScreenShareIngress | null,
): void {
	if (didScreenShareStart()) {
		ActiveScreenShareSource.setTarget(committed);
		ActiveScreenShareSource.setIngress(committedIngress);
		return;
	}
	ActiveScreenShareSource.clear();
}

async function runConfiguredScreenShareMutation(execute: () => Promise<boolean>): Promise<boolean> {
	const committed = ActiveScreenShareSource.getTarget();
	const committedIngress = ActiveScreenShareSource.getIngress();
	try {
		const operationSucceeded = await execute();
		if (!operationSucceeded) {
			restoreCommittedScreenShareTarget(committed, committedIngress);
		}
		return operationSucceeded;
	} catch (error) {
		restoreCommittedScreenShareTarget(committed, committedIngress);
		throw error;
	}
}

export function scheduleConfiguredScreenShareMutation(execute: () => Promise<boolean>): Promise<boolean> {
	const request = createConfiguredScreenShareMutationRequest(() => runConfiguredScreenShareMutation(execute));
	if (!configuredScreenShareMutationActive) {
		configuredScreenShareMutationActive = true;
		void drainConfiguredScreenShareMutations(request);
		return request.promise;
	}
	pendingConfiguredScreenShareMutation?.resolve(false);
	pendingConfiguredScreenShareMutation = request;
	return request.promise;
}

export async function startConfiguredDisplayScreenShare(
	sourceId?: string | null,
	options?: ConfiguredDisplayScreenShareOptions,
): Promise<boolean> {
	if (isInsecureBrowserContext()) {
		handleMediaPermissionBlocked('screen');
		return false;
	}
	return scheduleConfiguredScreenShareMutation(async () => {
		let didStart = false;
		await executeScreenShareOperation(async () => {
			didStart = await runConfiguredDisplayScreenShare(sourceId, options, 'start');
		});
		return didStart;
	});
}

export async function switchConfiguredDisplayScreenShare(
	sourceId?: string | null,
	options?: ConfiguredDisplayScreenShareOptions,
): Promise<boolean> {
	return scheduleConfiguredScreenShareMutation(async () => {
		let didSwitch = false;
		await executeScreenShareOperation(async () => {
			didSwitch = await runConfiguredDisplayScreenShare(sourceId, options, 'switch');
		});
		return didSwitch;
	});
}

export async function restartActiveScreenShareCapture(): Promise<boolean> {
	if (!didScreenShareStart()) return false;
	const publishedSource = ActiveScreenShareSource.getPublishedSource();
	const sourceId = ActiveScreenShareSource.getSourceId();
	if ((publishedSource !== 'app' && publishedSource !== 'display') || sourceId == null) {
		logger.warn('The live capture cannot take a new geometry, and restarting it would re-open the source picker', {
			publishedSource,
		});
		return false;
	}
	logger.debug('Restarting the live screen share capture because its geometry did not take', {
		publishedSource,
		sourceId,
	});
	try {
		return await runConfiguredDisplayScreenShare(
			sourceId,
			{
				sourceDimensions: ActiveScreenShareSource.getSourceDimensions() ?? undefined,
				preferredDisplaySurface: publishedSource === 'app' ? 'window' : 'monitor',
				isOwnWindow: ActiveScreenShareSource.isOwnWindow(),
				sourceName: ActiveScreenShareSource.getSourceName(),
			},
			'switch',
		);
	} catch (error) {
		if (isScreenShareRollbackIncompleteError(error)) handleScreenShareError(error);
		logger.warn('Failed to restart the live screen share capture for a settings change', error);
		return false;
	}
}

async function linkManualAudioSourcesForDeviceShare(
	mode: 'start' | 'switch',
	sourceMode: 'system' | 'specific',
): Promise<void> {
	const linked = await reconfigureActiveLinuxScreenShareAudioLink(sourceMode).catch((error) => {
		logger.warn('Failed to link the selected desktop audio to the device share', {mode, sourceMode, error});
		return false;
	});
	if (linked) return;
	logger.warn(
		'Device screen share is running without the selected desktop audio',
		buildAudioCaptureFailureDebug({
			sourceMode,
			reason: getLastNativeAudioArmFailure()?.reason ?? 'manual-audio-route-unavailable',
		}),
	);
}

async function resolveDeviceShareAudioDeviceId(videoDeviceId: string): Promise<string | undefined> {
	if (VoiceSettings.getScreenShareDeviceAudioSource() === 'microphone') {
		return VoiceSettings.getEffectiveScreenShareAudioDeviceId();
	}
	if (!videoDeviceId || videoDeviceId === 'default') return undefined;
	try {
		const devices = await navigator.mediaDevices.enumerateDevices();
		const pairedInput = findPairedDeviceShareAudioInput(devices, videoDeviceId);
		if (!pairedInput) {
			logger.debug('The shared capture device has no audio input of its own, sharing it without audio', {
				videoDeviceId,
			});
			return undefined;
		}
		logger.debug('Using the capture device own audio input for the device share', {
			videoDeviceId,
			audioDeviceId: pairedInput.deviceId,
		});
		return pairedInput.deviceId;
	} catch (error) {
		logger.warn('Failed to pair an audio input with the shared video device', {videoDeviceId, error});
		return undefined;
	}
}

export async function reconfigureActiveDeviceShareAudio(): Promise<boolean> {
	if (!VoiceSettings.getShareDeviceAudio()) return false;
	const linuxSourceMode = await selectConfiguredDeviceShareLinuxSourceMode();
	if (linuxSourceMode !== null) return reconfigureActiveLinuxScreenShareAudioLink(linuxSourceMode);
	await stopActiveLinuxScreenShareAudioLink();
	const audioDeviceId = await resolveDeviceShareAudioDeviceId(MediaEngine.getActiveScreenShareVideoDeviceId());
	if (audioDeviceId === undefined) {
		MediaEngine.setScreenShareAudioMuted(true);
		return true;
	}
	return MediaEngine.ensureDeviceScreenShareMicPublication(audioDeviceId);
}

async function getConfiguredDeviceScreenShareAudio(videoDeviceId: string): Promise<{
	linuxSourceMode: 'system' | 'specific' | null;
	audioDeviceId: string | undefined;
}> {
	if (!VoiceSettings.getShareDeviceAudio()) return {linuxSourceMode: null, audioDeviceId: undefined};
	const linuxSourceMode = await selectConfiguredDeviceShareLinuxSourceMode();
	if (linuxSourceMode !== null) return {linuxSourceMode, audioDeviceId: undefined};
	return {linuxSourceMode: null, audioDeviceId: await resolveDeviceShareAudioDeviceId(videoDeviceId)};
}

export async function startConfiguredDeviceScreenShare(
	videoDeviceId: string,
	sourceName: string | null = null,
): Promise<boolean> {
	return scheduleConfiguredScreenShareMutation(async () => {
		ActiveScreenShareSource.setIngress('renderer');
		const {captureOptions, publishOptions} = await getConfiguredScreenShareOptions({
			shareContext: 'device',
			displayShareEnvironment: 'desktop-custom',
		});
		const {linuxSourceMode, audioDeviceId} = await getConfiguredDeviceScreenShareAudio(videoDeviceId);
		try {
			await MediaEngine.startDeviceScreenShare(
				{
					videoDeviceId,
					audioDeviceId,
					resolution: captureOptions.resolution,
				},
				publishOptions,
			);
		} catch (error) {
			logger.error('Failed to start device screen share', {
				error,
				videoDeviceId,
			});
		}
		const didStart = didScreenShareStart();
		if (didStart) {
			ActiveScreenShareSource.setPublishedSource('device', null, {sourceName});
			ActiveScreenShareSource.setSourceDimensions(null);
		}
		if (didStart && linuxSourceMode !== null) await linkManualAudioSourcesForDeviceShare('start', linuxSourceMode);
		return didStart;
	});
}

export async function switchConfiguredDeviceScreenShare(
	videoDeviceId: string,
	sourceName: string | null = null,
): Promise<boolean> {
	return scheduleConfiguredScreenShareMutation(async () => {
		ActiveScreenShareSource.setIngress('renderer');
		const {captureOptions, publishOptions} = await getConfiguredScreenShareOptions({
			shareContext: 'device',
			displayShareEnvironment: 'desktop-custom',
		});
		const {linuxSourceMode, audioDeviceId} = await getConfiguredDeviceScreenShareAudio(videoDeviceId);
		try {
			const didSwitch = await MediaEngine.replaceActiveDeviceScreenShare(
				{
					videoDeviceId,
					audioDeviceId,
					resolution: captureOptions.resolution,
				},
				publishOptions,
			);
			if (didSwitch) {
				ActiveScreenShareSource.setPublishedSource('device', null, {sourceName});
				ActiveScreenShareSource.setSourceDimensions(null);
			}
			if (didSwitch && linuxSourceMode !== null) await linkManualAudioSourcesForDeviceShare('switch', linuxSourceMode);
			return didSwitch;
		} catch (error) {
			logger.error('Failed to switch device screen share source', {
				error,
				videoDeviceId,
			});
			return false;
		}
	});
}
