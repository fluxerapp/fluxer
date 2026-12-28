// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {
	CAMERA_DESCRIPTOR as CAMERA_2_DESCRIPTOR,
	GET_PREMIUM_DESCRIPTOR,
	INSTANCE_WITHOUT_HTTPS_DESCRIPTOR,
	MEDIA_NEEDS_HTTPS_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {isInsecureBrowserContext} from '@app/features/platform/utils/SecureContext';
import * as PremiumModalCommands from '@app/features/premium/commands/PremiumModalCommands';
import {getPremiumProductName, shouldShowPremiumFeatures} from '@app/features/premium/utils/PremiumUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import type {ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {getAdvancedSettingsCategorySectionId} from '@app/features/user/components/modals/tabs/advanced_settings_tab/AdvancedSettingsCategories';
import {CompactComboboxRow} from '@app/features/user/components/modals/tabs/components/CompactComboboxRow';
import {useMediaPermission} from '@app/features/user/components/modals/tabs/hooks/useMediaPermission';
import styles from '@app/features/user/components/modals/tabs/UserVideoTab.module.css';
import {
	resolveUserVideoTabScreenShareState,
	SCREEN_SHARE_PRESET_DESCRIPTORS,
} from '@app/features/user/components/modals/tabs/UserVideoTabState';
import {shouldShowLiveKitScreenShareEncoderSettings} from '@app/features/user/components/settings_utils/SettingsVisibility';
import {
	CAMERA_QUALITY_DESCRIPTOR,
	AUTOMATIC_DESCRIPTOR as SCREEN_SHARE_BITRATE_AUTOMATIC_DESCRIPTOR,
	SCREEN_SHARE_BITRATE_DESCRIPTOR,
	SCREEN_SHARE_QUALITY_DESCRIPTOR,
} from '@app/features/user/utils/UserMessageDescriptors';
import * as VoiceSettingsCommands from '@app/features/voice/commands/VoiceSettingsCommands';
import {CameraPreviewModalStandalone} from '@app/features/voice/components/modals/CameraPreviewModal';
import {
	CAPTURE_DEVICES_USE_THE_GAMING_PRESET_DESCRIPTOR,
	type OfferedScreenShareResolution,
	offeredScreenShareResolution,
} from '@app/features/voice/components/StreamSettingsMenuContentStateMachine';
import {showsFluxerVoiceSettings} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import ActiveScreenShareSource from '@app/features/voice/state/ActiveScreenShareSource';
import type VoiceSettings from '@app/features/voice/state/VoiceSettings';
import type {CameraResolution, LiveVideosChoice} from '@app/features/voice/state/VoiceSettings';
import {
	resolveCameraQualityState,
	resolveLiveKitCameraQualityState,
} from '@app/features/voice/utils/CameraQualityOptions';
import {
	LIVE_VIDEOS_DESCRIPTION_DESCRIPTOR,
	LIVE_VIDEOS_DESCRIPTOR,
	liveVideosOptions,
} from '@app/features/voice/utils/LiveVideosSetting';
import {
	maxScreenShareResolution,
	resolveScreenShareFrameRate,
	resolveScreenShareQualityPick,
	type ScreenShareCursor,
	type ScreenShareQualityInput,
	type SupportedScreenShareFrameRate,
} from '@app/features/voice/utils/ScreenShareOptions';
import {buildSettingsDeviceOptions} from '@app/features/voice/utils/SettingsDeviceOptions';
import {isFullVideoQuality} from '@app/features/voice/utils/VideoQualityCaps';
import {getVideoQualityCaps} from '@app/features/voice/utils/VideoQualityEntitlement';
import {resolveEffectiveDeviceId} from '@app/features/voice/utils/VoiceDeviceManager';
import type {I18n} from '@lingui/core';
import {msg, ph} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {AtomIcon, GearIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useMemo} from 'react';

const FPS_DESCRIPTOR = msg({
	message: '{frameRate} FPS',
	comment: 'Frame rate option label in the video tab. FPS is a technical token and frameRate is a whole number.',
});

const CAMERA_RESOLUTION_LABELS: Record<CameraResolution, string> = {
	low: '480p',
	medium: '720p',
	high: '1080p',
};
const CAMERA_QUALITY_REQUIRES_PREMIUM_DESCRIPTOR = msg({
	message: 'Camera video in {resolution} needs {premiumProductName}.',
	comment:
		'Video settings note under the camera quality select when a higher camera resolution needs premium. {resolution} is a short label such as 1080p.',
});
const CAMERA_QUALITY_INSTANCE_LIMIT_DESCRIPTOR = msg({
	message: 'This instance currently allows camera video up to {resolution}.',
	comment:
		'Neutral video settings note under the camera quality select when instance limits cap camera resolution. {resolution} is a short label such as 720p.',
});
const CAMERA_QUALITY_SAVED_LIMITED_DESCRIPTOR = msg({
	message: 'Your saved {savedResolution} is not available, so your camera sends {resolution}.',
	comment:
		'Video settings note under the camera quality select when the saved camera resolution is above what this account can send. Resolutions are short labels such as 1080p or 720p.',
});
const PRODUCT_NEEDS_CAMERA_ACCESS_DESCRIPTOR = msg({
	message: '{productName} needs camera access to list your devices.',
	comment: 'Camera settings notice shown when camera permission has not been granted.',
});
const UNLOCK_HD_SCREEN_SHARE_DESCRIPTOR = msg({
	message: 'Unlock HD screen share with {premiumProductName}',
	comment: 'Premium upsell title in video settings.',
});
const HIGH_FRAME_RATE_REQUIRES_PREMIUM_DESCRIPTOR = msg({
	message: 'Frame rates above 30 FPS require {premiumProductName}',
	comment: 'Video settings note shown when higher frame rates require premium.',
});
const SELF_HOSTED_VIDEO_QUALITY_LIMIT_DESCRIPTOR = msg({
	message: 'This instance currently allows screen sharing up to {resolution} at {frameRate} FPS.',
	comment:
		'Neutral video settings note shown when instance limits cap screen share quality. {resolution} is a short label such as 1080p and {frameRate} is a whole number such as 30. FPS is a technical token.',
});
const SCREEN_SHARE_RESOLUTION_LABELS: Record<Exclude<OfferedScreenShareResolution, 'source'>, string> = {
	low_480p: '480p',
	medium: '720p',
	high: '1080p',
	ultra: '1440p',
};
const SOURCE_DESCRIPTOR = msg({
	message: 'Source',
	comment: 'Short label in the video tab for the native source resolution option. Keep it concise.',
});
const SCREEN_SHARE_PRESET_OWNED_DESCRIPTOR = msg({
	message: 'Set by the {preset} preset. Picking a value here switches to Custom.',
	comment:
		'Video settings note shown when a streaming preset decides the screen share resolution and frame rate. preset is the Gaming or Screen share preset label, and Custom is the third preset label.',
});
const SCREEN_SHARE_TIER_LIMITED_DESCRIPTOR = msg({
	message:
		'Your saved {savedResolution} at {savedFrameRate} FPS needs {premiumProductName}, so shares use {resolution} at {frameRate} FPS.',
	comment:
		'Video settings note shown when the saved screen share quality is above what this account can send. Resolutions are short labels such as 1440p or Source and rates are whole numbers. FPS is a technical token.',
});

const MIRROR_CAMERA_DESCRIPTOR = msg({
	message: 'Mirror camera',
	comment: 'Switch label in the video tab for flipping the local camera preview horizontally.',
});

const SCREEN_SHARE_BITRATE_DESCRIPTION_DESCRIPTOR = msg({
	message:
		'With Automatic, the bitrate follows your resolution and frame rate. Higher values keep fast motion sharper and use more upload bandwidth.',
	comment:
		'Description under the screen share bitrate select in the video tab. Automatic is the label of the default option.',
});
const SCREEN_SHARE_BITRATE_MBPS_DESCRIPTOR = msg({
	message: '{bitrate} Mbps',
	comment:
		'Option label of the screen share bitrate select in the video tab. bitrate is a formatted number of megabits per second. Mbps is a technical unit token.',
});

const SHOW_CURSOR_DESCRIPTOR = msg({
	message: 'Show cursor',
	comment: 'Label of the select in the video tab that sets whether the mouse cursor appears in your screen share.',
});
const SHOW_CURSOR_DESCRIPTION_DESCRIPTOR = msg({
	message:
		"Automatic shows the cursor when you share a screen and hides it when you share a window. Pick Never if a game's own cursor disappears while you share it.",
	comment:
		'Description under the show cursor select in the video tab. Automatic and Never are the labels of two options in the same select.',
});
const SHOW_CURSOR_ALWAYS_DESCRIPTOR = msg({
	message: 'Always',
	comment: 'Option of the show cursor select in the video tab: the mouse cursor always appears in your screen share.',
});
const SHOW_CURSOR_NEVER_DESCRIPTOR = msg({
	message: 'Never',
	comment: 'Option of the show cursor select in the video tab: the mouse cursor never appears in your screen share.',
});

const ADVANCED_VIDEO_SETTINGS_DESCRIPTOR = msg({
	message: 'Advanced video settings',
	comment: 'Subsection title in the video tab. Keep it concise.',
});
const OPEN_ADVANCED_MEDIA_SETTINGS_DESCRIPTOR = msg({
	message: 'Open advanced media settings',
	comment: 'Button label in the video tab that jumps to the advanced settings media section.',
});

function getScreenShareResolutionLabel(i18n: I18n, resolution: OfferedScreenShareResolution): string {
	return resolution === 'source' ? i18n._(SOURCE_DESCRIPTOR) : SCREEN_SHARE_RESOLUTION_LABELS[resolution];
}

interface VideoTabProps {
	voiceSettings: typeof VoiceSettings;
}

export const VideoTab: React.FC<VideoTabProps> = observer(({voiceSettings}) => {
	const {i18n} = useLingui();
	const {
		videoDeviceId,
		cameraResolution,
		mirrorCamera,
		screenshareResolution,
		videoFrameRate,
		streamingMode,
		screenShareContentHint,
	} = voiceSettings;
	const videoQualityCaps = getVideoQualityCaps();
	const hasHigherQuality = isFullVideoQuality(videoQualityCaps);
	const showPremium = shouldShowPremiumFeatures();
	const fluxerVoiceSettings = showsFluxerVoiceSettings();
	const cameraQuality = (fluxerVoiceSettings ? resolveCameraQualityState : resolveLiveKitCameraQualityState)({
		stored: cameraResolution,
		caps: videoQualityCaps,
		selfHosted: !showPremium,
	});
	const {devices, deviceState, status: permissionStatus, requestPermission} = useMediaPermission('video');
	const videoDeviceOptions = useMemo(
		() => buildSettingsDeviceOptions(deviceState, 'videoinput', i18n),
		[deviceState, i18n.locale],
	);
	const effectiveVideoDeviceId = resolveEffectiveDeviceId(videoDeviceId, devices) ?? 'default';
	const cameraResolutionOptions: ReadonlyArray<ComboboxOption<CameraResolution>> = cameraQuality.options.map(
		(option) => ({
			value: option.value,
			label: CAMERA_RESOLUTION_LABELS[option.value],
			isDisabled: option.isDisabled,
		}),
	);
	const lowestBlockedCameraResolution = cameraQuality.options.find((option) => option.isDisabled)?.value ?? 'high';
	const liveShareContext = ActiveScreenShareSource.getShareContext();
	const screenShareQuality: ScreenShareQualityInput = {
		mode: streamingMode,
		storedResolution: screenshareResolution,
		storedFrameRate: videoFrameRate,
		caps: videoQualityCaps,
		context: liveShareContext ?? 'display',
	};
	const screenShareState = resolveUserVideoTabScreenShareState({
		quality: screenShareQuality,
		hintSetting: screenShareContentHint,
		bitrate: voiceSettings.getScreenShareBitrateBudget(),
		selfHosted: !showPremium,
	});
	const screenshareResolutionOptions: ReadonlyArray<ComboboxOption<OfferedScreenShareResolution>> =
		screenShareState.resolutionOptions.map((option) => ({
			value: option.value,
			label: getScreenShareResolutionLabel(i18n, option.value),
			isDisabled: option.isDisabled,
		}));
	const frameRateOptions: ReadonlyArray<ComboboxOption<SupportedScreenShareFrameRate>> =
		screenShareState.frameRateOptions.map((value) => ({
			value,
			label: i18n._(FPS_DESCRIPTOR, {frameRate: value}),
		}));
	const bitrateOptions: ReadonlyArray<ComboboxOption<number | null>> = [
		{value: null, label: i18n._(SCREEN_SHARE_BITRATE_AUTOMATIC_DESCRIPTOR)},
		...screenShareState.bitrateOptions.map((value) => ({
			value,
			label: i18n._(SCREEN_SHARE_BITRATE_MBPS_DESCRIPTOR, {
				bitrate: i18n.number(value / 1_000_000, {maximumFractionDigits: 1}),
			}),
		})),
	];
	const cursorOptions: ReadonlyArray<ComboboxOption<ScreenShareCursor>> = [
		{value: 'auto', label: i18n._(SCREEN_SHARE_BITRATE_AUTOMATIC_DESCRIPTOR)},
		{value: 'always', label: i18n._(SHOW_CURSOR_ALWAYS_DESCRIPTOR)},
		{value: 'never', label: i18n._(SHOW_CURSOR_NEVER_DESCRIPTOR)},
	];
	const handleCameraPreview = async () => {
		const granted = await requestPermission();
		if (granted) {
			ModalCommands.push(
				modal(() => (
					<CameraPreviewModalStandalone
						showEnableCameraButton={false}
						data-flx="user.video-tab.handle-camera-preview.camera-preview-modal-standalone"
					/>
				)),
			);
		}
	};
	const handleScreenshareResolutionChange = (value: OfferedScreenShareResolution) => {
		const patch = resolveScreenShareQualityPick(screenShareQuality, {axis: 'resolution', resolution: value});
		if (patch === null) return;
		VoiceSettingsCommands.update(patch);
	};
	const handleVideoFrameRateChange = (value: SupportedScreenShareFrameRate) => {
		const patch = resolveScreenShareQualityPick(screenShareQuality, {axis: 'frameRate', frameRate: value});
		if (patch === null) return;
		VoiceSettingsCommands.update(patch);
	};
	const handleOpenAdvancedVideoSettings = useCallback(() => {
		ComponentBus.dispatch('USER_SETTINGS_TAB_SELECT', {
			tab: 'advanced_settings',
			section: getAdvancedSettingsCategorySectionId('media'),
		});
	}, []);
	const contentClassName = styles.content;
	const mediaBlocked = isInsecureBrowserContext();
	let deviceNotice: React.ReactNode = null;
	if (devices.length === 0 && permissionStatus !== 'loading') {
		const noticeClassName = styles.deviceNotice;
		const noticeTextClassName = styles.deviceNoticeText;
		const noticeTitle = (
			<div className={styles.deviceNoticeTitle} data-flx="user.video-tab.device-notice-title">
				{mediaBlocked ? i18n._(INSTANCE_WITHOUT_HTTPS_DESCRIPTOR) : <Trans>No camera found</Trans>}
			</div>
		);
		const descriptionClassName = styles.deviceNoticeDescription;
		let noticeDescription: React.ReactNode;
		if (mediaBlocked) {
			noticeDescription = i18n._(MEDIA_NEEDS_HTTPS_DESCRIPTOR);
		} else if (permissionStatus === 'denied') {
			noticeDescription = (
				<Trans comment="Shown in video settings on the macOS app when camera access is denied. {ph({PRODUCT_NAME: RuntimeConfig.productName})} is the app name. Keep 'System Settings', 'Privacy & Security' and the permission name as macOS shows them in this language.">
					Allow {ph({PRODUCT_NAME: RuntimeConfig.productName})} to access your camera in System Settings → Privacy &
					Security → Camera.
				</Trans>
			);
		} else if (permissionStatus === 'granted') {
			noticeDescription = <Trans>Connect a camera and try again.</Trans>;
		} else {
			noticeDescription = i18n._(PRODUCT_NEEDS_CAMERA_ACCESS_DESCRIPTOR, {productName: RuntimeConfig.productName});
		}
		deviceNotice = (
			<div className={noticeClassName} data-flx="user.video-tab.device-notice">
				<div className={noticeTextClassName} data-flx="user.video-tab.device-notice-text">
					{noticeTitle}
					<p className={descriptionClassName} data-flx="user.video-tab.device-notice-description">
						{noticeDescription}
					</p>
				</div>
				{permissionStatus !== 'granted' && !mediaBlocked ? (
					<Button
						variant="secondary"
						small={true}
						onClick={() => {
							void requestPermission();
						}}
						data-flx="user.video-tab.button"
					>
						<Trans>Allow camera</Trans>
					</Button>
				) : null}
			</div>
		);
	}
	return (
		<div className={contentClassName} data-flx="user.video-tab.content">
			{deviceNotice}
			<div className={styles.controlGroup} data-flx="user.video-tab.camera-settings-group">
				<CompactComboboxRow
					label={i18n._(CAMERA_2_DESCRIPTOR)}
					value={effectiveVideoDeviceId}
					options={videoDeviceOptions}
					onChange={(value) => VoiceSettingsCommands.update({videoDeviceId: value})}
					controlWidth="wide"
					menuMinWidth={280}
					dataFlx="user.video-tab.select.update"
					data-flx="user.user-video-tab.video-tab.compact-combobox-row.update"
				/>
				<div className={styles.cameraControlGroup} data-flx="user.video-tab.camera-control-group">
					<Switch
						label={i18n._(MIRROR_CAMERA_DESCRIPTOR)}
						value={mirrorCamera}
						onChange={(value) => VoiceSettingsCommands.update({mirrorCamera: value})}
						data-flx="user.user-video-tab.video-tab.switch.update"
					/>
					<Button
						variant="primary"
						fitContent
						className={styles.actionButton}
						onClick={handleCameraPreview}
						data-flx="user.video-tab.action-button.camera-preview"
					>
						<Trans>Start camera test and configure effects</Trans>
					</Button>
				</div>
				<CompactComboboxRow<CameraResolution>
					label={i18n._(CAMERA_QUALITY_DESCRIPTOR)}
					options={cameraResolutionOptions}
					value={cameraQuality.effective}
					onChange={(value) => VoiceSettingsCommands.update({cameraResolution: value})}
					isSearchable={false}
					controlWidth="small"
					dataFlx="user.video-tab.select.camera-resolution-update"
					data-flx="user.user-video-tab.video-tab.compact-combobox-row.update--2"
				/>
				{cameraQuality.limit === 'premium' && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.camera-premium-note">
						<AtomIcon
							weight="fill"
							size={remFromPx(14)}
							className={styles.frameRateIcon}
							data-flx="user.video-tab.camera-premium-icon"
						/>
						{i18n._(CAMERA_QUALITY_REQUIRES_PREMIUM_DESCRIPTOR, {
							premiumProductName: getPremiumProductName(),
							resolution: CAMERA_RESOLUTION_LABELS[lowestBlockedCameraResolution],
						})}
					</div>
				)}
				{cameraQuality.limit === 'instance' && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.camera-instance-limit-note">
						{i18n._(CAMERA_QUALITY_INSTANCE_LIMIT_DESCRIPTOR, {
							resolution: CAMERA_RESOLUTION_LABELS[cameraQuality.highestAllowed],
						})}
					</div>
				)}
				{cameraQuality.saved !== null && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.camera-saved-limit-note">
						{i18n._(CAMERA_QUALITY_SAVED_LIMITED_DESCRIPTOR, {
							resolution: CAMERA_RESOLUTION_LABELS[cameraQuality.effective],
							savedResolution: CAMERA_RESOLUTION_LABELS[cameraQuality.saved],
						})}
					</div>
				)}
				{fluxerVoiceSettings && (
					<CompactComboboxRow<LiveVideosChoice | null>
						label={i18n._(LIVE_VIDEOS_DESCRIPTOR)}
						description={i18n._(LIVE_VIDEOS_DESCRIPTION_DESCRIPTOR)}
						options={liveVideosOptions(i18n)}
						value={voiceSettings.getMaxLiveVideos()}
						onChange={(value) => voiceSettings.setMaxLiveVideos(value)}
						isSearchable={false}
						controlWidth="small"
						dataFlx="user.video-tab.select.live-videos"
						data-flx="user.user-video-tab.video-tab.compact-combobox-row.live-videos"
					/>
				)}
			</div>
			<div className={styles.controlGroup} data-flx="user.video-tab.screen-sharing-group">
				<CompactComboboxRow<OfferedScreenShareResolution>
					label={i18n._(SCREEN_SHARE_QUALITY_DESCRIPTOR)}
					options={screenshareResolutionOptions}
					value={screenShareState.resolution}
					onChange={handleScreenshareResolutionChange}
					isSearchable={false}
					controlWidth="small"
					dataFlx="user.video-tab.select.screenshare-resolution-change"
					data-flx="user.user-video-tab.video-tab.compact-combobox-row.screenshare-resolution-change"
				/>
				{!hasHigherQuality && showPremium && (
					<div className={styles.premiumCard} data-flx="user.video-tab.premium-card">
						<div className={styles.premiumHeader} data-flx="user.video-tab.premium-header">
							<AtomIcon
								weight="fill"
								size={remFromPx(18)}
								className={styles.premiumIcon}
								data-flx="user.video-tab.premium-icon"
							/>
							<span className={styles.premiumTitle} data-flx="user.video-tab.premium-title">
								{i18n._(UNLOCK_HD_SCREEN_SHARE_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
							</span>
						</div>
						<p className={styles.premiumDescription} data-flx="user.video-tab.premium-description">
							<Trans>
								Share your screen in high definition (1080p), quad HD (1440p), or native source resolution, at up to 60
								FPS.
							</Trans>
						</p>
						<Button
							variant="secondary"
							small={true}
							onClick={() => PremiumModalCommands.open()}
							data-flx="user.video-tab.button.open"
						>
							{i18n._(GET_PREMIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
						</Button>
					</div>
				)}
				<CompactComboboxRow<SupportedScreenShareFrameRate>
					label={<Trans>Frame rate</Trans>}
					options={frameRateOptions}
					value={screenShareState.frameRate}
					onChange={handleVideoFrameRateChange}
					isSearchable={false}
					controlWidth="small"
					dataFlx="user.video-tab.select.frame-rate-change"
					data-flx="user.user-video-tab.video-tab.compact-combobox-row.video-frame-rate-change"
				/>
				{!hasHigherQuality && showPremium && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.frame-rate-note">
						<AtomIcon
							weight="fill"
							size={remFromPx(14)}
							className={styles.frameRateIcon}
							data-flx="user.video-tab.frame-rate-icon"
						/>
						{i18n._(HIGH_FRAME_RATE_REQUIRES_PREMIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
					</div>
				)}
				{!hasHigherQuality && !showPremium && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.instance-limit-note">
						{i18n._(SELF_HOSTED_VIDEO_QUALITY_LIMIT_DESCRIPTOR, {
							frameRate: resolveScreenShareFrameRate(videoQualityCaps.screenShareMaxFrameRate),
							resolution: getScreenShareResolutionLabel(
								i18n,
								offeredScreenShareResolution(maxScreenShareResolution(videoQualityCaps)),
							),
						})}
					</div>
				)}
				{screenShareState.preset !== null && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.preset-note">
						{i18n._(SCREEN_SHARE_PRESET_OWNED_DESCRIPTOR, {
							preset: i18n._(SCREEN_SHARE_PRESET_DESCRIPTORS[screenShareState.preset]),
						})}
					</div>
				)}
				{screenShareState.presetOverriddenByContext && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.preset-context-note">
						{i18n._(CAPTURE_DEVICES_USE_THE_GAMING_PRESET_DESCRIPTOR)}
					</div>
				)}
				{screenShareState.saved !== null && (
					<div className={styles.frameRateNote} data-flx="user.video-tab.tier-limit-note">
						<AtomIcon
							weight="fill"
							size={remFromPx(14)}
							className={styles.frameRateIcon}
							data-flx="user.video-tab.tier-limit-icon"
						/>
						{i18n._(SCREEN_SHARE_TIER_LIMITED_DESCRIPTOR, {
							frameRate: screenShareState.frameRate,
							premiumProductName: getPremiumProductName(),
							resolution: getScreenShareResolutionLabel(i18n, screenShareState.resolution),
							savedFrameRate: screenShareState.saved.frameRate,
							savedResolution: getScreenShareResolutionLabel(i18n, screenShareState.saved.resolution),
						})}
					</div>
				)}
				{hasHigherQuality && shouldShowLiveKitScreenShareEncoderSettings() && (
					<CompactComboboxRow<number | null>
						label={i18n._(SCREEN_SHARE_BITRATE_DESCRIPTOR)}
						description={i18n._(SCREEN_SHARE_BITRATE_DESCRIPTION_DESCRIPTOR)}
						options={bitrateOptions}
						value={screenShareState.bitrate}
						onChange={(value) => VoiceSettingsCommands.update({screenShareBitrate: value})}
						isSearchable={false}
						controlWidth="small"
						dataFlx="user.video-tab.select.screen-share-bitrate-change"
						data-flx="user.user-video-tab.video-tab.compact-combobox-row.screen-share-bitrate-change"
					/>
				)}
				{fluxerVoiceSettings && (
					<CompactComboboxRow<ScreenShareCursor>
						label={i18n._(SHOW_CURSOR_DESCRIPTOR)}
						description={i18n._(SHOW_CURSOR_DESCRIPTION_DESCRIPTOR)}
						options={cursorOptions}
						value={voiceSettings.screenShareCursor}
						onChange={(value) => VoiceSettingsCommands.update({screenShareCursor: value})}
						isSearchable={false}
						controlWidth="small"
						dataFlx="user.video-tab.select.screen-share-cursor"
						data-flx="user.user-video-tab.video-tab.compact-combobox-row.screen-share-cursor"
					/>
				)}
			</div>
			<div className={styles.actionRow} data-flx="user.video-tab.advanced-video-settings-section">
				<span className={styles.actionLabel} data-flx="user.video-tab.advanced-video-settings-label">
					{i18n._(ADVANCED_VIDEO_SETTINGS_DESCRIPTOR)}
				</span>
				<Button
					variant="secondary"
					fitContent
					leftIcon={
						<GearIcon size={remFromPx(16)} weight="bold" data-flx="user.video-tab.advanced-settings.gear-icon" />
					}
					onClick={handleOpenAdvancedVideoSettings}
					data-flx="user.video-tab.button.open-advanced-video-settings"
				>
					{i18n._(OPEN_ADVANCED_MEDIA_SETTINGS_DESCRIPTOR)}
				</Button>
			</div>
		</div>
	);
});
