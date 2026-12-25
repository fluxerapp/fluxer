// SPDX-License-Identifier: AGPL-3.0-or-later

export {type ApmConfig, NsMode, type VadThresholds} from '../media/core/ClientCoreBinding';
export {
	captureOsNoiseSuppressionActive,
	DEFAULT_FLUXER_VOICE_INPUT_CHANNELS,
	DEFAULT_FLUXER_VOICE_NOISE_MODE,
	FLUXER_VOICE_INPUT_CHANNEL_PICKER_MIN_CHANNELS,
	FLUXER_VOICE_NOISE_MODES,
	type FluxerVoiceCapture,
	type FluxerVoiceCaptureConstraints,
	type FluxerVoiceCaptureSettings,
	type FluxerVoiceInputChannels,
	type FluxerVoiceProcessingMode,
	isFluxerVoiceInputChannels,
	isFluxerVoiceNoiseMode,
	isFluxerVoiceNoiseModeAvailable,
	resolveFluxerVoiceCapture,
	sameFluxerVoiceApm,
	supportsFluxerVoiceStereoCapture,
} from './CapturePolicy';
export {
	clampGalleryPage,
	EMPTY_GALLERY_PAGING_STATE,
	type GalleryPagingState,
	type GalleryTile,
	pageGallery,
} from './GalleryPaging';
export {
	STREAM_PREVIEW_E2EE_CONTENT_TYPE,
	type StreamPreviewBinding,
	type StreamPreviewOpener,
	type StreamPreviewView,
	viewStreamPreview,
} from './StreamPreviewPolicy';
