// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import PrivacyPreferences from '@app/features/user/state/PrivacyPreferences';
import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import {makeAutoObservable} from 'mobx';

const logger = new Logger('ScreenSharePreviewSession');

class ScreenSharePreviewSession {
	previewEnabled = true;
	streamKey: string | null = null;
	deletedStreamKey: string | null = null;
	private observing = false;

	constructor() {
		makeAutoObservable<this, 'observing'>(this, {observing: false}, {autoBind: true});
	}

	appliesPerStream(): boolean {
		return isFluxerVoiceCaptureActive();
	}

	isUserOptedOut(): boolean {
		return this.appliesPerStream() && PrivacyPreferences.getDisableStreamPreviews();
	}

	arePreviewsDisabled(): boolean {
		if (!this.appliesPerStream()) return PrivacyPreferences.getDisableStreamPreviews();
		return PrivacyPreferences.getDisableStreamPreviews() || !this.previewEnabled;
	}

	beginSetup(): void {
		this.observe();
		if (this.streamKey !== null || LocalVoiceState.getSelfStream()) return;
		this.previewEnabled = !PrivacyPreferences.getDisableStreamPreviews();
	}

	setPreviewEnabled(enabled: boolean): void {
		this.observe();
		if (!this.appliesPerStream()) {
			PrivacyPreferences.setDisableStreamPreviews(!enabled);
			return;
		}
		this.previewEnabled = enabled;
		if (!enabled) this.deleteLivePreview();
	}

	attachStream(streamKey: string): void {
		this.observe();
		if (this.streamKey === streamKey) return;
		if (isFluxerVoiceSwitchOn()) this.deleteLivePreview();
		this.streamKey = streamKey;
	}

	noteUploaded(streamKey: string): void {
		if (this.deletedStreamKey !== streamKey) return;
		if (this.streamKey === streamKey && !this.arePreviewsDisabled()) {
			this.deletedStreamKey = null;
			return;
		}
		this.sendDelete(streamKey);
	}

	private endStream(): void {
		if (isFluxerVoiceSwitchOn()) this.deleteLivePreview();
		this.streamKey = null;
		this.previewEnabled = !PrivacyPreferences.getDisableStreamPreviews();
	}

	private applyUserSetting(disabled: boolean): void {
		if (disabled) {
			this.deleteLivePreview();
			return;
		}
		if (this.streamKey === null && !LocalVoiceState.getSelfStream()) this.previewEnabled = true;
	}

	private deleteLivePreview(): void {
		const streamKey = this.streamKey;
		if (streamKey === null || this.deletedStreamKey === streamKey) return;
		this.sendDelete(streamKey);
	}

	private sendDelete(streamKey: string): void {
		this.deletedStreamKey = streamKey;
		http.delete(Endpoints.STREAM_PREVIEW(streamKey)).catch((error) => {
			logger.warn('Failed to delete screen share preview', {streamKey, error});
		});
	}

	private observe(): void {
		if (this.observing) return;
		this.observing = true;
		this.previewEnabled = !PrivacyPreferences.getDisableStreamPreviews();
		safeReaction(
			() => PrivacyPreferences.getDisableStreamPreviews(),
			(disabled) => this.applyUserSetting(disabled),
		);
		safeReaction(
			() => LocalVoiceState.getSelfStream(),
			(streaming) => {
				if (!streaming) this.endStream();
			},
		);
	}
}

export default new ScreenSharePreviewSession();
