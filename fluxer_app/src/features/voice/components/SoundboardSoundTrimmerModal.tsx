// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {
	CANCEL_DESCRIPTOR,
	PAUSE_DESCRIPTOR as PAUSE_SELECTION_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {getCachedNumberFormat} from '@app/features/i18n/utils/IntlCache';
import {formatFileSize} from '@app/features/messaging/utils/FileUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {Spinner} from '@app/features/ui/components/Spinner';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {AudioWaveform, computePeaks} from '@app/features/voice/components/AudioWaveform';
import styles from '@app/features/voice/components/SoundboardSoundTrimmerModal.module.css';
import {resolveAudioContextConstructor} from '@app/features/voice/engine/VoiceSharedAudioContext';
import {
	canEncodeSoundboardOpus,
	encodeSoundboardOggOpus,
	isUploadableSoundboardFile,
} from '@app/features/voice/utils/SoundboardAudioEncode';
import {SOUNDBOARD_SOUND_MAX_BYTES, SOUNDBOARD_SOUND_MAX_DURATION_MS} from '@fluxer/constants/src/SoundboardConstants';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {PauseIcon, PlayIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useMemo, useRef, useState} from 'react';

const TRIMMER_TITLE_DESCRIPTOR = msg({
	message: 'Trim sound',
	comment: 'Title of the modal that lets the user crop an audio file down to the soundboard sound length cap.',
});
const TRIMMER_HELP_DESCRIPTOR = msg({
	message: 'Drag the handles to choose up to 5.2 seconds of audio. The selected region is what gets uploaded.',
	comment: 'Help text in the soundboard sound trimmer modal explaining how the selection works.',
});

const USE_SELECTION_DESCRIPTOR = msg({
	message: 'Use selection',
	comment: 'Primary action button in the trimmer modal: accept the current selection and upload it.',
});
const PLAY_SELECTION_DESCRIPTOR = msg({
	message: 'Play selection',
	comment: 'Button label in the trimmer modal. Plays the currently selected portion.',
});

const SELECTION_TOO_SHORT_DESCRIPTOR = msg({
	message: 'Selection must be at least {seconds, plural, one {# second} other {# seconds}}.',
	comment: 'Error displayed when the trimmed soundboard sound selection is below the minimum duration.',
});
const ENCODED_TOO_LARGE_DESCRIPTOR = msg({
	message: 'Trimmed clip is over the {limit} size limit. Try a shorter selection.',
	comment: 'Error displayed when the encoded trimmed audio exceeds the soundboard sound size cap.',
});
const CANNOT_CONVERT_DESCRIPTOR = msg({
	message: "This browser can't convert audio. Upload an MP3 or OGG file of up to 5.2 seconds.",
	comment:
		'Error displayed in the soundboard sound trimmer when the browser has no Opus encoder and the file cannot be uploaded as it is.',
});
const COULD_NOT_DECODE_DESCRIPTOR = msg({
	message: 'Could not decode this audio file.',
	comment: 'Error displayed when the browser fails to decode an audio file selected for a soundboard sound upload.',
});

const logger = new Logger('SoundboardSoundTrimmerModal');

const MAX_DURATION_SECONDS = SOUNDBOARD_SOUND_MAX_DURATION_MS / 1000;
const MIN_DURATION_SECONDS = 0.1;
const PEAK_BIN_COUNT = 600;

interface TrimmedAudioResult {
	blob: Blob;
	durationMs: number;
}

interface SoundboardSoundTrimmerModalProps {
	sourceFile: File;
	onConfirm: (result: TrimmedAudioResult) => Promise<void> | void;
}

const SoundboardSoundTrimmerModal: React.FC<SoundboardSoundTrimmerModalProps> = observer(({sourceFile, onConfirm}) => {
	const {i18n} = useLingui();
	const [audioBuffer, setAudioBuffer] = useState<AudioBuffer | null>(null);
	const [decodeError, setDecodeError] = useState<string | null>(null);
	const [startSeconds, setStartSeconds] = useState(0);
	const [endSeconds, setEndSeconds] = useState(MAX_DURATION_SECONDS);
	const [playheadSeconds, setPlayheadSeconds] = useState<number | null>(null);
	const [isPlaying, setIsPlaying] = useState(false);
	const [submitting, setSubmitting] = useState(false);
	const [error, setError] = useState<string | null>(null);
	const audioContextRef = useRef<AudioContext | null>(null);
	const sourceNodeRef = useRef<AudioBufferSourceNode | null>(null);
	const playbackStartedAtRef = useRef<number>(0);
	const playbackOffsetRef = useRef<number>(0);
	const rafRef = useRef<number | null>(null);

	useEffect(() => {
		let cancelled = false;
		let decodeContext: AudioContext | null = null;
		(async () => {
			try {
				const Ctor = resolveAudioContextConstructor();
				if (!Ctor) {
					setDecodeError(i18n._(COULD_NOT_DECODE_DESCRIPTOR));
					return;
				}
				const ctx = new Ctor();
				decodeContext = ctx;
				audioContextRef.current = ctx;
				const buf = await sourceFile.arrayBuffer();
				const decoded = await ctx.decodeAudioData(buf.slice(0));
				if (cancelled) return;
				setAudioBuffer(decoded);
				const initialEnd = Math.min(decoded.duration, MAX_DURATION_SECONDS);
				setStartSeconds(0);
				setEndSeconds(initialEnd);
			} catch (decodeErr) {
				logger.warn('Failed to decode the soundboard sound source', {error: decodeErr});
				if (!cancelled) setDecodeError(i18n._(COULD_NOT_DECODE_DESCRIPTOR));
			}
		})();
		return () => {
			cancelled = true;
			if (decodeContext && audioContextRef.current === decodeContext) {
				audioContextRef.current = null;
				void decodeContext.close().catch(() => {});
			}
		};
	}, [i18n, sourceFile]);

	const peaks = useMemo(() => (audioBuffer ? computePeaks(audioBuffer, PEAK_BIN_COUNT) : null), [audioBuffer]);
	const totalDuration = audioBuffer?.duration ?? 0;
	const selectionDuration = Math.max(0, endSeconds - startSeconds);

	const stopRaf = useCallback(() => {
		if (rafRef.current != null) {
			cancelAnimationFrame(rafRef.current);
			rafRef.current = null;
		}
	}, []);

	const stopPlayback = useCallback(() => {
		const node = sourceNodeRef.current;
		if (node) {
			try {
				node.stop();
			} catch {}
			try {
				node.disconnect();
			} catch {}
		}
		sourceNodeRef.current = null;
		stopRaf();
		setIsPlaying(false);
		setPlayheadSeconds(null);
	}, [stopRaf]);

	useEffect(() => {
		return () => {
			stopPlayback();
			const ctx = audioContextRef.current;
			if (ctx) void ctx.close().catch(() => {});
			audioContextRef.current = null;
		};
	}, [stopPlayback]);

	const tickPlayhead = useCallback(() => {
		const ctx = audioContextRef.current;
		if (!ctx) return;
		const elapsed = ctx.currentTime - playbackStartedAtRef.current;
		const next = playbackOffsetRef.current + elapsed;
		if (next >= endSeconds) {
			stopPlayback();
			return;
		}
		setPlayheadSeconds(next);
		rafRef.current = requestAnimationFrame(tickPlayhead);
	}, [endSeconds, stopPlayback]);

	const startPlayback = useCallback(() => {
		const ctx = audioContextRef.current;
		if (!ctx || !audioBuffer) return;
		stopPlayback();
		const node = ctx.createBufferSource();
		node.buffer = audioBuffer;
		node.connect(ctx.destination);
		sourceNodeRef.current = node;
		playbackOffsetRef.current = startSeconds;
		playbackStartedAtRef.current = ctx.currentTime;
		node.onended = () => {
			if (sourceNodeRef.current === node) {
				stopPlayback();
			}
		};
		try {
			node.start(0, startSeconds, Math.max(0.001, endSeconds - startSeconds));
			setIsPlaying(true);
			setPlayheadSeconds(startSeconds);
			rafRef.current = requestAnimationFrame(tickPlayhead);
		} catch (playErr) {
			logger.warn('Failed to start preview playback', {error: playErr});
			stopPlayback();
		}
	}, [audioBuffer, startSeconds, endSeconds, stopPlayback, tickPlayhead]);

	const togglePlayback = useCallback(() => {
		if (isPlaying) {
			stopPlayback();
		} else {
			startPlayback();
		}
	}, [isPlaying, startPlayback, stopPlayback]);

	const formatSeconds = useCallback(
		(value: number) =>
			getCachedNumberFormat(getFormattingLocale(), {
				style: 'unit',
				unit: 'second',
				unitDisplay: 'narrow',
				minimumFractionDigits: 2,
				maximumFractionDigits: 2,
			}).format(Math.max(0, value)),
		[i18n.locale],
	);

	const handleSelectionChange = useCallback(
		(next: {startSeconds: number; endSeconds: number}) => {
			stopPlayback();
			setStartSeconds(next.startSeconds);
			setEndSeconds(next.endSeconds);
			setError(null);
		},
		[stopPlayback],
	);

	const close = useCallback(() => {
		stopPlayback();
		ModalCommands.popByType(SoundboardSoundTrimmerModal);
	}, [stopPlayback]);

	const confirm = useCallback(async () => {
		if (!audioBuffer) return;
		if (selectionDuration < MIN_DURATION_SECONDS) {
			setError(i18n._(SELECTION_TOO_SHORT_DESCRIPTOR, {seconds: MIN_DURATION_SECONDS}));
			return;
		}
		setError(null);
		setSubmitting(true);
		try {
			let blob: Blob;
			if (await canEncodeSoundboardOpus()) {
				blob = await encodeSoundboardOggOpus(audioBuffer, startSeconds, endSeconds);
			} else if (
				startSeconds === 0 &&
				endSeconds >= audioBuffer.duration - 0.001 &&
				isUploadableSoundboardFile(sourceFile, audioBuffer.duration)
			) {
				blob = sourceFile;
			} else {
				setError(i18n._(CANNOT_CONVERT_DESCRIPTOR));
				setSubmitting(false);
				return;
			}
			if (blob.size > SOUNDBOARD_SOUND_MAX_BYTES) {
				setError(
					i18n._(ENCODED_TOO_LARGE_DESCRIPTOR, {
						limit: formatFileSize(getFormattingLocale(), SOUNDBOARD_SOUND_MAX_BYTES),
					}),
				);
				setSubmitting(false);
				return;
			}
			stopPlayback();
			await onConfirm({blob, durationMs: Math.round(selectionDuration * 1000)});
			ModalCommands.popByType(SoundboardSoundTrimmerModal);
		} catch (error) {
			logger.error('Failed to confirm the trimmed soundboard sound', error);
			setSubmitting(false);
		}
	}, [audioBuffer, selectionDuration, startSeconds, endSeconds, onConfirm, stopPlayback, i18n, sourceFile]);

	const selectionTooShort = selectionDuration < MIN_DURATION_SECONDS;
	const selectionTooLong = selectionDuration > MAX_DURATION_SECONDS + 0.001;

	let trimmerBody: React.ReactNode;
	if (decodeError) {
		trimmerBody = (
			<p className={styles.errorText} data-flx="voice.soundboard-sound-trimmer-modal.decode-error">
				{decodeError}
			</p>
		);
	} else if (!audioBuffer || !peaks) {
		trimmerBody = (
			<div className={styles.spinnerWrap} data-flx="voice.soundboard-sound-trimmer-modal.spinner-wrap">
				<Spinner data-flx="voice.soundboard-sound-trimmer-modal.spinner" />
			</div>
		);
	} else {
		trimmerBody = (
			<>
				<AudioWaveform
					peaks={peaks}
					durationSeconds={totalDuration}
					startSeconds={startSeconds}
					endSeconds={endSeconds}
					minSelectionSeconds={MIN_DURATION_SECONDS}
					maxSelectionSeconds={MAX_DURATION_SECONDS}
					playheadSeconds={playheadSeconds}
					onSelectionChange={handleSelectionChange}
					data-flx="voice.soundboard-sound-trimmer-modal.waveform"
				/>
				<div className={styles.meta} data-flx="voice.soundboard-sound-trimmer-modal.meta">
					<span
						className={selectionTooShort || selectionTooLong ? styles.metaWarning : undefined}
						data-flx="voice.soundboard-sound-trimmer-modal.selection-meta"
					>
						<Trans>
							Selection: {formatSeconds(selectionDuration)} (max {formatSeconds(MAX_DURATION_SECONDS)})
						</Trans>
					</span>
					<span data-flx="voice.soundboard-sound-trimmer-modal.range-meta">
						{formatSeconds(startSeconds)} → {formatSeconds(endSeconds)}
					</span>
				</div>
				<div className={styles.controls} data-flx="voice.soundboard-sound-trimmer-modal.controls">
					<Button
						variant="secondary"
						small
						onClick={togglePlayback}
						data-flx="voice.soundboard-sound-trimmer-modal.play-button"
					>
						<span className={styles.playButton} data-flx="voice.soundboard-sound-trimmer-modal.play-button">
							{isPlaying ? (
								<PauseIcon
									size={remFromPx(14)}
									weight="fill"
									data-flx="voice.soundboard-sound-trimmer-modal.pause-icon"
								/>
							) : (
								<PlayIcon
									size={remFromPx(14)}
									weight="fill"
									data-flx="voice.soundboard-sound-trimmer-modal.play-icon"
								/>
							)}
							<flx-i18n data-flx="voice.soundboard-sound-trimmer-modal.flx-i18n">
								{isPlaying ? i18n._(PAUSE_SELECTION_DESCRIPTOR) : i18n._(PLAY_SELECTION_DESCRIPTOR)}
							</flx-i18n>
						</span>
					</Button>
				</div>
				{error ? (
					<p className={styles.errorText} data-flx="voice.soundboard-sound-trimmer-modal.error">
						{error}
					</p>
				) : null}
			</>
		);
	}
	return (
		<Modal.Root size="small" centered data-flx="voice.soundboard-sound-trimmer-modal.modal-root">
			<Modal.Header
				title={i18n._(TRIMMER_TITLE_DESCRIPTOR)}
				onClose={close}
				data-flx="voice.soundboard-sound-trimmer-modal.modal-header"
			/>
			<Modal.Content padding="default" data-flx="voice.soundboard-sound-trimmer-modal.modal-content">
				<div className={styles.body} data-flx="voice.soundboard-sound-trimmer-modal.body">
					<div className={styles.fileName} data-flx="voice.soundboard-sound-trimmer-modal.file-name">
						{sourceFile.name}
					</div>
					<p className={styles.helpText} data-flx="voice.soundboard-sound-trimmer-modal.help-text">
						{i18n._(TRIMMER_HELP_DESCRIPTOR)}
					</p>
					{trimmerBody}
				</div>
			</Modal.Content>
			<Modal.Footer data-flx="voice.soundboard-sound-trimmer-modal.modal-footer">
				<Button variant="secondary" onClick={close} data-flx="voice.soundboard-sound-trimmer-modal.cancel-button">
					{i18n._(CANCEL_DESCRIPTOR)}
				</Button>
				<Button
					variant="primary"
					onClick={confirm}
					disabled={!audioBuffer || selectionTooShort || selectionTooLong || submitting}
					submitting={submitting}
					data-flx="voice.soundboard-sound-trimmer-modal.confirm-button"
				>
					{i18n._(USE_SELECTION_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});

SoundboardSoundTrimmerModal.displayName = 'SoundboardSoundTrimmerModal';

export function openSoundboardSoundTrimmerModal(props: SoundboardSoundTrimmerModalProps): void {
	ModalCommands.push(
		ModalCommands.modal(() => (
			<SoundboardSoundTrimmerModal data-flx="voice.soundboard-sound-trimmer-modal.open.modal" {...props} />
		)),
	);
}
