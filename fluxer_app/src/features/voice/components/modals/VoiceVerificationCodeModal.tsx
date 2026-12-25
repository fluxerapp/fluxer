// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {useTextOverflow} from '@app/features/ui/hooks/useTextOverflow';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import styles from '@app/features/voice/components/modals/VoiceVerificationCodeModal.module.css';
import {VoiceCodeCopyButton, VoiceCodeGrid} from '@app/features/voice/components/VoiceCodeGrid';
import {
	COMPARE_CODE_WITH_DESCRIPTOR,
	MARK_AS_VERIFIED_DESCRIPTOR,
	SETTING_UP_ENCRYPTION_DESCRIPTOR,
	VERIFICATION_FAILED_DESCRIPTOR,
	VERIFICATION_ROTATION_NOTE_DESCRIPTOR,
	VERIFICATION_THIS_CALL_ONLY_DESCRIPTOR,
	VERIFIED_DESCRIPTOR,
	VERIFY_ENCRYPTION_DESCRIPTOR,
} from '@app/features/voice/e2ee/DAVEVerificationMessages';
import {isFluxerVoiceIdentityThisCallOnly} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {
	useFluxerVoicePrivacyCode,
	useFluxerVoicePrivacySnapshot,
} from '@app/features/voice/hooks/useFluxerVoicePrivacy';
import {
	VOICE_PEER_CODE_GROUPS,
	type VoiceVerificationNote,
	voiceVerificationModalState,
} from '@app/features/voice/utils/VoicePrivacyModel';
import type {ParticipantKey} from '@fluxer/voice_client';
import type {FluxerVoicePrivacy} from '@fluxer/voice_client/livekit';
import type {MessageDescriptor} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useRef, useState} from 'react';

const logger = new Logger('VoiceVerificationCodeModal');

const NOTE_DESCRIPTORS: Readonly<Record<VoiceVerificationNote, MessageDescriptor>> = {
	settingUp: SETTING_UP_ENCRYPTION_DESCRIPTOR,
	rotation: VERIFICATION_ROTATION_NOTE_DESCRIPTOR,
	failed: VERIFICATION_FAILED_DESCRIPTOR,
	thisCallOnly: VERIFICATION_THIS_CALL_ONLY_DESCRIPTOR,
};

interface VoiceVerificationCodeRequest {
	readonly privacy: FluxerVoicePrivacy;
	readonly participantKey: ParticipantKey;
	readonly displayName: string;
}

export function openVoiceVerificationCodeModal(request: VoiceVerificationCodeRequest): void {
	ModalCommands.push(
		modal(() => (
			<VoiceVerificationCodeModal
				privacy={request.privacy}
				participantKey={request.participantKey}
				displayName={request.displayName}
				data-flx="voice.voice-verification-code-modal.open"
			/>
		)),
	);
}

const VoiceVerificationCodeModal = observer(function VoiceVerificationCodeModal({
	privacy,
	participantKey,
	displayName,
}: VoiceVerificationCodeRequest) {
	const {i18n} = useLingui();
	useFluxerVoicePrivacyCode(privacy, participantKey);
	const snapshot = useFluxerVoicePrivacySnapshot(privacy);
	const [submitting, setSubmitting] = useState(false);
	const [failed, setFailed] = useState(false);
	const buttonRef = useRef<HTMLButtonElement | null>(null);
	const panelRef = useRef<HTMLDivElement | null>(null);
	const peer =
		snapshot?.peers.find(
			(candidate) =>
				candidate.key.userId === participantKey.userId && candidate.key.sessionId === participantKey.sessionId,
		) ?? null;
	const code = peer?.verificationCode ?? null;
	const state = voiceVerificationModalState({
		code,
		verified: peer?.verified === true,
		failed,
		thisCallOnly: isFluxerVoiceIdentityThisCallOnly(VoiceRuntime.room),
	});
	const handleMarkVerified = async () => {
		setFailed(false);
		setSubmitting(true);
		try {
			await privacy.markVerified(participantKey);
			panelRef.current?.focus();
		} catch (error) {
			logger.warn('Failed to save a voice verification', error);
			setFailed(true);
		} finally {
			setSubmitting(false);
		}
	};
	const compareText = i18n._(COMPARE_CODE_WITH_DESCRIPTOR, {displayName});
	const compareRef = useRef<HTMLParagraphElement | null>(null);
	const compareOverflowing = useTextOverflow(compareRef, {content: compareText});
	return (
		<Modal.Root
			size="small"
			centered
			initialFocusRef={state.canMarkVerified ? buttonRef : panelRef}
			data-flx="voice.voice-verification-code-modal.modal-root"
		>
			<Modal.Header
				title={i18n._(VERIFY_ENCRYPTION_DESCRIPTOR)}
				data-flx="voice.voice-verification-code-modal.modal-header"
			/>
			<Modal.Content data-flx="voice.voice-verification-code-modal.modal-content">
				<div className={styles.body} data-flx={`voice.voice-verification-code-modal.body.${state.note}`}>
					<Tooltip
						text={compareOverflowing ? compareText : ''}
						data-flx="voice.voice-verification-code-modal.compare-tooltip"
					>
						<p ref={compareRef} className={styles.compare} data-flx="voice.voice-verification-code-modal.compare">
							{compareText}
						</p>
					</Tooltip>
					<div
						ref={panelRef}
						tabIndex={-1}
						className={styles.panel}
						data-flx="voice.voice-verification-code-modal.panel"
					>
						<VoiceCodeGrid
							code={code}
							groupCount={VOICE_PEER_CODE_GROUPS}
							variant="large"
							pendingLabel={i18n._(SETTING_UP_ENCRYPTION_DESCRIPTOR)}
							data-flx="voice.voice-verification-code-modal.voice-code-grid"
						/>
						<span className={styles.copy} data-flx="voice.voice-verification-code-modal.copy">
							<VoiceCodeCopyButton code={code} data-flx="voice.voice-verification-code-modal.voice-code-copy-button" />
						</span>
					</div>
					<p
						role={state.note === 'failed' ? 'alert' : undefined}
						className={clsx(styles.note, state.note === 'failed' && styles.noteError)}
						data-flx={`voice.voice-verification-code-modal.note.${state.note}`}
					>
						{i18n._(NOTE_DESCRIPTORS[state.note])}
					</p>
				</div>
			</Modal.Content>
			<Modal.Footer data-flx="voice.voice-verification-code-modal.modal-footer">
				<Button
					ref={buttonRef}
					variant="primary"
					disabled={!state.canMarkVerified}
					submitting={submitting}
					onClick={handleMarkVerified}
					data-flx={`voice.voice-verification-code-modal.button.${state.verified ? 'verified' : 'mark-verified'}`}
				>
					<span className={styles.buttonStack} data-flx="voice.voice-verification-code-modal.button-stack">
						<span
							className={clsx(styles.buttonLayer, state.verified && styles.hidden)}
							aria-hidden={state.verified}
							data-flx="voice.voice-verification-code-modal.button-layer"
						>
							{i18n._(MARK_AS_VERIFIED_DESCRIPTOR)}
						</span>
						<span
							className={clsx(styles.buttonLayer, !state.verified && styles.hidden)}
							aria-hidden={!state.verified}
							data-flx="voice.voice-verification-code-modal.button-layer--2"
						>
							<CheckIcon
								weight="bold"
								className={styles.buttonIcon}
								aria-hidden
								data-flx="voice.voice-verification-code-modal.button-icon"
							/>
							{i18n._(VERIFIED_DESCRIPTOR)}
						</span>
					</span>
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});
