// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import Channels from '@app/features/channel/state/Channels';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import ModalState from '@app/features/ui/state/Modal';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import {StageBadgeArt} from '@app/features/voice/components/stage/StageBadgeArt';
import styles from '@app/features/voice/components/stage/StageInviteModal.module.css';
import tokens from '@app/features/voice/components/stage/StageTokens.module.css';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import {
	ACCEPT_INVITE_DESCRIPTOR,
	DECLINE_INVITE_DESCRIPTOR,
	INVITED_DIALOG_BODY_DESCRIPTOR,
	INVITED_NOTICE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {useLingui} from '@lingui/react/macro';
import {MicrophoneStageIcon, UserIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {type CSSProperties, useEffect, useRef, useState} from 'react';

const INVITE_MODAL_KEY = 'stage-speaker-invite';

interface StageSpeakerInvite {
	guildId: string;
	channelId: string;
}

export function useStageSpeakerInvite(stageChannelId?: string): StageSpeakerInvite | null {
	useVoiceRuntimeVersion();
	const guildId = VoiceRuntime.guildId;
	const channelId = VoiceRuntime.channelId;
	if (!guildId || !channelId || !isStageChannelId(channelId)) return null;
	if (stageChannelId !== undefined && stageChannelId !== channelId) return null;
	const voiceState = VoiceRuntime.getCurrentUserVoiceState(guildId);
	if (voiceState?.channel_id !== channelId || StageOptimisticRoles.roleOf(voiceState) !== 'invited') return null;
	return {guildId, channelId};
}

const StageInviteModal = observer(function StageInviteModal() {
	const {i18n} = useLingui();
	const invite = useStageSpeakerInvite();
	const [pending, setPending] = useState(false);
	const invited = invite !== null;
	useEffect(() => {
		if (!invited) closeStageInviteModal();
	}, [invited]);
	const title = i18n._(INVITED_NOTICE_DESCRIPTOR);
	const lastInvite = useRef(invite);
	if (invite) lastInvite.current = invite;
	const shownInvite = lastInvite.current;
	const channelName = shownInvite ? (Channels.getChannel(shownInvite.channelId)?.name ?? '') : '';
	const respond = (action: (guildId: string, channelId: string) => Promise<boolean>) => {
		if (!invite) return;
		setPending(true);
		void action(invite.guildId, invite.channelId).finally(() => setPending(false));
	};
	return (
		<Modal.Root size="small" centered data-flx="voice.stage.stage-invite-modal.modal-root">
			<Modal.ScreenReaderLabel text={title} data-flx="voice.stage.stage-invite-modal.screen-reader-label" />
			<Modal.InsetCloseButton onClick={ModalCommands.pop} data-flx="voice.stage.stage-invite-modal.close" />
			<StageBadgeArt icon={UserIcon} arrowUp data-flx="voice.stage.stage-invite-modal.badge-art" />
			<div className={styles.body} data-flx="voice.stage.stage-invite-modal.body">
				<h2 className={styles.title} data-flx="voice.stage.stage-invite-modal.title">
					{title}
				</h2>
				<p className={styles.text} data-flx="voice.stage.stage-invite-modal.text">
					{i18n._(INVITED_DIALOG_BODY_DESCRIPTOR, {channel: channelName})}
				</p>
			</div>
			<Modal.Footer data-flx="voice.stage.stage-invite-modal.footer">
				<Button
					variant="secondary"
					disabled={pending}
					onClick={() => respond(StageCommands.declineSpeakerInvite)}
					data-flx="voice.stage.stage-invite-modal.button.decline"
				>
					{i18n._(DECLINE_INVITE_DESCRIPTOR)}
				</Button>
				<FocusRing offset={-2} data-flx="voice.stage.stage-invite-modal.accept-focus-ring">
					<button
						type="button"
						className={tokens.liveButton}
						disabled={pending}
						aria-busy={pending}
						onClick={() => respond(StageCommands.acceptSpeakerInvite)}
						data-flx="voice.stage.stage-invite-modal.button.accept"
					>
						{i18n._(ACCEPT_INVITE_DESCRIPTOR)}
					</button>
				</FocusRing>
			</Modal.Footer>
		</Modal.Root>
	);
});

export const StageInviteStrip = observer(function StageInviteStrip({
	channelId,
	style,
	className,
}: {
	channelId: string;
	style: CSSProperties;
	className?: string;
}) {
	const {i18n} = useLingui();
	const invite = useStageSpeakerInvite(channelId);
	const [pending, setPending] = useState(false);
	const dialogOpen = ModalState.hasModal(INVITE_MODAL_KEY);
	const respond = (action: (guildId: string, channelId: string) => Promise<boolean>) => {
		if (!invite) return;
		setPending(true);
		void action(invite.guildId, invite.channelId).finally(() => setPending(false));
	};
	return (
		<div
			className={clsx(styles.strip, className)}
			style={style}
			data-stage-invite-strip=""
			data-flx="voice.stage.stage-invite-strip.slot"
		>
			<div className={styles.stripBox} data-flx="voice.stage.stage-invite-strip.box">
				<span className={styles.stripIcon} aria-hidden={true} data-flx="voice.stage.stage-invite-strip.icon">
					<MicrophoneStageIcon weight="fill" data-flx="voice.stage.stage-invite-strip.icon-glyph" />
				</span>
				<span
					className={styles.stripText}
					role={dialogOpen ? undefined : 'status'}
					data-flx="voice.stage.stage-invite-strip.text"
				>
					{i18n._(INVITED_NOTICE_DESCRIPTOR)}
				</span>
				<span className={styles.stripActions} data-flx="voice.stage.stage-invite-strip.actions">
					<Button
						variant="secondary"
						compact={true}
						disabled={pending}
						onClick={() => respond(StageCommands.declineSpeakerInvite)}
						data-flx="voice.stage.stage-invite-strip.button.decline"
					>
						{i18n._(DECLINE_INVITE_DESCRIPTOR)}
					</Button>
					<FocusRing offset={-2} data-flx="voice.stage.stage-invite-strip.accept-focus-ring">
						<button
							type="button"
							className={clsx(tokens.liveButton, styles.stripAccept)}
							disabled={pending}
							aria-busy={pending}
							onClick={() => respond(StageCommands.acceptSpeakerInvite)}
							data-flx="voice.stage.stage-invite-strip.button.accept"
						>
							{i18n._(ACCEPT_INVITE_DESCRIPTOR)}
						</button>
					</FocusRing>
				</span>
			</div>
		</div>
	);
});

export function openStageInviteModal(): void {
	if (ModalState.hasModal(INVITE_MODAL_KEY)) return;
	ModalCommands.pushWithKey(
		modal(() => <StageInviteModal data-flx="voice.stage.stage-invite-modal.open" />),
		INVITE_MODAL_KEY,
	);
}

export function closeStageInviteModal(): void {
	if (ModalState.hasModal(INVITE_MODAL_KEY)) ModalCommands.popWithKey(INVITE_MODAL_KEY);
}
