// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import styles from '@app/features/voice/components/stage/StageRoleControls.module.css';
import StageChannels from '@app/features/voice/state/StageChannels';
import {
	CANCEL_REQUEST_DESCRIPTOR,
	INVITED_STATUS_DESCRIPTOR,
	LEAVE_THE_STAGE_DESCRIPTOR,
	RAISE_HAND_DISABLED_DESCRIPTOR,
	REQUEST_TO_SPEAK_DESCRIPTOR,
	ROLE_HAND_RAISED_DESCRIPTOR,
	ROLE_LISTENING_DESCRIPTOR,
	ROLE_SPEAKER_DESCRIPTOR,
	SPEAK_ON_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, canRequestToSpeak, type StageRole} from '@app/features/voice/utils/StageUtils';
import type {MessageDescriptor} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {ArrowDownIcon, ArrowUpIcon, HandPalmIcon, UserIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

export function stageRoleLabel(role: StageRole): MessageDescriptor {
	switch (role) {
		case 'speaker':
			return ROLE_SPEAKER_DESCRIPTOR;
		case 'requesting':
			return ROLE_HAND_RAISED_DESCRIPTOR;
		case 'invited':
			return INVITED_STATUS_DESCRIPTOR;
		default:
			return ROLE_LISTENING_DESCRIPTOR;
	}
}

function RoleButton({
	icon,
	label,
	text,
	active = false,
	disabled = false,
	pending,
	onClick,
}: {
	icon: React.ReactNode;
	label: string;
	text?: string;
	active?: boolean;
	disabled?: boolean;
	pending: boolean;
	onClick: () => void;
}) {
	const button = (
		<FocusRing offset={-2} data-flx="voice.stage.stage-role-controls.role-button.focus-ring">
			<button
				type="button"
				className={clsx(
					styles.roleButton,
					text && styles.roleButtonLabeled,
					active && styles.roleButtonActive,
					disabled && styles.roleButtonDisabled,
				)}
				disabled={pending}
				aria-disabled={disabled || undefined}
				aria-busy={pending || undefined}
				aria-label={label}
				aria-pressed={text ? undefined : active}
				onClick={disabled ? undefined : onClick}
				data-flx="voice.stage.stage-role-controls.role-button.click"
			>
				{icon}
				{text && (
					<span className={styles.roleButtonText} data-flx="voice.stage.stage-role-controls.role-button.text">
						{text}
					</span>
				)}
			</button>
		</FocusRing>
	);
	if (text) return button;
	return (
		<Tooltip text={label} data-flx="voice.stage.stage-role-controls.role-button.tooltip">
			{button}
		</Tooltip>
	);
}

function MoveIcon({direction}: {direction: 'up' | 'down'}) {
	const Arrow = direction === 'up' ? ArrowUpIcon : ArrowDownIcon;
	return (
		<span className={styles.composedIcon} aria-hidden={true} data-flx="voice.stage.stage-role-controls.move-icon">
			<UserIcon size={remFromPx(20)} weight="fill" data-flx="voice.stage.stage-role-controls.user-icon" />
			<Arrow
				size={remFromPx(11)}
				weight="bold"
				className={styles.composedBadge}
				data-flx="voice.stage.stage-role-controls.arrow-icon"
			/>
		</span>
	);
}

export const StageRoleControls = observer(function StageRoleControls({
	channel,
	role,
	iconOnly,
}: {
	channel: Channel;
	role: StageRole;
	iconOnly: boolean;
}) {
	const {i18n} = useLingui();
	const [pending, setPending] = useState(false);
	const guildId = channel.guildId ?? '';
	const live = StageChannels.isLive(channel.id);
	const canManage = canManageStageSpeakers(channel);
	const run = (action: () => Promise<unknown>) => {
		setPending(true);
		void action().finally(() => setPending(false));
	};
	const handIcon = (
		<HandPalmIcon size={remFromPx(20)} weight="fill" data-flx="voice.stage.stage-role-controls.hand-icon" />
	);
	if (role === 'speaker') {
		const label = i18n._(LEAVE_THE_STAGE_DESCRIPTOR);
		return (
			<RoleButton
				icon={<MoveIcon direction="down" data-flx="voice.stage.stage-role-controls.leave-icon" />}
				label={label}
				text={iconOnly ? undefined : label}
				pending={pending}
				onClick={() => run(() => StageCommands.moveSelfToAudience(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.leave-the-stage"
			/>
		);
	}
	let hand: React.ReactNode = null;
	if (role === 'invited') {
		hand = (
			<RoleButton
				icon={handIcon}
				label={i18n._(CANCEL_REQUEST_DESCRIPTOR)}
				active={true}
				pending={pending}
				onClick={() => run(() => StageCommands.declineSpeakerInvite(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.cancel-invite"
			/>
		);
	} else if (role === 'requesting') {
		hand = (
			<RoleButton
				icon={handIcon}
				label={i18n._(CANCEL_REQUEST_DESCRIPTOR)}
				active={true}
				pending={pending}
				onClick={() => run(() => StageCommands.lowerHand(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.lower-hand"
			/>
		);
	} else if (live) {
		const allowed = canRequestToSpeak(channel);
		hand = (
			<RoleButton
				icon={handIcon}
				label={i18n._(allowed ? REQUEST_TO_SPEAK_DESCRIPTOR : RAISE_HAND_DISABLED_DESCRIPTOR)}
				disabled={!allowed}
				pending={pending}
				onClick={() => run(() => StageCommands.raiseHand(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.raise-hand"
			/>
		);
	}
	return (
		<>
			{hand}
			{canManage && (
				<RoleButton
					icon={<MoveIcon direction="up" data-flx="voice.stage.stage-role-controls.speak-icon" />}
					label={i18n._(SPEAK_ON_STAGE_DESCRIPTOR)}
					pending={pending}
					onClick={() => run(() => StageCommands.speakOnStage(guildId, channel.id))}
					data-flx="voice.stage.stage-role-controls.speak-on-stage"
				/>
			)}
		</>
	);
});
