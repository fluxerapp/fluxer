// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useFrozenRender} from '@app/features/ui/hooks/useFrozenRender';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import styles from '@app/features/voice/components/stage/StageRoleControls.module.css';
import StageChannels from '@app/features/voice/state/StageChannels';
import {
	ACCEPT_INVITE_DESCRIPTOR,
	CANCEL_REQUEST_DESCRIPTOR,
	LEAVE_THE_STAGE_DESCRIPTOR,
	RAISE_HAND_DISABLED_DESCRIPTOR,
	RAISE_HAND_NOT_LIVE_DESCRIPTOR,
	REQUEST_TO_SPEAK_DESCRIPTOR,
	SPEAK_ON_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, canRequestToSpeak, type StageRole} from '@app/features/voice/utils/StageUtils';
import {useLingui} from '@lingui/react/macro';
import {ArrowDownIcon, ArrowUpIcon, HandPalmIcon, UserIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

function RoleButton({
	icon,
	label,
	className,
	activeClassName,
	labelClassName,
	text = label,
	active = false,
	disabled = false,
	pending,
	onClick,
}: {
	icon: React.ReactNode;
	label: string;
	text?: string;
	className: string;
	activeClassName: string;
	labelClassName?: string;
	active?: boolean;
	disabled?: boolean;
	pending: boolean;
	onClick: () => void;
}) {
	return (
		<Tooltip text={label} data-flx="voice.stage.stage-role-controls.role-button.tooltip">
			<FocusRing offset={-2} data-flx="voice.stage.stage-role-controls.role-button.focus-ring">
				<button
					type="button"
					className={clsx(className, active && activeClassName)}
					aria-disabled={disabled || undefined}
					aria-busy={pending || undefined}
					aria-label={label}
					aria-pressed={active}
					onClick={pending ? undefined : onClick}
					data-flx="voice.stage.stage-role-controls.role-button.click"
				>
					{icon}
					{labelClassName !== undefined && (
						<span className={labelClassName} data-flx="voice.stage.stage-role-controls.role-button.label">
							{text}
						</span>
					)}
				</button>
			</FocusRing>
		</Tooltip>
	);
}

function MoveIcon({direction, className}: {direction: 'up' | 'down'; className?: string}) {
	const Arrow = direction === 'up' ? ArrowUpIcon : ArrowDownIcon;
	return (
		<span
			className={clsx(styles.composedIcon, className)}
			aria-hidden={true}
			data-flx="voice.stage.stage-role-controls.move-icon"
		>
			<UserIcon size="100%" weight="fill" data-flx="voice.stage.stage-role-controls.user-icon" />
			<Arrow
				size={remFromPx(11)}
				weight="bold"
				className={styles.composedBadge}
				data-flx="voice.stage.stage-role-controls.arrow-icon"
			/>
		</span>
	);
}

export function StageAcceptInviteButton({
	channel,
	className,
	iconClassName,
	labelClassName,
}: {
	channel: Channel;
	className: string;
	iconClassName?: string;
	labelClassName?: string;
}) {
	const {i18n} = useLingui();
	const [pending, setPending] = useState(false);
	const label = i18n._(ACCEPT_INVITE_DESCRIPTOR);
	return (
		<Tooltip text={label} data-flx="voice.stage.stage-accept-invite-button.tooltip">
			<FocusRing offset={-2} data-flx="voice.stage.stage-accept-invite-button.focus-ring">
				<button
					type="button"
					className={className}
					disabled={pending}
					aria-busy={pending || undefined}
					aria-label={label}
					onClick={() => {
						setPending(true);
						void StageCommands.acceptSpeakerInvite(channel.guildId ?? '', channel.id).finally(() => setPending(false));
					}}
					data-flx="voice.stage.stage-accept-invite-button.click"
				>
					<MoveIcon
						direction="up"
						className={clsx(styles.acceptIcon, iconClassName)}
						data-flx="voice.stage.stage-accept-invite-button.icon"
					/>
					{labelClassName !== undefined && (
						<span className={labelClassName} data-flx="voice.stage.stage-accept-invite-button.label">
							{label}
						</span>
					)}
				</button>
			</FocusRing>
		</Tooltip>
	);
}

interface StageRoleButtonProps {
	channel: Channel;
	role: StageRole;
	className: string;
	activeClassName: string;
	iconClassName: string;
	labelClassName?: string;
}

function useStageAction() {
	const [pending, setPending] = useState(false);
	const run = (action: () => Promise<unknown>) => {
		setPending(true);
		void action().finally(() => setPending(false));
	};
	return {pending, run};
}

export const StageHandButton = observer(function StageHandButton({
	channel,
	role,
	className,
	activeClassName,
	iconClassName,
	labelClassName,
}: StageRoleButtonProps) {
	const {i18n} = useLingui();
	const {pending, run} = useStageAction();
	const guildId = channel.guildId ?? '';
	const shared = {className, activeClassName, labelClassName, pending};
	const live = StageChannels.getShownInstance(channel.id) !== null;
	const allowed = live && canRequestToSpeak(channel);
	let label = i18n._(REQUEST_TO_SPEAK_DESCRIPTOR);
	if (!live) label = i18n._(RAISE_HAND_NOT_LIVE_DESCRIPTOR);
	else if (!allowed) label = i18n._(RAISE_HAND_DISABLED_DESCRIPTOR);
	return useFrozenRender(
		role === 'requesting' ? (
			<RoleButton
				{...shared}
				icon={
					<HandPalmIcon weight="fill" className={iconClassName} data-flx="voice.stage.stage-role-controls.hand-icon" />
				}
				label={i18n._(CANCEL_REQUEST_DESCRIPTOR)}
				active={true}
				onClick={() => run(() => StageCommands.lowerHand(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.lower-hand"
			/>
		) : (
			<RoleButton
				{...shared}
				icon={
					<HandPalmIcon
						weight="fill"
						className={iconClassName}
						data-flx="voice.stage.stage-role-controls.hand-icon--2"
					/>
				}
				label={label}
				text={i18n._(REQUEST_TO_SPEAK_DESCRIPTOR)}
				disabled={!allowed}
				onClick={() => {
					if (!allowed) ToastCommands.createToast({type: 'info', children: label});
					else if (StageChannels.isLive(channel.id)) run(() => StageCommands.raiseHand(guildId, channel.id));
				}}
				data-flx="voice.stage.stage-role-controls.raise-hand"
			/>
		),
	);
});

export const StageRoleControls = observer(function StageRoleControls({
	channel,
	role,
	className,
	activeClassName,
	iconClassName,
}: StageRoleButtonProps) {
	const {i18n} = useLingui();
	const {pending, run} = useStageAction();
	const guildId = channel.guildId ?? '';
	const shared = {className, activeClassName, pending};
	if (role === 'speaker') {
		return (
			<RoleButton
				{...shared}
				icon={
					<MoveIcon direction="down" className={iconClassName} data-flx="voice.stage.stage-role-controls.leave-icon" />
				}
				label={i18n._(LEAVE_THE_STAGE_DESCRIPTOR)}
				onClick={() => run(() => StageCommands.moveSelfToAudience(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.leave-the-stage"
			/>
		);
	}
	if (role === 'invited') {
		return (
			<RoleButton
				{...shared}
				icon={
					<MoveIcon direction="up" className={iconClassName} data-flx="voice.stage.stage-role-controls.accept-icon" />
				}
				label={i18n._(ACCEPT_INVITE_DESCRIPTOR)}
				active={true}
				onClick={() => run(() => StageCommands.acceptSpeakerInvite(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.accept-invite"
			/>
		);
	}
	if (canManageStageSpeakers(channel)) {
		return (
			<RoleButton
				{...shared}
				icon={
					<MoveIcon direction="up" className={iconClassName} data-flx="voice.stage.stage-role-controls.speak-icon" />
				}
				label={i18n._(SPEAK_ON_STAGE_DESCRIPTOR)}
				onClick={() => run(() => StageCommands.speakOnStage(guildId, channel.id))}
				data-flx="voice.stage.stage-role-controls.speak-on-stage"
			/>
		);
	}
	return (
		<StageHandButton
			channel={channel}
			role={role}
			className={className}
			activeClassName={activeClassName}
			iconClassName={iconClassName}
			data-flx="voice.stage.stage-role-controls.hand-button"
		/>
	);
});
