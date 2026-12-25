// SPDX-License-Identifier: AGPL-3.0-or-later

import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import styles from '@app/features/ui/popout_window/PopoutTitlebar.module.css';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {getNativePlatformSync, isDesktop} from '@app/features/ui/utils/NativeUtils';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {POP_BACK_IN_DESCRIPTOR} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {NATIVE_TITLEBAR_CLASS} from '@fluxer/desktop_ipc/src/NativeTitlebarShell';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ArrowSquareInIcon, PushPinIcon, PushPinSlashIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {useMemo} from 'react';

const KEEP_ON_TOP_DESCRIPTOR = msg({
	message: 'Keep on top',
	comment: 'Button label in a popped-out voice window titlebar that keeps the window above other windows.',
});
const STOP_KEEPING_ON_TOP_DESCRIPTOR = msg({
	message: 'Stop keeping on top',
	comment: 'Button label in a popped-out voice window titlebar that stops keeping the window above other windows.',
});

const CLOSE_WINDOW_DESCRIPTOR = msg({
	message: 'Close window',
	comment: 'Button label in a popped-out voice window titlebar that closes the popped-out window.',
});

const NATIVE_SYSTEM_TITLEBAR_CLASS = 'native-system-titlebar';

interface PopoutTitlebarProps {
	title: string;
	showTitle?: boolean;
	isAlwaysOnTop: boolean;
	onToggleAlwaysOnTop?: () => void;
	onRestore?: () => void;
	onClose: () => void;
}

const LiveKitPopoutTitlebar: React.FC<PopoutTitlebarProps> = ({
	title,
	showTitle = true,
	isAlwaysOnTop,
	onToggleAlwaysOnTop,
	onRestore,
	onClose,
}) => {
	const {i18n} = useLingui();
	const platform = useMemo(() => getNativePlatformSync(), []);
	const desktop = isDesktop();
	const usesSystemChrome =
		!desktop || platform === 'macos' || document.documentElement.classList.contains(NATIVE_SYSTEM_TITLEBAR_CLASS);
	const pinLabel = isAlwaysOnTop ? i18n._(STOP_KEEPING_ON_TOP_DESCRIPTOR) : i18n._(KEEP_ON_TOP_DESCRIPTOR);
	const PinIcon = isAlwaysOnTop ? PushPinSlashIcon : PushPinIcon;
	return (
		<div
			role="group"
			className={clsx(styles.titlebar, desktop && platform === 'macos' && styles.titlebarMac)}
			data-platform={platform}
			data-flx="voice.popout-titlebar.titlebar"
		>
			{showTitle && (
				<span className={styles.title} data-flx="voice.popout-titlebar.title">
					{title}
				</span>
			)}
			<div role="group" className={styles.actions} data-flx="voice.popout-titlebar.actions">
				{onToggleAlwaysOnTop && (
					<Tooltip text={pinLabel} position="bottom" data-flx="voice.popout-titlebar.tooltip.pin">
						<FocusRing offset={-2} data-flx="voice.popout-titlebar.focus-ring.pin">
							<button
								type="button"
								className={clsx(NATIVE_TITLEBAR_CLASS.control, isAlwaysOnTop && styles.actionButtonActive)}
								onClick={onToggleAlwaysOnTop}
								aria-pressed={isAlwaysOnTop}
								aria-label={pinLabel}
								data-flx="voice.popout-titlebar.control-button.toggle-always-on-top"
							>
								<PinIcon weight="fill" data-flx="voice.popout-titlebar.pin-icon" />
							</button>
						</FocusRing>
					</Tooltip>
				)}
				{onRestore && (
					<Tooltip
						text={i18n._(POP_BACK_IN_DESCRIPTOR)}
						position="bottom"
						data-flx="voice.popout-titlebar.tooltip.restore"
					>
						<FocusRing offset={-2} data-flx="voice.popout-titlebar.focus-ring.restore">
							<button
								type="button"
								className={NATIVE_TITLEBAR_CLASS.control}
								onClick={onRestore}
								aria-label={i18n._(POP_BACK_IN_DESCRIPTOR)}
								data-flx="voice.popout-titlebar.control-button.restore"
							>
								<ArrowSquareInIcon weight="bold" data-flx="voice.popout-titlebar.arrow-square-in-icon" />
							</button>
						</FocusRing>
					</Tooltip>
				)}
				{!usesSystemChrome && (
					<FocusRing offset={-2} data-flx="voice.popout-titlebar.focus-ring.close">
						<button
							type="button"
							className={clsx(NATIVE_TITLEBAR_CLASS.control, NATIVE_TITLEBAR_CLASS.controlClose)}
							onClick={onClose}
							aria-label={i18n._(CLOSE_WINDOW_DESCRIPTOR)}
							data-flx="voice.popout-titlebar.control-button.close"
						>
							<XIcon weight="bold" data-flx="voice.popout-titlebar.x-icon" />
						</button>
					</FocusRing>
				)}
			</div>
		</div>
	);
};

const FluxerVoicePopoutTitlebar: React.FC<PopoutTitlebarProps> = ({
	title,
	showTitle = true,
	isAlwaysOnTop,
	onToggleAlwaysOnTop,
	onRestore,
	onClose,
}) => {
	const {i18n} = useLingui();
	const platform = useMemo(() => getNativePlatformSync(), []);
	const desktop = isDesktop();
	const systemFrame = !desktop || document.documentElement.classList.contains(NATIVE_SYSTEM_TITLEBAR_CLASS);
	const showClose = !systemFrame && !(desktop && platform === 'macos');
	const pinLabel = isAlwaysOnTop ? i18n._(STOP_KEEPING_ON_TOP_DESCRIPTOR) : i18n._(KEEP_ON_TOP_DESCRIPTOR);
	const PinIcon = isAlwaysOnTop ? PushPinSlashIcon : PushPinIcon;
	if (systemFrame && !onToggleAlwaysOnTop && !onRestore) return null;
	const actions = (
		<>
			{onToggleAlwaysOnTop && (
				<Tooltip text={pinLabel} position="bottom" data-flx="voice.popout-titlebar.tooltip.pin">
					<FocusRing offset={-2} data-flx="voice.popout-titlebar.focus-ring.pin">
						<button
							type="button"
							className={clsx(
								NATIVE_TITLEBAR_CLASS.control,
								systemFrame && styles.overlayButton,
								isAlwaysOnTop && styles.actionButtonActive,
							)}
							onClick={onToggleAlwaysOnTop}
							aria-pressed={isAlwaysOnTop}
							aria-label={pinLabel}
							data-flx="voice.popout-titlebar.control-button.toggle-always-on-top"
						>
							<PinIcon weight="fill" data-flx="voice.popout-titlebar.pin-icon" />
						</button>
					</FocusRing>
				</Tooltip>
			)}
			{onRestore && (
				<Tooltip
					text={i18n._(POP_BACK_IN_DESCRIPTOR)}
					position="bottom"
					data-flx="voice.popout-titlebar.tooltip.restore"
				>
					<FocusRing offset={-2} data-flx="voice.popout-titlebar.focus-ring.restore">
						<button
							type="button"
							className={clsx(NATIVE_TITLEBAR_CLASS.control, systemFrame && styles.overlayButton)}
							onClick={onRestore}
							aria-label={i18n._(POP_BACK_IN_DESCRIPTOR)}
							data-flx="voice.popout-titlebar.control-button.restore"
						>
							<ArrowSquareInIcon weight="bold" data-flx="voice.popout-titlebar.arrow-square-in-icon" />
						</button>
					</FocusRing>
				</Tooltip>
			)}
		</>
	);
	if (systemFrame) {
		return (
			<div role="group" className={styles.overlay} data-flx="voice.popout-titlebar.overlay">
				{actions}
			</div>
		);
	}
	return (
		<div
			role="group"
			className={clsx(styles.titlebar, desktop && platform === 'macos' && styles.titlebarMac)}
			data-platform={platform}
			data-flx="voice.popout-titlebar.titlebar"
		>
			{showTitle && (
				<span className={styles.title} data-flx="voice.popout-titlebar.title">
					{title}
				</span>
			)}
			<div role="group" className={styles.actions} data-flx="voice.popout-titlebar.actions">
				{actions}
				{showClose && (
					<FocusRing offset={-2} data-flx="voice.popout-titlebar.focus-ring.close">
						<button
							type="button"
							className={clsx(NATIVE_TITLEBAR_CLASS.control, NATIVE_TITLEBAR_CLASS.controlClose)}
							onClick={onClose}
							aria-label={i18n._(CLOSE_WINDOW_DESCRIPTOR)}
							data-flx="voice.popout-titlebar.control-button.close"
						>
							<XIcon weight="bold" data-flx="voice.popout-titlebar.x-icon" />
						</button>
					</FocusRing>
				)}
			</div>
		</div>
	);
};

export const PopoutTitlebar: React.FC<PopoutTitlebarProps> = (props) =>
	isFluxerVoiceSwitchOn() ? (
		<FluxerVoicePopoutTitlebar {...props} data-flx="voice.popout-titlebar.fluxer-voice-popout-titlebar" />
	) : (
		<LiveKitPopoutTitlebar {...props} data-flx="voice.popout-titlebar.live-kit-popout-titlebar" />
	);
