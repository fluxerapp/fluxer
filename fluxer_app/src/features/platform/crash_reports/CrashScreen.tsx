// SPDX-License-Identifier: AGPL-3.0-or-later

import CrashReporter, {type CrashReportStatus} from '@app/features/platform/crash_reports/CrashReporter';
import type {CrashReportTarget} from '@app/features/platform/crash_reports/CrashReportTarget';
import styles from '@app/features/platform/crash_reports/CrashScreen.module.css';
import {ResetAppDataDialog} from '@app/features/platform/crash_reports/ResetAppDataDialog';
import {RexAsleepIllustration} from '@app/features/platform/crash_reports/RexAsleepIllustration';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {Button} from '@app/features/ui/button/Button';
import {Trans} from '@lingui/react/macro';
import {CheckCircleIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useRef, useState} from 'react';

const logger = new Logger('CrashScreen');

interface CrashScreenProps {
	title: React.ReactNode;
	body: React.ReactNode;
	bodyWithReport?: React.ReactNode;
	reloadLabel: React.ReactNode;
	onReload: () => void;
	reloading?: boolean;
	reportable?: boolean;
	resettable?: boolean;
	inline?: boolean;
	titlebar?: React.ReactNode;
	extraActions?: React.ReactNode;
	children?: React.ReactNode;
}

function useCrashReportTarget(enabled: boolean): CrashReportTarget | null {
	const [target, setTarget] = useState<CrashReportTarget | null>(null);
	useEffect(() => {
		if (!enabled) return;
		let active = true;
		import('@app/features/platform/crash_reports/CrashReportTarget')
			.then(({resolveCrashReportTarget}) => {
				if (active) setTarget(resolveCrashReportTarget());
			})
			.catch((error: unknown) => {
				logger.warn('Failed to check whether a crash report can be sent', error);
			});
		return () => {
			active = false;
		};
	}, [enabled]);
	return enabled ? target : null;
}

function SendButtonLabel({status}: {status: CrashReportStatus}): React.ReactElement {
	if (status === 'sending') {
		return (
			<Trans comment="Disabled button label on a crash screen while a crash report is being sent.">Sending…</Trans>
		);
	}
	return (
		<Trans comment="Button on a crash screen that sends one crash report to the developers of the app. Pressing it is the consent to send.">
			Send crash report
		</Trans>
	);
}

function CrashReportNote({status}: {status: CrashReportStatus}): React.ReactElement {
	if (status === 'sent') {
		return (
			<span className={styles.status} data-flx="platform.crash-screen.status">
				<CheckCircleIcon
					weight="fill"
					className={styles.sentIcon}
					aria-hidden
					data-flx="platform.crash-screen.sent-icon"
				/>
				<Trans context="crash-report" comment="Shown on a crash screen after a crash report was sent.">
					Report sent
				</Trans>
			</span>
		);
	}
	if (status === 'failed') {
		return (
			<Trans comment="Shown on a crash screen when sending the crash report failed.">
				Couldn't send, try again later.
			</Trans>
		);
	}
	return (
		<Trans comment="Short note under the Send crash report button that says what a crash report contains.">
			Includes the error, app version and browser, never your messages.
		</Trans>
	);
}

export function CrashScreenLink({
	onClick,
	disabled = false,
	children,
}: {
	onClick: () => void;
	disabled?: boolean;
	children: React.ReactNode;
}): React.ReactElement {
	return (
		<button
			type="button"
			className={styles.link}
			onClick={onClick}
			disabled={disabled}
			data-flx="platform.crash-screen.crash-screen-link.button"
		>
			{children}
		</button>
	);
}

export const CrashScreen = observer(
	({
		title,
		body,
		bodyWithReport,
		reloadLabel,
		onReload,
		reloading = false,
		reportable = true,
		resettable = true,
		inline = false,
		titlebar,
		extraActions,
		children,
	}: CrashScreenProps): React.ReactElement => {
		const target = useCrashReportTarget(reportable);
		const [confirmingReset, setConfirmingReset] = useState(false);
		const titleRef = useRef<HTMLHeadingElement>(null);
		const reloadRef = useRef<HTMLButtonElement>(null);
		const status = CrashReporter.status;
		const canReport = target !== null && CrashReporter.report !== null;
		const settled = canReport && (status === 'sent' || status === 'failed');
		const offerReport = canReport && !settled;
		useEffect(() => {
			titleRef.current?.focus();
		}, []);
		useEffect(() => {
			if (settled) reloadRef.current?.focus();
		}, [settled]);
		return (
			<div className={clsx(styles.screen, inline && styles.inline)} data-flx="platform.crash-screen.screen">
				{titlebar}
				<div className={styles.main} data-flx="platform.crash-screen.main">
					<div className={styles.column} data-flx="platform.crash-screen.column">
						<RexAsleepIllustration className={styles.illustration} data-flx="platform.crash-screen.illustration" />
						<h1 ref={titleRef} tabIndex={-1} className={styles.title} data-flx="platform.crash-screen.title">
							{title}
						</h1>
						<p className={styles.body} data-flx="platform.crash-screen.body">
							{canReport && bodyWithReport ? bodyWithReport : body}
						</p>
						<div className={styles.primary} data-flx="platform.crash-screen.primary">
							{offerReport ? (
								<Button
									className={styles.action}
									fitContainer
									disabled={status !== 'idle'}
									onClick={() => {
										if (target !== null) void CrashReporter.send(target);
									}}
									data-flx="platform.crash-screen.button.send"
								>
									<SendButtonLabel status={status} data-flx="platform.crash-reports.crash-screen.send-button-label" />
								</Button>
							) : (
								<Button
									ref={reloadRef}
									className={styles.action}
									fitContainer
									submitting={reloading}
									onClick={onReload}
									data-flx="platform.crash-screen.button.reload-primary"
								>
									{reloadLabel}
								</Button>
							)}
						</div>
						{canReport && (
							<p className={styles.note} aria-live="polite" data-flx="platform.crash-screen.note">
								<CrashReportNote status={status} data-flx="platform.crash-reports.crash-screen.crash-report-note" />
							</p>
						)}
						<div className={styles.links} data-flx="platform.crash-screen.links">
							{offerReport && (
								<button
									type="button"
									className={clsx(styles.link, styles.linkStrong)}
									onClick={onReload}
									disabled={reloading}
									data-flx="platform.crash-screen.button.reload-link"
								>
									{reloadLabel}
								</button>
							)}
							{extraActions}
							{resettable && (
								<button
									type="button"
									className={styles.link}
									onClick={() => setConfirmingReset(true)}
									data-flx="platform.crash-screen.button.reset"
								>
									<Trans comment="Text button on a crash screen that opens a confirmation to clear local app data except preserved drafts.">
										Reset app data
									</Trans>
								</button>
							)}
						</div>
						{children}
					</div>
				</div>
				{confirmingReset && (
					<ResetAppDataDialog
						onCancel={() => setConfirmingReset(false)}
						data-flx="platform.crash-screen.reset-app-data-dialog"
					/>
				)}
			</div>
		);
	},
);
