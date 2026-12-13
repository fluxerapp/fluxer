// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/platform/crash_reports/ResetAppDataDialog.module.css';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {Button} from '@app/features/ui/button/Button';
import {Trans} from '@lingui/react/macro';
import type React from 'react';
import {useEffect, useId, useRef, useState} from 'react';

const logger = new Logger('ResetAppDataDialog');

async function resetAppDataExceptDrafts(): Promise<void> {
	const {ResetClientStateReason, resetClientState} = await import('@app/features/platform/state/ResetClientState');
	await resetClientState({reason: ResetClientStateReason.RESET_APP_DATA, keepDrafts: true});
}

export function ResetAppDataDialog({onCancel}: {onCancel: () => void}): React.ReactElement {
	const dialogRef = useRef<HTMLDialogElement>(null);
	const cancelRef = useRef<HTMLButtonElement>(null);
	const titleId = useId();
	const bodyId = useId();
	const [resetting, setResetting] = useState(false);
	useEffect(() => {
		const dialog = dialogRef.current;
		if (dialog === null) return;
		if (!dialog.open) dialog.showModal();
		cancelRef.current?.focus();
		return () => dialog.close();
	}, []);
	const handleReset = () => {
		setResetting(true);
		resetAppDataExceptDrafts()
			.catch((error: unknown) => {
				logger.error('Failed to reset app data from the crash screen', error);
			})
			.finally(() => window.location.reload());
	};
	return (
		<dialog
			ref={dialogRef}
			className={styles.dialog}
			aria-labelledby={titleId}
			aria-describedby={bodyId}
			onCancel={(event) => {
				event.preventDefault();
				if (!resetting) onCancel();
			}}
			data-flx="platform.reset-app-data-dialog.dialog"
		>
			<h2 id={titleId} className={styles.title} data-flx="platform.reset-app-data-dialog.title">
				<Trans comment="Title of the confirmation shown before clearing local app data from a crash screen.">
					Reset app data?
				</Trans>
			</h2>
			<p id={bodyId} className={styles.body} data-flx="platform.reset-app-data-dialog.body">
				<Trans comment="Body of the confirmation shown before clearing local app data from a crash screen. Drafts are kept.">
					This signs you out on this device and clears local settings. Your account and messages are not affected.
				</Trans>
			</p>
			<div className={styles.actions} data-flx="platform.reset-app-data-dialog.actions">
				<Button
					ref={cancelRef}
					className={styles.button}
					variant="secondary"
					disabled={resetting}
					onClick={onCancel}
					data-flx="platform.reset-app-data-dialog.button.cancel"
				>
					<Trans comment="Button that closes the reset app data confirmation without changing anything.">Cancel</Trans>
				</Button>
				<Button
					className={styles.button}
					variant="danger"
					submitting={resetting}
					onClick={handleReset}
					data-flx="platform.reset-app-data-dialog.button.reset"
				>
					<Trans comment="Destructive button that clears local app data except preserved drafts and reloads the app.">
						Reset
					</Trans>
				</Button>
			</div>
		</dialog>
	);
}
