// SPDX-License-Identifier: AGPL-3.0-or-later

import {BootstrapErrorKind, classifyBootstrapError} from '@app/features/app/components/BootstrapErrorKind';
import styles from '@app/features/app/components/ErrorFallback.module.css';
import {resolveAppShellBranding} from '@app/features/app/state/AppShellBranding';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {
	ACCOUNT_DETAILS_UNAVAILABLE_DESCRIPTOR,
	getAccountDisplayLabels,
	resolveAccountInstanceLabel,
} from '@app/features/auth/AccountDisplayUtils';
import {TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {CrashScreen, CrashScreenLink} from '@app/features/platform/crash_reports/CrashScreen';
import type {Account} from '@app/features/platform/state/AuthSession';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {Button} from '@app/features/ui/button/Button';
import {MS_PER_SECOND} from '@fluxer/date_utils/src/DateConstants';
import {Trans, useLingui} from '@lingui/react/macro';
import type React from 'react';
import {useCallback, useEffect, useState} from 'react';

const UNREACHABLE_RETRY_INTERVAL_MS = 30 * MS_PER_SECOND;
const logger = new Logger('BootstrapErrorScreen');

export interface BootstrapAccounts {
	readonly restoring: Account | null;
	readonly others: ReadonlyArray<Account>;
	readonly restoreOnNextStart: (accountKey: string) => Promise<void>;
	readonly addAccountOnNextStart: () => Promise<void>;
}

interface BootstrapErrorScreenProps {
	error?: Error;
	accounts?: BootstrapAccounts | null;
}

function reloadApp(): void {
	window.location.reload();
}

function AccountChoices({accounts}: {accounts: BootstrapAccounts}) {
	const {i18n} = useLingui();
	const [pendingAccountKey, setPendingAccountKey] = useState<string | null>(null);
	const handleChoose = useCallback(
		(accountKey: string) => {
			setPendingAccountKey(accountKey);
			accounts.restoreOnNextStart(accountKey).then(reloadApp, (error: unknown) => {
				logger.error('Failed to choose another account on the bootstrap error screen:', error);
				setPendingAccountKey(null);
			});
		},
		[accounts],
	);
	return (
		<div className={styles.errorFallbackAccountChoices} data-flx="app.bootstrap-error-screen.account-choices">
			<h2 className={styles.errorFallbackSubtitle} data-flx="app.bootstrap-error-screen.account-choices-title">
				<Trans comment="Heading on the startup screen shown when the current account's instance cannot be reached. Lists the other signed-in accounts.">
					Use another account
				</Trans>
			</h2>
			<div className={styles.errorFallbackAccounts} data-flx="app.bootstrap-error-screen.account-choices-list">
				{accounts.others.map((account) => {
					const labels = getAccountDisplayLabels(account);
					const accountName = labels.available ? labels.tagLabel : i18n._(ACCOUNT_DETAILS_UNAVAILABLE_DESCRIPTOR);
					const instanceHost = resolveAccountInstanceLabel(account);
					return (
						<Button
							key={account.storageKey}
							variant="secondary"
							submitting={pendingAccountKey === account.storageKey}
							disabled={pendingAccountKey !== null}
							onClick={() => handleChoose(account.storageKey)}
							data-flx="app.bootstrap-error-screen.button.account-choice"
						>
							{instanceHost ? (
								<Trans comment="Button on the startup screen that restarts the app on another signed-in account. accountName is the account's display name and instanceHost the host of its instance, such as chat.example.com.">
									{accountName} on {instanceHost}
								</Trans>
							) : (
								accountName
							)}
						</Button>
					);
				})}
			</div>
		</div>
	);
}

export const BootstrapErrorScreen: React.FC<BootstrapErrorScreenProps> = ({error, accounts = null}) => {
	const {i18n} = useLingui();
	const unreachable = classifyBootstrapError(error, navigator.onLine) === BootstrapErrorKind.UNREACHABLE;
	useEffect(() => {
		if (!unreachable) {
			return;
		}
		window.addEventListener('online', reloadApp);
		const retry = window.setInterval(() => {
			if (navigator.onLine) {
				reloadApp();
			}
		}, UNREACHABLE_RETRY_INTERVAL_MS);
		return () => {
			window.removeEventListener('online', reloadApp);
			window.clearInterval(retry);
		};
	}, [unreachable]);
	const [addingAccount, setAddingAccount] = useState(false);
	const handleAddAccount = useCallback(() => {
		if (accounts === null) {
			return;
		}
		setAddingAccount(true);
		accounts.addAccountOnNextStart().then(reloadApp, (error: unknown) => {
			logger.error('Failed to start signed out from the bootstrap error screen', error);
			setAddingAccount(false);
		});
	}, [accounts]);
	const runtimeSnapshot = RuntimeConfig.getSnapshotOrNull();
	const storedInstance = accounts?.restoring?.instance ?? null;
	const productName = resolveAppShellBranding(runtimeSnapshot ?? storedInstance).productName;
	const tryAgainLabel = i18n._(TRY_AGAIN_DESCRIPTOR);
	if (!unreachable) {
		return (
			<CrashScreen
				title={
					<Trans comment="Title of the startup failure screen. productName is the app name, such as Fluxer.">
						{productName} couldn't start
					</Trans>
				}
				bodyWithReport={
					<Trans comment="Startup failure screen text when a crash report can be sent.">
						Trying again usually fixes it. Sending a report helps us find the cause.
					</Trans>
				}
				body={
					<Trans comment="Startup failure screen text when no crash report can be sent.">
						Something stopped the app from loading. Trying again usually fixes it.
					</Trans>
				}
				reloadLabel={tryAgainLabel}
				onReload={reloadApp}
				data-flx="app.bootstrap-error-screen.crash-screen"
			/>
		);
	}
	const statusPageUrl = RuntimeConfig.statusPageUrl;
	const instanceHost = accounts?.restoring ? resolveAccountInstanceLabel(accounts.restoring) : null;
	const otherAccounts = accounts !== null && accounts.others.length > 0 ? accounts : null;
	return (
		<CrashScreen
			reportable={false}
			resettable={false}
			title={<Trans>Can't connect</Trans>}
			body={
				<>
					{instanceHost ? (
						<Trans comment="Startup screen text when the current account's instance cannot be reached. instanceHost is its host, such as chat.example.com.">
							We couldn't connect to {instanceHost}. Check your connection and try again.
						</Trans>
					) : (
						<Trans>Check your connection and try again.</Trans>
					)}
					{statusPageUrl && (
						<>
							{' '}
							<Trans>
								Check the{' '}
								<a
									href={statusPageUrl}
									target="_blank"
									rel="noopener noreferrer"
									data-flx="app.bootstrap-error-screen.status-page-link"
								>
									status page
								</a>{' '}
								for updates.
							</Trans>
						</>
					)}
				</>
			}
			reloadLabel={tryAgainLabel}
			onReload={reloadApp}
			extraActions={
				accounts !== null ? (
					<CrashScreenLink
						onClick={handleAddAccount}
						disabled={addingAccount}
						data-flx="app.bootstrap-error-screen.crash-screen-link.add-account"
					>
						<Trans comment="Button on the startup screen shown when the current account's instance is offline or not responding. Restarts the app signed out so the person can sign in to an account on any instance. The current account stays saved.">
							Add an account
						</Trans>
					</CrashScreenLink>
				) : undefined
			}
			data-flx="app.bootstrap-error-screen.crash-screen--2"
		>
			{otherAccounts ? (
				<AccountChoices accounts={otherAccounts} data-flx="app.bootstrap-error-screen.account-choices" />
			) : null}
		</CrashScreen>
	);
};
