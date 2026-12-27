// SPDX-License-Identifier: AGPL-3.0-or-later

import {AccountList} from '@app/features/auth/components/accounts/AccountList';
import {USE_ANOTHER_ACCOUNT_DESCRIPTOR} from '@app/features/auth/components/accounts/account_switcher_modal/AccountPickerShared';
import {AuthStep} from '@app/features/auth/flow/AuthStep';
import type {Account} from '@app/features/platform/state/AuthSession';
import * as FormUtils from '@app/lib/forms';
import type {I18n} from '@lingui/core';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

interface AccountSelectorProps {
	accounts: Array<Account>;
	currentAccountKey?: string | null;
	title?: React.ReactNode;
	description?: React.ReactNode;
	error?: unknown;
	disabled?: boolean;
	onSelectAccount: (account: Account) => void;
	onSignOutAccount?: ((account: Account) => Promise<void>) | null;
	onAddAccount?: () => void;
}

function resolveAccountSelectorError(i18n: I18n, error: unknown): string | null {
	if (error == null) {
		return null;
	}
	if (typeof error === 'string') {
		return error.length === 0 ? null : error;
	}
	return FormUtils.extractErrorMessage(i18n, error);
}

export const AccountSelector = observer(
	({
		accounts,
		currentAccountKey = null,
		title,
		description,
		error,
		disabled = false,
		onSelectAccount,
		onSignOutAccount = null,
		onAddAccount,
	}: AccountSelectorProps) => {
		const {i18n} = useLingui();
		const errorMessage = resolveAccountSelectorError(i18n, error);
		return (
			<AuthStep
				title={title ?? <Trans>Choose an account</Trans>}
				subtitle={description ?? <Trans>Select an account to continue, or add a different one.</Trans>}
				data-flx="auth.accounts.account-selector.step"
			>
				<AccountList
					accounts={accounts}
					currentAccountKey={currentAccountKey}
					error={errorMessage}
					disabled={disabled}
					onSelect={onSelectAccount}
					onSignOut={onSignOutAccount}
					addAccount={
						onAddAccount == null ? null : {label: i18n._(USE_ANOTHER_ACCOUNT_DESCRIPTOR), onSelect: onAddAccount}
					}
					data-flx="auth.accounts.account-selector.account-list"
				/>
			</AuthStep>
		);
	},
);
